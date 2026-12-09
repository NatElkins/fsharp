// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// <summary>
/// Sequence-point-update model for F# hot reload.
///
/// The public types in this file mirror the debugger-facing Edit-and-Continue contract types in
/// <c>Microsoft.CodeAnalysis.Contracts.EditAndContinue</c> (Roslyn: src/Features/Core/Portable/Contracts/EditAndContinue):
///
/// <list type="bullet">
///   <item><see cref="T:FSharp.Compiler.CodeAnalysis.FSharpSourceLineUpdate"/> mirrors <c>SourceLineUpdate</c></item>
///   <item><see cref="T:FSharp.Compiler.CodeAnalysis.FSharpSequencePointUpdates"/> mirrors <c>SequencePointUpdates</c></item>
/// </list>
///
/// All line numbers are ZERO-based (Roslyn contract convention; note this is one less than the
/// 1-based lines stored in Portable PDB sequence points).
/// </summary>
namespace FSharp.Compiler.CodeAnalysis

/// <summary>
/// Maps a source line affected by an update: a sequence point that started on <see cref="OldLine"/>
/// before the edit starts on <see cref="NewLine"/> after it. Zero-based line numbers.
/// Mirrors <c>Microsoft.CodeAnalysis.Contracts.EditAndContinue.SourceLineUpdate</c>.
/// </summary>
[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpSourceLineUpdate =
    {
        /// <summary>Zero-based line number before the update was made.</summary>
        OldLine: int
        /// <summary>Zero-based line number after the update was made.</summary>
        NewLine: int
    }

/// <summary>
/// Sequence points affected by an update in a single source file. Line updates are sorted by
/// <see cref="FSharpSourceLineUpdate.OldLine"/>; an update applies from its old line until the next
/// entry's old line (Roslyn emits explicit zero-delta entries to terminate shifted segments, and so
/// does F#). Mirrors <c>Microsoft.CodeAnalysis.Contracts.EditAndContinue.SequencePointUpdates</c>.
/// </summary>
[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpSequencePointUpdates =
    {
        /// <summary>Name of the modified file as stored in the PDB.</summary>
        FileName: string
        /// <summary>Line updates for the file, sorted by old line.</summary>
        LineUpdates: FSharpSourceLineUpdate list
    }

namespace FSharp.Compiler.HotReload

/// <summary>
/// Sequence-point analysis for debugger line updates: classifying how a method's sequence points
/// changed between the committed state and a fresh compile, and merging per-method line shifts
/// into the debugger-facing
/// <see cref="T:FSharp.Compiler.CodeAnalysis.FSharpSequencePointUpdates"/> shape. The merge follows
/// the one in Roslyn's <c>AbstractEditAndContinueAnalyzer.AnalyzeTrivia</c>, with one difference
/// that <c>mergeLineShiftSegments</c> describes.
/// </summary>
module internal ActiveStatementAnalysis =

    open System
    open FSharp.Compiler.CodeAnalysis
    open FSharp.Compiler.HotReload.SequencePoints

    type MethodSequencePoints with

        member this.VisiblePoints =
            this.Points
            |> List.choose (function
                | PdbSequencePoint.Visible visible -> Some visible
                | PdbSequencePoint.Hidden _ -> None)

    /// How a method's sequence points changed between the committed state and a fresh compile.
    [<RequireQualifiedAccess>]
    type SequencePointComparison =
        /// The sequence points are byte-for-byte unchanged.
        | Identical
        /// Every visible sequence point moved by the same line delta with identical IL offsets,
        /// columns and line extents: the method body did not change, the code around it did
        /// (Roslyn: a line-edit segment; the debugger rebinds without recompilation).
        | UniformLineShift of lineDelta: int
        /// Anything else: changed offsets/columns/structure, document changes, multi-document
        /// bodies. The method must be recompiled to keep its debug information accurate
        /// (Roslyn: trivia edits force a member body update).
        | Different

    let compareMethodSequencePoints (committed: MethodSequencePoints) (fresh: MethodSequencePoints) =
        if committed = fresh then
            SequencePointComparison.Identical
        elif
            committed.Document.IsNone
            || committed.Document <> fresh.Document
            || List.length committed.Points <> List.length fresh.Points
        then
            SequencePointComparison.Different
        else
            let mutable lineDelta = ValueNone
            let mutable different = false

            List.iter2
                (fun committedPoint freshPoint ->
                    match committedPoint, freshPoint with
                    | PdbSequencePoint.Hidden oldOffset, PdbSequencePoint.Hidden newOffset when oldOffset = newOffset -> ()
                    | PdbSequencePoint.Visible oldPoint, PdbSequencePoint.Visible newPoint when
                        oldPoint.ILOffset = newPoint.ILOffset
                        && oldPoint.StartColumn = newPoint.StartColumn
                        && oldPoint.EndColumn = newPoint.EndColumn
                        && newPoint.EndLine - newPoint.StartLine = oldPoint.EndLine - oldPoint.StartLine
                        ->
                        let delta = newPoint.StartLine - oldPoint.StartLine

                        match lineDelta with
                        | ValueNone -> lineDelta <- ValueSome delta
                        | ValueSome existing when existing = delta -> ()
                        | ValueSome _ -> different <- true
                    | _ -> different <- true)
                committed.Points
                fresh.Points

            if different then
                SequencePointComparison.Different
            else
                match lineDelta with
                | ValueSome delta when delta <> 0 -> SequencePointComparison.UniformLineShift delta
                // All-equal pairs reduce to structural equality, handled above; an all-hidden or
                // zero-delta walk that still got here is by construction identical.
                | _ -> SequencePointComparison.Identical

    /// <summary>
    /// One per-method line-shift segment feeding the line-update merge: the method's visible
    /// sequence-point extent in the committed state (zero-based lines) plus the uniform line delta of
    /// the fresh compile. Zero-delta segments are emitted for unchanged methods, so overlaps with
    /// shifted segments are detected (Roslyn parity) and a shift ends before them.
    /// <see cref="MethodToken"/> is bookkeeping for the recompile fallback and never serialized.
    /// </summary>
    type LineShiftSegment =
        {
            FileName: string
            OldStartLine: int
            OldEndLine: int
            LineDelta: int
            MethodToken: int
        }

    /// <summary>
    /// Builds the line-shift segment of a method classified <c>Identical</c> (delta 0, overlap
    /// detection only) or <c>UniformLineShift</c>. None for methods without a single document or
    /// without visible sequence points.
    /// </summary>
    let tryCreateLineShiftSegment (methodToken: int) (committed: MethodSequencePoints) (lineDelta: int) =
        match committed.Document, committed.VisiblePoints with
        | Some document, (_ :: _ as visiblePoints) ->
            let firstPoint = visiblePoints |> List.minBy (fun point -> point.StartLine)
            let lastPoint = visiblePoints |> List.maxBy (fun point -> point.EndLine)

            Some
                {
                    FileName = document
                    // PDB lines are 1-based; the contract is zero-based.
                    OldStartLine = firstPoint.StartLine - 1
                    OldEndLine = lastPoint.EndLine - 1
                    LineDelta = lineDelta
                    MethodToken = methodToken
                }
        | _ -> None

    /// <summary>
    /// Merges per-method segments into per-document line updates, after the merge at the end of
    /// Roslyn's <c>AbstractEditAndContinueAnalyzer.AnalyzeTrivia</c>: segments are sorted by
    /// document and old start line; a zero-delta entry is inserted when a shifted segment range ends
    /// before the next segment so the shift does not leak past it; segments overlapping a previous
    /// segment with a DIFFERENT delta cannot be expressed as line updates and are returned as method
    /// tokens to recompile instead (Roslyn recompiles the overlapping member for the same reason).
    ///
    /// The debugger applies each entry to the lines from its old line up to the next entry's old
    /// line, so a zero-delta segment that directly follows a shifted one also gets a zero-delta
    /// entry. Roslyn's merge skips every zero-delta segment, which leaves such a segment under the
    /// previous shift.
    /// </summary>
    let mergeLineShiftSegments (segments: LineShiftSegment list) : FSharpSequencePointUpdates list * int list =
        match segments with
        | [] -> [], []
        | _ ->
            let sorted =
                segments
                |> List.sortWith (fun x y ->
                    let byFile = String.CompareOrdinal(x.FileName, y.FileName)

                    if byFile <> 0 then
                        byFile
                    else
                        compare x.OldStartLine y.OldStartLine)

            let lineEdits = ResizeArray<FSharpSequencePointUpdates>()
            let documentLineEdits = ResizeArray<FSharpSourceLineUpdate>()
            let overlapRecompileTokens = ResizeArray<int>()

            let mutable currentDocumentPath = sorted.Head.FileName
            let mutable previousOldEndLine = -1
            let mutable previousLineDelta = 0

            for segment in sorted do
                let mutable skipSegment = false

                if segment.FileName <> currentDocumentPath then
                    // Store results for the previous document and switch to the next one.
                    if documentLineEdits.Count > 0 then
                        lineEdits.Add
                            {
                                FileName = currentDocumentPath
                                LineUpdates = List.ofSeq documentLineEdits
                            }

                        documentLineEdits.Clear()

                    currentDocumentPath <- segment.FileName
                    previousOldEndLine <- -1
                    previousLineDelta <- 0
                elif
                    segment.OldStartLine <= previousOldEndLine
                    && segment.LineDelta <> previousLineDelta
                then
                    // The segment overlaps the previous one with a different line delta:
                    // the method must be recompiled (the debugger filters line deltas that
                    // correspond to recompiled methods).
                    overlapRecompileTokens.Add segment.MethodToken
                    skipSegment <- true

                if not skipSegment then
                    // Reset the delta to 0 for the lines between the previous segment and this one.
                    if documentLineEdits.Count > 0 && segment.OldStartLine > previousOldEndLine + 1 then
                        documentLineEdits.Add
                            {
                                OldLine = previousOldEndLine + 1
                                NewLine = previousOldEndLine + 1
                            }

                        previousLineDelta <- 0

                    // Skip a segment with the delta already in effect: a zero-delta segment with no
                    // shift before it, or a repeated delta.
                    if segment.LineDelta <> previousLineDelta then
                        documentLineEdits.Add
                            {
                                OldLine = segment.OldStartLine
                                NewLine = segment.OldStartLine + segment.LineDelta
                            }

                    previousOldEndLine <- max previousOldEndLine segment.OldEndLine
                    previousLineDelta <- segment.LineDelta

            if documentLineEdits.Count > 0 then
                lineEdits.Add
                    {
                        FileName = currentDocumentPath
                        LineUpdates = List.ofSeq documentLineEdits
                    }

            List.ofSeq lineEdits, List.ofSeq overlapRecompileTokens
