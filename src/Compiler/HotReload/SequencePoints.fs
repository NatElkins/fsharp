// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// The sequence points of each method in a portable PDB. The session compares the ones the debugger
/// holds with the ones of a fresh build.
module internal FSharp.Compiler.HotReload.SequencePoints

open System
open System.Collections.Immutable
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335

/// A visible (non-hidden) sequence point in raw Portable PDB coordinates (1-based lines/columns).
type VisibleSequencePoint =
    {
        ILOffset: int
        StartLine: int
        StartColumn: int
        EndLine: int
        EndColumn: int
    }

/// A decoded sequence point: hidden points carry only their IL offset.
[<RequireQualifiedAccess>]
type PdbSequencePoint =
    | Hidden of ilOffset: int
    | Visible of VisibleSequencePoint

    member this.ILOffset =
        match this with
        | Hidden ilOffset -> ilOffset
        | Visible visible -> visible.ILOffset

/// The decoded sequence points of one method. Document is the PDB document name when every point
/// of the method is in one document, and None when the body spans documents, as `#line` can make it.
type MethodSequencePoints =
    {
        Document: string option
        Points: PdbSequencePoint list
    }

/// The sequence points of each method of a portable PDB, by MethodDef token: MethodDebugInformation
/// rows map one to one to MethodDef rows. A method without a sequence point blob has no entry, and
/// an unreadable PDB gives the empty map.
let decodeMethodSequencePoints (pdbBytes: byte[]) : Map<int, MethodSequencePoints> =
    try
        use provider =
            MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.CreateRange pdbBytes)

        let reader = provider.GetMetadataReader()
        let mutable result = Map.empty

        for rowId in 1 .. reader.MethodDebugInformation.Count do
            let handle = MetadataTokens.MethodDebugInformationHandle rowId
            let methodDebugInfo = reader.GetMethodDebugInformation handle

            if not methodDebugInfo.SequencePointsBlob.IsNil then
                let sequencePoints = methodDebugInfo.GetSequencePoints() |> List.ofSeq

                let documentName =
                    let documents = sequencePoints |> Seq.map _.Document |> Seq.distinct |> Seq.toList

                    match documents with
                    | [ single ] when not single.IsNil ->
                        let document = reader.GetDocument single
                        Some(reader.GetString document.Name)
                    | _ -> None

                let points =
                    sequencePoints
                    |> List.map (fun sp ->
                        if sp.IsHidden then
                            PdbSequencePoint.Hidden sp.Offset
                        else
                            PdbSequencePoint.Visible
                                {
                                    ILOffset = sp.Offset
                                    StartLine = sp.StartLine
                                    StartColumn = sp.StartColumn
                                    EndLine = sp.EndLine
                                    EndColumn = sp.EndColumn
                                })

                let methodToken = 0x06000000 ||| rowId

                result <-
                    Map.add
                        methodToken
                        {
                            Document = documentName
                            Points = points
                        }
                        result

        result
    with :? BadImageFormatException ->
        Map.empty
