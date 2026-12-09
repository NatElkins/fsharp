#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open System
open System.IO
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open Xunit

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.Text
open FSharp.Test
open FSharp.Test.Utilities

open FSharp.Compiler.Service.Tests.Common

/// Debugger line updates for edits that only move code, over ordinary builds.
[<Collection(nameof NotThreadSafeResourceCollection)>]
module ActiveStatementTests =


    let private createChecker () =
        FSharpChecker.Create(
            keepAssemblyContents = true,
            keepAllBackgroundResolutions = false,
            keepAllBackgroundSymbolUses = false,
            enableBackgroundItemKeyStoreAndSemanticClassification = false,
            enablePartialTypeChecking = false,
            captureIdentifiersWhenParsing = false,
            useTransparentCompiler = CompilerAssertHelpers.UseTransparentCompiler
        )

    /// Snapshot of the project's CURRENT on-disk state (snapshots are immutable and
    /// content-versioned, so each edit needs a fresh one).
    let private snapshotOf (projectOptions: FSharpProjectOptions) =
        FSharpProjectSnapshot.FromOptions(projectOptions, DocumentSource.FileSystem)
        |> Async.RunSynchronouslyImmediate

    let private prepareProjectOptions
        (checker: FSharpChecker)
        (fsPath: string)
        (dllPath: string)
        (source: string)
        =
        let projectOptions, _ =
            checker.GetProjectOptionsFromScript(
                fsPath,
                SourceText.ofString source,
                assumeDotNetFramework = false,
                useSdkRefs = true,
                useFsiAuxLib = false
            )
            |> Async.RunSynchronouslyImmediate

        { projectOptions with
            SourceFiles = [| fsPath |]
            OtherOptions =
                projectOptions.OtherOptions
                |> Array.append
                    [| "--target:library"
                       "--langversion:preview"
                       "--optimize-"
                       "--debug:portable"
                       "--deterministic"
                       $"--out:{dllPath}" |] }

    let private compile (checker: FSharpChecker) (projectOptions: FSharpProjectOptions) =
        let argv =
            Array.concat [ [| "fsc.exe" |]; projectOptions.OtherOptions; projectOptions.SourceFiles ]

        let diagnostics, exOpt = checker.Compile(argv) |> Async.RunSynchronouslyImmediate

        let errors =
            diagnostics
            |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)

        match errors, exOpt with
        | [||], None -> ()
        | errs, _ -> failwithf "Compilation failed: %A" (errs |> Array.map (fun d -> d.Message))

    let private getMethodToken (dllPath: string) (declaringType: string) (methodName: string) =
        use peReader = new PEReader(File.OpenRead(dllPath))
        let metadataReader = peReader.GetMetadataReader()

        metadataReader.MethodDefinitions
        |> Seq.tryPick (fun handle ->
            let methodDef = metadataReader.GetMethodDefinition(handle)
            let typeDef = metadataReader.GetTypeDefinition(methodDef.GetDeclaringType())

            if
                metadataReader.GetString(typeDef.Name) = declaringType
                && metadataReader.GetString(methodDef.Name) = methodName
            then
                Some(MetadataTokens.GetToken(EntityHandle.op_Implicit handle))
            else
                None)
        |> Option.defaultWith (fun () -> failwithf "Method %s::%s not found in %s" declaringType methodName dllPath)

    let private withProject (testName: string) (action: string -> string -> unit) =
        let projectDir =
            Path.Combine(Path.GetTempPath(), testName, Guid.NewGuid().ToString("N"))

        Directory.CreateDirectory(projectDir) |> ignore
        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        try
            action fsPath dllPath
        finally
            try
                Directory.Delete(projectDir, true)
            with _ ->
                ()

    // ------------------------------------------------------------------------------------------
    // Line-shift edits

    let private lineShiftBaselineSource =
        """module Sample.Lib

let helper () = 1

let target () = 41
"""

    // Two comment lines above 'target' shift it down without any semantic change.
    let private lineShiftUpdatedSource =
        """module Sample.Lib

let helper () = 1

// shifted
// shifted again
let target () = 41
"""

    [<Fact>]
    let ``Line-shift edit produces sequence point updates without method body rows`` () =
        withProject "fcs-hotreload-lineshift" (fun fsPath dllPath ->
            File.WriteAllText(fsPath, lineShiftBaselineSource)
            let checker = createChecker ()
            let projectOptions = prepareProjectOptions checker fsPath dllPath lineShiftBaselineSource

            checker.InvalidateAll()
            compile checker projectOptions

            use session = checker.CreateHotReloadSession()

            match session.AddProject(snapshotOf projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "Failed to start session: %A" error
            | Ok() -> ()

            File.WriteAllText(fsPath, lineShiftUpdatedSource)
            checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
            compile checker projectOptions

            match session.EmitDelta(snapshotOf projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "Expected a line-update-only delta, got error: %A" error
            | Ok delta ->
                // A pure line shift recompiles nothing: no metadata/IL rows, no generation.
                Assert.Empty(delta.Metadata)
                Assert.Empty(delta.IL)
                Assert.Empty(delta.UpdatedMethods)
                Assert.Empty(delta.AddedOrChangedMethods)
                Assert.Equal(Guid.Empty, delta.GenerationId)

                let updates = Assert.Single(delta.SequencePointUpdates)
                Assert.EndsWith("Library.fs", updates.FileName)

                // 'helper' is unshifted (zero-delta segments are never emitted); 'target' is the
                // last method of the document, so exactly one line update is expected.
                let lineUpdate = Assert.Single(updates.LineUpdates)
                Assert.Equal(2, lineUpdate.NewLine - lineUpdate.OldLine)

                // The update starts at 'target''s old (zero-based) start line: 'let target () = 41'
                // is the fifth line (index 4) of the baseline source.
                Assert.Equal(4, lineUpdate.OldLine)

                // Line-only updates are pending debugger work too. Discard must leave the old
                // sequence-point view intact so the same source edit is offered again.
                session.Discard()

                match session.EmitDelta(snapshotOf projectOptions) |> Async.RunSynchronouslyImmediate with
                | Error error -> failwithf "Expected discarded line update to be offered again, got: %A" error
                | Ok discardedDelta -> Assert.Single(discardedDelta.SequencePointUpdates) |> ignore

                session.Commit()

                match session.EmitDelta(snapshotOf projectOptions) |> Async.RunSynchronouslyImmediate with
                | Error FSharpHotReloadError.NoChanges -> ()
                | Error error -> failwithf "Expected NoChanges after committing line update, got: %A" error
                | Ok _ -> failwith "Committed line update was emitted a second time.")

    // 'first' and 'second' sit on adjacent lines.
    let private adjacentBaselineSource =
        """module Sample.Lib


let first () = 1
let second () = 2
"""

    // 'first' moves up a line and the blank line moves between the functions, so 'second' keeps
    // its line.
    let private adjacentUpdatedSource =
        """module Sample.Lib

let first () = 1

let second () = 2
"""

    // 'second' moves up a line, next to 'first' again.
    let private adjacentRejoinedSource =
        """module Sample.Lib

let first () = 1
let second () = 2
"""

    /// The line that a document's line updates give an old zero-based line: the last entry at or
    /// before the line applies its delta.
    let private mapLine (updates: FSharpSourceLineUpdate list) (oldLine: int) =
        updates
        |> List.filter (fun update -> update.OldLine <= oldLine)
        |> List.tryLast
        |> Option.map (fun update -> oldLine + update.NewLine - update.OldLine)
        |> Option.defaultValue oldLine

    /// The zero-based start line of the first visible sequence point of each method, from the PDB.
    let private firstLines (dllPath: string) (methodNames: string list) =
        use provider =
            MetadataReaderProvider.FromPortablePdbStream(File.OpenRead(Path.ChangeExtension(dllPath, ".pdb")))

        let reader = provider.GetMetadataReader()

        methodNames
        |> List.map (fun name ->
            let rowId = getMethodToken dllPath "Lib" name &&& 0x00FFFFFF
            let info = reader.GetMethodDebugInformation(MetadataTokens.MethodDebugInformationHandle rowId)
            let point = info.GetSequencePoints() |> Seq.find (fun point -> not point.IsHidden)
            point.StartLine - 1)

    [<Fact>]
    let ``A line update ends its shift before an adjacent method that keeps its line`` () =
        withProject "fcs-hotreload-adjacent" (fun fsPath dllPath ->
            File.WriteAllText(fsPath, adjacentBaselineSource)
            let checker = createChecker ()
            let projectOptions = prepareProjectOptions checker fsPath dllPath adjacentBaselineSource

            checker.InvalidateAll()
            compile checker projectOptions

            use session = checker.CreateHotReloadSession()

            match session.AddProject(snapshotOf projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "Failed to start session: %A" error
            | Ok() -> ()

            let names = [ "first"; "second" ]

            // Builds the edit and returns the lines of the build before it.
            let edit (source: string) =
                let oldLines = firstLines dllPath names
                File.WriteAllText(fsPath, source)
                checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
                compile checker projectOptions
                oldLines

            // The map must be the expected one, and it must take the old PDB lines to the new ones.
            let emitAndCheck (oldLines: int list) (expected: FSharpSourceLineUpdate list) =
                match session.EmitDelta(snapshotOf projectOptions) |> Async.RunSynchronouslyImmediate with
                | Error error -> failwithf "Expected a line update, got %A" error
                | Ok delta ->
                    Assert.Empty(delta.UpdatedMethods)
                    let updates = Assert.Single(delta.SequencePointUpdates)
                    Assert.Equal<FSharpSourceLineUpdate list>(expected, updates.LineUpdates)
                    Assert.Equal<int list>(firstLines dllPath names, oldLines |> List.map (mapLine updates.LineUpdates))

            // 'first' moves from line 3 to 2. 'second' stays on line 4, so the shift ends there.
            let oldLines = edit adjacentUpdatedSource
            let expected = [ { OldLine = 3; NewLine = 2 }; { OldLine = 4; NewLine = 4 } ]
            emitAndCheck oldLines expected

            // Discard offers the same map again. Commit keeps the new lines, so nothing is left.
            session.Discard()
            emitAndCheck oldLines expected
            session.Commit()

            match session.EmitDelta(snapshotOf projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error FSharpHotReloadError.NoChanges -> ()
            | other -> failwithf "Expected NoChanges after the commit, got %A" other

            // The next edit maps from the committed lines: 'second' moves from line 4 to 3.
            let committedLines = edit adjacentRejoinedSource
            emitAndCheck committedLines [ { OldLine = 4; NewLine = 3 } ]
            session.Commit())
