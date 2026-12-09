#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.IO
open System.Reflection
open System.Reflection.Emit
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open System.Text
open System.Threading
open System.Threading.Tasks
open Xunit

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.HotReload
open FSharp.Compiler.HotReloadBaseline
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Test
open FSharp.Test.Utilities

open FSharp.Compiler.Service.Tests.Common

/// Tests for the FSharpHotReloadSession entity (the F# DebuggingSession analogue):
/// independent session instances, per-project committed baselines and generation chains
/// inside one session, solution-wide commit/discard, and session-wide capabilities.
[<Collection(nameof NotThreadSafeResourceCollection)>]
module HotReloadSessionTests =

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

    /// Project options with the output passed as `-o:` so the project identity
    /// (FSharpProjectIdentifier = projectFileName * "-o:" output) carries the output path.
    let private prepareProjectOptions
        (checker: FSharpChecker)
        (fsPath: string)
        (dllPath: string)
        (source: string)
        (extraOptions: string list)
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
                |> Array.append (List.toArray extraOptions)
                |> Array.append
                    [| "--target:library"
                       "--langversion:preview"
                       "--optimize-"
                       "--debug:portable"
                       "--deterministic"
                       $"-o:{dllPath}" |] }

    let private compileProject (checker: FSharpChecker) (projectOptions: FSharpProjectOptions) =
        let argv =
            Array.concat [ [| "fsc.exe" |]; projectOptions.OtherOptions; projectOptions.SourceFiles ]

        let diagnostics, exOpt = checker.Compile(argv) |> Async.RunSynchronouslyImmediate

        let errors =
            diagnostics
            |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)

        match errors, exOpt with
        | [||], None -> ()
        | errs, _ -> failwithf "Compilation failed: %A" (errs |> Array.map (fun d -> d.Message))

    let private createProjectSnapshot (projectOptions: FSharpProjectOptions) =
        FSharpProjectSnapshot.FromOptions(projectOptions, DocumentSource.FileSystem)
        |> Async.RunSynchronouslyImmediate

    let private withProjectDir (testName: string) (action: string -> unit) =
        let projectDir =
            Path.Combine(Path.GetTempPath(), testName, Guid.NewGuid().ToString("N"))

        Directory.CreateDirectory(projectDir) |> ignore

        try
            action projectDir
        finally
            try
                Directory.Delete(projectDir, true)
            with _ ->
                ()

    let private writeAndCompile (checker: FSharpChecker) (fsPath: string) (options: FSharpProjectOptions) (source: string) =
        File.WriteAllText(fsPath, source)
        checker.NotifyFileChanged(fsPath, options) |> Async.RunSynchronouslyImmediate
        compileProject checker options

    let private addProjectOrFail (session: FSharpHotReloadSession) snapshot =
        match session.AddProject(snapshot) |> Async.RunSynchronouslyImmediate with
        | Ok() -> ()
        | Error error -> failwithf "AddProject failed: %A" error

    let private emitOrFail (session: FSharpHotReloadSession) snapshot =
        match session.EmitDelta(snapshot) |> Async.RunSynchronouslyImmediate with
        | Ok delta -> delta
        | Error error -> failwithf "EmitDelta failed: %A" error

    let private projectViewOrFail (session: FSharpHotReloadSession) snapshot =
        match session.TryGetProjectView(snapshot) with
        | ValueSome view -> view
        | ValueNone -> failwith "Expected a session view for the project."


    let private libSource (generation: int) =
        $"""
module SessionLib

let libValue () = "lib generation {generation}"
"""

    let private appSource (generation: int) =
        $"""
module SessionApp

let appValue () = "app generation {generation}"
"""

    [<Fact>]
    let ``A PDB from the previous build cannot supply debug information for a different DLL`` () =
        withProjectDir "fcs-hotreload-stale-pdb" (fun projectDir ->
            let sourcePath = Path.Combine(projectDir, "Library.fs")
            let outputPath = Path.Combine(projectDir, "Library.dll")
            let pdbPath = Path.ChangeExtension(outputPath, ".pdb")
            let checker = createChecker ()
            let options = prepareProjectOptions checker sourcePath outputPath (libSource 0) []
            writeAndCompile checker sourcePath options (libSource 0)
            let originalPdb = File.ReadAllBytes pdbPath
            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot options)

            writeAndCompile checker sourcePath options (libSource 1)
            File.WriteAllBytes(pdbPath, originalPdb)
            let snapshot = createProjectSnapshot options

            match session.EmitDelta(snapshot) |> Async.RunSynchronouslyImmediate with
            | Error(FSharpHotReloadError.UnsupportedEdit [ edit ]) -> Assert.Contains("portable PDB", edit.Message)
            | other -> failwithf "Expected the edit without matching debug data to be refused, got %A" other

            use nextSession = checker.CreateHotReloadSession()
            addProjectOrFail nextSession snapshot
            Assert.True((projectViewOrFail nextSession snapshot).Project.Committed.Baseline.PortablePdb.IsNone)

            // The refusal staged nothing, so the rebuilt PDB makes the same edit apply.
            writeAndCompile checker sourcePath options (libSource 1)
            let delta = emitOrFail session snapshot
            Assert.NotEmpty(delta.IL)
            Assert.True(delta.Pdb.IsSome))

    /// Rebuilds the output and restores its previous timestamp, so only the bytes identify the new image.
    let private rebuildKeepingTimestamp checker sourcePath (outputPath: string) options source =
        let writeTime = File.GetLastWriteTimeUtc outputPath
        writeAndCompile checker sourcePath options source
        File.SetLastWriteTimeUtc(outputPath, writeTime)

    let private userStringsOf (delta: FSharpHotReloadDelta) =
        delta.UserStringUpdates |> List.map (fun struct (_, _, value) -> value)

    [<Fact>]
    let ``A rebuilt output with an unchanged timestamp supplies delta method rows from the rebuilt image`` () =
        withProjectDir "fcs-hotreload-same-timestamp-delta" (fun projectDir ->
            let sourcePath = Path.Combine(projectDir, "Library.fs")
            let outputPath = Path.Combine(projectDir, "Library.dll")
            let otherFunction = "let otherValue () = \"other\"\n"
            let checker = createChecker ()
            let options = prepareProjectOptions checker sourcePath outputPath (libSource 0) []
            writeAndCompile checker sourcePath options (libSource 0 + otherFunction)
            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot options)

            // Moving the edited function changes its MethodDef row in the rebuilt image.
            let reordered =
                (libSource 1).Replace("let libValue", otherFunction + "let libValue")

            rebuildKeepingTimestamp checker sourcePath outputPath options reordered

            // The move can also recompile 'otherValue', so check only the strings of the edited function.
            let userStrings = userStringsOf (emitOrFail session (createProjectSnapshot options))
            Assert.Contains("lib generation 1", userStrings)
            Assert.DoesNotContain("lib generation 0", userStrings))

    [<Fact>]
    let ``A rebuilt output with an unchanged timestamp supplies baseline definitions from the rebuilt image`` () =
        withProjectDir "fcs-hotreload-same-timestamp-baseline" (fun projectDir ->
            let sourcePath = Path.Combine(projectDir, "Library.fs")
            let outputPath = Path.Combine(projectDir, "Library.dll")

            let sourceWithAddedFunction (generation: int) =
                libSource 0 + $"\nlet added () = \"added generation {generation}\"\n"

            let checker = createChecker ()
            let options = prepareProjectOptions checker sourcePath outputPath (libSource 0) []
            writeAndCompile checker sourcePath options (libSource 0)

            do
                use firstSession = checker.CreateHotReloadSession()
                addProjectOrFail firstSession (createProjectSnapshot options)

            rebuildKeepingTimestamp checker sourcePath outputPath options (sourceWithAddedFunction 1)

            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot options)

            writeAndCompile checker sourcePath options (sourceWithAddedFunction 2)
            let delta = emitOrFail session (createProjectSnapshot options)
            Assert.Equal<string list>([ "added generation 2" ], userStringsOf delta))

    [<Fact>]
    let ``A failed AddProject with a new output path keeps the last captured output path`` () =
        withProjectDir "fcs-hotreload-failed-output-path" (fun projectDir ->
            let sourcePath = Path.Combine(projectDir, "Library.fs")
            let outputPath = Path.Combine(projectDir, "Library.dll")
            let checker = createChecker ()
            let options = prepareProjectOptions checker sourcePath outputPath (libSource 0) []

            // Without an output option, the session only knows the path given to AddProject.
            let optionsWithoutOutput =
                { options with
                    OtherOptions =
                        options.OtherOptions
                        |> Array.filter (fun option -> not (option.StartsWith("-o:", StringComparison.Ordinal))) }

            let snapshot () = createProjectSnapshot optionsWithoutOutput

            writeAndCompile checker sourcePath options (libSource 0)
            use session = checker.CreateHotReloadSession()

            match session.AddProject(snapshot (), outputPath = outputPath) |> Async.RunSynchronouslyImmediate with
            | Ok() -> ()
            | Error error -> failwithf "AddProject failed: %A" error

            let missingOutputPath = Path.Combine(projectDir, "Missing.dll")

            match session.AddProject(snapshot (), outputPath = missingOutputPath) |> Async.RunSynchronouslyImmediate with
            | Error(FSharpHotReloadError.DeltaEmissionFailed _) -> ()
            | other -> failwithf "Expected the missing output to fail the capture, got %A" other

            writeAndCompile checker sourcePath options (libSource 1)
            checker.NotifyFileChanged(sourcePath, optionsWithoutOutput) |> Async.RunSynchronouslyImmediate

            let delta = emitOrFail session (snapshot ())
            Assert.Equal<string list>([ "lib generation 1" ], userStringsOf delta))

    [<Fact>]
    let ``Disk baseline tokens retain original metadata order for anonymous records`` () =
        withProjectDir "fcs-hotreload-session-original-metadata" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")

            let source greeting =
                $"""
namespace Sample

type Type =
    static member GetMessage() =
        let value = {{| Name = "watch"; Prefix = "{greeting}" |}}
        value.Prefix + ", " + value.Name
"""

            File.WriteAllText(fsPath, source "Hello")
            let checker = createChecker ()
            let options = prepareProjectOptions checker fsPath dllPath (source "Hello") []
            compileProject checker options

            use session = checker.CreateHotReloadSession()
            let snapshot = createProjectSnapshot options
            addProjectOrFail session snapshot
            let baseline = (projectViewOrFail session snapshot).Project.Committed.Baseline

            use peReader = new PEReader(ImmutableArray.CreateRange(File.ReadAllBytes dllPath))
            let reader = peReader.GetMetadataReader()

            let typeName handle =
                let definition = reader.GetTypeDefinition handle
                let ns = reader.GetString definition.Namespace
                let name = reader.GetString definition.Name
                if String.IsNullOrEmpty ns then name else ns + "." + name

            for KeyValue(name, token) in baseline.Definitions.Types do
                Assert.Equal(name, typeName (MetadataTokens.TypeDefinitionHandle(token &&& 0x00ffffff)))

            for KeyValue(key, token) in baseline.Definitions.Methods do
                let definition = reader.GetMethodDefinition(MetadataTokens.MethodDefinitionHandle(token &&& 0x00ffffff))
                Assert.Equal(key.DeclaringType, typeName (definition.GetDeclaringType()))
                Assert.Equal(key.Name, reader.GetString definition.Name)

            Assert.Equal<byte>(File.ReadAllBytes(Path.ChangeExtension(dllPath, ".pdb")), baseline.PortablePdb.Value.Bytes)

            writeAndCompile checker fsPath options (source "Welcome")
            let delta = emitOrFail session (createProjectSnapshot options)

            use deltaProvider = MetadataReaderProvider.FromMetadataImage(ImmutableArray.CreateRange delta.Metadata)
            let deltaReader = deltaProvider.GetMetadataReader()
            Assert.Equal(0, deltaReader.GetTableRowCount TableIndex.TypeSpec)
            Assert.Equal(0, deltaReader.GetTableRowCount TableIndex.MemberRef)
            let methodToken = Assert.Single(delta.UpdatedMethods)
            Assert.Equal("GetMessage", reader.GetString(reader.GetMethodDefinition(MetadataTokens.MethodDefinitionHandle(methodToken &&& 0x00ffffff)).Name)))

    /// Applies an assembly or module attribute edit with `applyEdit`, which writes the source and emits.
    /// The session must require a restart, and a later edit that restores the attributes must apply.
    let private requireRestartForAssemblyAttributeEdit
        (edit: string)
        (withMethodEdit: bool)
        (applyEdit: FSharpChecker -> string -> FSharpProjectOptions -> FSharpHotReloadSession -> string -> Result<FSharpHotReloadDelta, FSharpHotReloadError>)
        =
        withProjectDir "fcs-hotreload-assembly-attribute" (fun projectDir ->
            let path = Path.Combine(projectDir, "Library.fs")
            let output = Path.Combine(projectDir, "Library.dll")

            // Each attribute: target, source text, attribute type name, expected value blob.
            let stringValue (text: string) =
                BitConverter.ToString [| 1uy; 0uy; byte text.Length; yield! Encoding.UTF8.GetBytes text; 0uy; 0uy |]

            let description text =
                "assembly", $"System.Reflection.AssemblyDescription(\"{text}\")", "AssemblyDescriptionAttribute", stringValue text

            let company =
                "assembly", "System.Reflection.AssemblyCompany(\"Contoso\")", "AssemblyCompanyAttribute", stringValue "Contoso"

            // The parser rejects the module keyword as an attribute target; the escaped identifier names the same target.
            let unverifiableCode =
                "``module``", "System.Security.UnverifiableCode", "UnverifiableCodeAttribute", BitConverter.ToString [| 1uy; 0uy; 0uy; 0uy |]

            // Every case keeps the same `do ()` binding, so the attribute is the only declaration that changes.
            let before, after =
                match edit with
                | "changed" -> [ description "v1" ], [ description "v2" ]
                | "added" -> [ description "v1" ], [ description "v1"; company ]
                | "removed" -> [ description "v1"; company ], [ description "v1" ]
                | "module" -> [ description "v1" ], [ description "v1"; unverifiableCode ]
                | other -> failwithf "Unknown edit %s" other

            let source attributes (value: int) =
                let attributeLines =
                    attributes
                    |> List.map (fun (target, text, _, _) -> $"[<{target}: {text}>]\n")
                    |> String.concat ""

                $"module Library\n{attributeLines}do ()\nlet f () = {value}\n"

            let expected attributes =
                attributes
                |> List.map (fun (target: string, _, name, value) -> target.Trim '`', name, value)

            let editedNames =
                [ for target: string, _, name, _ in before @ after -> target.Trim '`', name ] |> set

            let readModuleLevelAttributes () =
                use image = new PEReader(new MemoryStream(File.ReadAllBytes output))
                let reader = image.GetMetadataReader()

                let describe target (handles: CustomAttributeHandleCollection) =
                    [ for handle in handles do
                          let attribute = reader.GetCustomAttribute handle
                          let constructor = reader.GetMemberReference(MemberReferenceHandle.op_Explicit attribute.Constructor)
                          let attributeType = reader.GetTypeReference(TypeReferenceHandle.op_Explicit constructor.Parent)
                          target, reader.GetString attributeType.Name, BitConverter.ToString(reader.GetBlobBytes attribute.Value) ]

                [
                    yield! describe "assembly" (reader.GetAssemblyDefinition().GetCustomAttributes())
                    yield! describe "module" (reader.GetModuleDefinition().GetCustomAttributes())
                ]
                |> List.partition (fun (target, name, _) -> editedNames.Contains((target, name)))

            let checker = createChecker ()
            let baseline = source before 1
            let options = prepareProjectOptions checker path output baseline []
            writeAndCompile checker path options baseline
            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot options)
            let baselineEdited, baselineOther = readModuleLevelAttributes ()

            let applyEdit = applyEdit checker path options session

            match applyEdit (source after (if withMethodEdit then 2 else 1)) with
            | Error(FSharpHotReloadError.UnsupportedEdit [ rudeEdit ]) ->
                Assert.Equal("Adding, removing or changing an assembly or module attribute requires a rebuild.", rudeEdit.Message)
            | Ok delta ->
                failwithf
                    "Expected a restart, got a delta with %d updated methods and %d updated types"
                    delta.UpdatedMethods.Length
                    delta.UpdatedTypes.Length
            | Error error -> failwithf "Expected a restart, got %A" error

            // The images confirm the scenario: only the edited attributes differ.
            let editedEdited, editedOther = readModuleLevelAttributes ()
            Assert.Equal<(string * string * string) list>(expected before, baselineEdited)
            Assert.Equal<(string * string * string) list>(expected after, editedEdited)
            Assert.Equal<(string * string * string) list>(baselineOther, editedOther)

            // A rejected edit does not change the session. With the attributes restored, a body edit applies.
            match applyEdit (source before 3) with
            | Ok delta -> Assert.Equal(1, delta.UpdatedMethods.Length)
            | Error error -> failwithf "Expected a delta after the attributes were restored, got %A" error)

    [<Theory>]
    [<InlineData("changed", false)>]
    [<InlineData("changed", true)>]
    [<InlineData("added", false)>]
    [<InlineData("added", true)>]
    [<InlineData("removed", false)>]
    [<InlineData("removed", true)>]
    [<InlineData("module", false)>]
    let ``EmitDelta requires a restart for an assembly attribute edit`` (edit: string, withMethodEdit: bool) =
        requireRestartForAssemblyAttributeEdit edit withMethodEdit (fun checker path options session source ->
            writeAndCompile checker path options source
            session.EmitDelta(createProjectSnapshot options) |> Async.RunSynchronouslyImmediate)

    [<Fact>]
    let ``Two independent sessions emit deltas without interference`` () =
        withProjectDir "fcs-hotreload-session-independent" (fun projectDir ->
            let fsPathA = Path.Combine(projectDir, "LibraryA.fs")
            let dllPathA = Path.Combine(projectDir, "LibraryA.dll")
            let fsPathB = Path.Combine(projectDir, "LibraryB.fs")
            let dllPathB = Path.Combine(projectDir, "LibraryB.dll")

            File.WriteAllText(fsPathA, libSource 0)
            File.WriteAllText(fsPathB, appSource 0)

            let checker = createChecker ()
            let optionsA = prepareProjectOptions checker fsPathA dllPathA (libSource 0) []
            let optionsB = prepareProjectOptions checker fsPathB dllPathB (appSource 0) []

            checker.InvalidateAll()
            compileProject checker optionsA
            compileProject checker optionsB

            use sessionA = checker.CreateHotReloadSession()
            let snapshotA = createProjectSnapshot optionsA
            addProjectOrFail sessionA snapshotA

            // Session A holds an update the host has not applied yet while session B starts.
            writeAndCompile checker fsPathA optionsA (libSource 1)
            let deltaA1 = emitOrFail sessionA (createProjectSnapshot optionsA)
            Assert.NotEmpty(deltaA1.Metadata)
            Assert.NotEmpty(deltaA1.IL)
            Assert.NotEmpty(deltaA1.UpdatedMethods)

            use sessionB = checker.CreateHotReloadSession()
            let snapshotB = createProjectSnapshot optionsB
            addProjectOrFail sessionB snapshotB

            // Each session tracks exactly its own project, keyed by the snapshot identity.
            Assert.Equal<FSharpProjectIdentifier list>([ snapshotA.Identifier ], sessionA.ProjectIdentifiers)
            Assert.Equal<FSharpProjectIdentifier list>([ snapshotB.Identifier ], sessionB.ProjectIdentifiers)
            Assert.True((projectViewOrFail sessionA snapshotA).Project.Pending.IsSome)
            Assert.True((projectViewOrFail sessionB snapshotB).Project.Pending.IsNone)

            // Session B emits and commits without touching the update that session A holds.
            writeAndCompile checker fsPathB optionsB (appSource 1)
            let deltaB1 = emitOrFail sessionB (createProjectSnapshot optionsB)
            Assert.NotEmpty(deltaB1.UpdatedMethods)
            sessionB.Commit()
            Assert.True((projectViewOrFail sessionA snapshotA).Project.Pending.IsSome)

            // Session A chains its own generations.
            sessionA.Commit()
            writeAndCompile checker fsPathA optionsA (libSource 2)
            let deltaA2 = emitOrFail sessionA (createProjectSnapshot optionsA)
            Assert.Equal(deltaA1.GenerationId, deltaA2.BaseGenerationId)
            sessionA.Commit())

    [<Theory>]
    [<InlineData("-o:")>]
    [<InlineData("--out:")>]
    let ``Each output path of one project keeps its own baseline`` (outputOption: string) =
        withProjectDir "fcs-hotreload-session-output-option" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPathA = Path.Combine(projectDir, "LibraryA.dll")
            let dllPathB = Path.Combine(projectDir, "LibraryB.dll")
            File.WriteAllText(fsPath, libSource 0)

            let checker = createChecker ()

            let optionsFor dllPath =
                let options = prepareProjectOptions checker fsPath dllPath (libSource 0) []

                { options with
                    OtherOptions =
                        options.OtherOptions
                        |> Array.map (fun option ->
                            if option.StartsWith("-o:", StringComparison.Ordinal) then
                                outputOption + option.Substring(3)
                            else
                                option) }

            let optionsA = optionsFor dllPathA
            let optionsB = optionsFor dllPathB
            Assert.Equal(optionsA.ProjectFileName, optionsB.ProjectFileName)
            compileProject checker optionsA
            compileProject checker optionsB

            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot optionsA)
            addProjectOrFail session (createProjectSnapshot optionsB)
            Assert.Equal(2, session.ProjectIdentifiers.Length)

            let outputPaths =
                session.ProjectIdentifiers
                |> List.map (fun identifier -> identifier.OutputFileName)
                |> Set.ofList

            Assert.Equal<Set<string>>(Set.ofList [ dllPathA; dllPathB ], outputPaths)

            // Both outputs share source text, but each output owns its baseline and generation chain.
            writeAndCompile checker fsPath optionsA (libSource 1)
            compileProject checker optionsB
            let deltaA = emitOrFail session (createProjectSnapshot optionsA)
            let deltaB = emitOrFail session (createProjectSnapshot optionsB)
            Assert.NotEmpty(deltaA.UpdatedMethods)
            Assert.NotEmpty(deltaB.UpdatedMethods)
            Assert.NotEqual<Guid>(deltaA.GenerationId, deltaB.GenerationId)
            session.Commit())

    [<Fact>]
    let ``Disposing a session ends it without affecting other sessions`` () =
        withProjectDir "fcs-hotreload-session-dispose" (fun projectDir ->
            let fsPathA = Path.Combine(projectDir, "LibraryA.fs")
            let dllPathA = Path.Combine(projectDir, "LibraryA.dll")
            let fsPathB = Path.Combine(projectDir, "LibraryB.fs")
            let dllPathB = Path.Combine(projectDir, "LibraryB.dll")

            File.WriteAllText(fsPathA, libSource 0)
            File.WriteAllText(fsPathB, appSource 0)

            let checker = createChecker ()
            let optionsA = prepareProjectOptions checker fsPathA dllPathA (libSource 0) []
            let optionsB = prepareProjectOptions checker fsPathB dllPathB (appSource 0) []

            checker.InvalidateAll()
            compileProject checker optionsA
            compileProject checker optionsB

            let sessionA = checker.CreateHotReloadSession()
            use sessionB = checker.CreateHotReloadSession()

            addProjectOrFail sessionA (createProjectSnapshot optionsA)
            addProjectOrFail sessionB (createProjectSnapshot optionsB)

            (sessionA :> IDisposable).Dispose()

            // The disposed session refuses further work...
            Assert.Throws<ObjectDisposedException>(fun () -> sessionA.Commit()) |> ignore
            Assert.Throws<ObjectDisposedException>(fun () -> sessionA.ProjectIdentifiers |> ignore)
            |> ignore

            Assert.Throws<ObjectDisposedException>(fun () ->
                sessionA.AddProject(createProjectSnapshot optionsA) |> Async.RunSynchronously |> ignore)
            |> ignore

            // ...while the other session keeps emitting.
            writeAndCompile checker fsPathB optionsB (appSource 1)
            let deltaB = emitOrFail sessionB (createProjectSnapshot optionsB)
            Assert.NotEmpty(deltaB.Metadata)
            sessionB.Commit())

    [<Fact>]
    let ``EmitDelta for an untracked project returns NoActiveSession`` () =
        withProjectDir "fcs-hotreload-session-untracked" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")

            File.WriteAllText(fsPath, libSource 0)

            let checker = createChecker ()
            let options = prepareProjectOptions checker fsPath dllPath (libSource 0) []

            checker.InvalidateAll()
            compileProject checker options

            use session = checker.CreateHotReloadSession()

            // No AddProject: emitting is unrepresentable as anything but an error.
            match session.EmitDelta(createProjectSnapshot options) |> Async.RunSynchronouslyImmediate with
            | Error FSharpHotReloadError.NoActiveSession -> ()
            | Error other -> failwithf "Expected NoActiveSession, got %A" other
            | Ok _ -> failwith "Expected EmitDelta to fail for a project the session does not track.")

    [<Fact>]
    let ``Multi-project session keeps independent baselines and generation chains`` () =
        withProjectDir "fcs-hotreload-session-multiproject" (fun projectDir ->
            let libFsPath = Path.Combine(projectDir, "SessionLib.fs")
            let libDllPath = Path.Combine(projectDir, "SessionLib.dll")
            let appFsPath = Path.Combine(projectDir, "SessionApp.fs")
            let appDllPath = Path.Combine(projectDir, "SessionApp.dll")

            let appReferencingSource (generation: int) =
                $"""
module SessionApp

let appValue () = "app generation {generation}: " + SessionLib.libValue ()
"""

            File.WriteAllText(libFsPath, libSource 0)
            File.WriteAllText(appFsPath, appReferencingSource 0)

            let checker = createChecker ()
            let libOptions = prepareProjectOptions checker libFsPath libDllPath (libSource 0) []

            // The app project references the library's built output on disk.
            let appOptions =
                prepareProjectOptions checker appFsPath appDllPath (appReferencingSource 0) [ $"-r:{libDllPath}" ]

            checker.InvalidateAll()
            compileProject checker libOptions
            compileProject checker appOptions

            use session = checker.CreateHotReloadSession()

            // One session, two projects (AddProject twice).
            addProjectOrFail session (createProjectSnapshot libOptions)
            addProjectOrFail session (createProjectSnapshot appOptions)
            Assert.Equal(2, session.ProjectIdentifiers.Length)

            // Edit each project; each delta is emitted against ITS OWN baseline.
            writeAndCompile checker libFsPath libOptions (libSource 1)
            let libDelta1 = emitOrFail session (createProjectSnapshot libOptions)
            Assert.NotEmpty(libDelta1.UpdatedMethods)

            writeAndCompile checker appFsPath appOptions (appReferencingSource 1)
            let appDelta1 = emitOrFail session (createProjectSnapshot appOptions)
            Assert.NotEmpty(appDelta1.UpdatedMethods)

            // Distinct projects, distinct generation ids and base chains.
            Assert.NotEqual<Guid>(libDelta1.GenerationId, appDelta1.GenerationId)
            Assert.NotEqual<Guid>(libDelta1.GenerationId, appDelta1.BaseGenerationId)

            // Solution-wide commit advances BOTH pending project updates together.
            session.Commit()

            // The library's next generation chains from the library's own gen-1 id,
            // interleaved app edits do not perturb the lib chain (and vice versa).
            writeAndCompile checker libFsPath libOptions (libSource 2)
            let libDelta2 = emitOrFail session (createProjectSnapshot libOptions)
            Assert.Equal(libDelta1.GenerationId, libDelta2.BaseGenerationId)

            writeAndCompile checker appFsPath appOptions (appReferencingSource 2)
            let appDelta2 = emitOrFail session (createProjectSnapshot appOptions)
            Assert.Equal(appDelta1.GenerationId, appDelta2.BaseGenerationId)

            session.Commit())

    [<Fact>]
    let ``Discard drops pending updates so the next emit re-diffs against the committed view`` () =
        withProjectDir "fcs-hotreload-session-discard" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")

            File.WriteAllText(fsPath, libSource 0)

            let checker = createChecker ()
            let options = prepareProjectOptions checker fsPath dllPath (libSource 0) []

            checker.InvalidateAll()
            compileProject checker options

            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot options)

            writeAndCompile checker fsPath options (libSource 1)
            let delta1 = emitOrFail session (createProjectSnapshot options)

            // A second emit cannot overwrite the first update while the host still owns it.
            match session.EmitDelta(createProjectSnapshot options) |> Async.RunSynchronouslyImmediate with
            | Error(FSharpHotReloadError.UnsupportedEdit diagnostics) ->
                Assert.Contains(diagnostics, fun diagnostic -> diagnostic.Message.Contains("already pending"))
            | Error other -> failwithf "Expected UnsupportedEdit for a second pending emit, got %A" other
            | Ok _ -> failwith "Expected a second emit to be rejected while the first update is pending."

            // The host did not apply the update: discard it. The next emit diffs against the
            // unchanged committed baseline, so it builds on the same base generation.
            session.Discard()

            let delta2 = emitOrFail session (createProjectSnapshot options)
            Assert.Equal(delta1.BaseGenerationId, delta2.BaseGenerationId)

            session.Commit()

            // After the commit the next edit chains from the committed generation.
            writeAndCompile checker fsPath options (libSource 2)
            let delta3 = emitOrFail session (createProjectSnapshot options)
            Assert.Equal(delta2.GenerationId, delta3.BaseGenerationId)

            session.Commit())

    [<Fact>]
    let ``An edit that only moves code recompiles each method whose sequence points changed`` () =
        withProjectDir "fcs-hotreload-session-moved-code" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")

            let source (padding: string) =
                $"""module Sample.Lib

let helper () = 1

let target () ={padding}41
"""

            File.WriteAllText(fsPath, source " ")

            let checker = createChecker ()
            let options = prepareProjectOptions checker fsPath dllPath (source " ") []

            checker.InvalidateAll()
            compileProject checker options

            use session = checker.CreateHotReloadSession()
            let snapshot = createProjectSnapshot options
            addProjectOrFail session snapshot

            let targetToken =
                (projectViewOrFail session snapshot).Project.Committed.Baseline.Definitions.Methods
                |> Seq.pick (fun (KeyValue(key, token)) -> if key.Name = "target" then Some token else None)

            // The body of 'target' moves one column. The typed tree is the same, but the debugger
            // needs the new column, so the delta recompiles 'target' and only 'target'.
            writeAndCompile checker fsPath options (source "  ")
            let delta = emitOrFail session (createProjectSnapshot options)
            Assert.Equal<int list>([ targetToken ], delta.UpdatedMethods)
            Assert.True(delta.Pdb.IsSome)

            // The commit keeps the new sequence points, so the same build has nothing left to emit.
            session.Commit()

            match session.EmitDelta(createProjectSnapshot options) |> Async.RunSynchronouslyImmediate with
            | Error FSharpHotReloadError.NoChanges -> ()
            | Error other -> failwithf "Expected NoChanges after the commit, got %A" other
            | Ok _ -> failwith "The committed method was emitted a second time.")

    /// A delta that adds a method gives the debugger the sequence points of the method. The commit
    /// keeps them at its running token, so later builds compare the method like any other. Without a
    /// portable PDB the session compares no sequence points.
    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``A method that an edit adds updates only when a later edit changes it`` (portablePdb: bool) =
        withProjectDir "fcs-hotreload-session-added-points" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")

            // The added function comes first, so in the fresh image it takes the row that the
            // running module gives to 'keep'. The running module gives it a row after its own.
            let source (added: string) (keep: int) =
                $"""module Sample.Lib

{added}
let keep () = {keep}
"""

            File.WriteAllText(fsPath, source "" 1)
            let checker = createChecker ()

            let options =
                prepareProjectOptions checker fsPath dllPath (source "" 1) [ if not portablePdb then "--debug-" ]

            checker.InvalidateAll()
            compileProject checker options
            use session = checker.CreateHotReloadSession([ "Baseline"; "AddMethodToExistingType" ])
            addProjectOrFail session (createProjectSnapshot options)
            let committed () = (projectViewOrFail session (createProjectSnapshot options)).Project.Committed

            let tokenOf name =
                committed().Baseline.Definitions.Methods
                |> Seq.pick (fun (KeyValue(key, token)) -> if key.Name = name then Some token else None)

            let emit source =
                writeAndCompile checker fsPath options source
                session.EmitDelta(createProjectSnapshot options) |> Async.RunSynchronouslyImmediate

            let updates source =
                match emit source with
                | Ok delta -> delta.UpdatedMethods
                | Error error -> failwithf "Expected a delta, got %A" error

            let expectNoChanges source =
                match emit source with
                | Error FSharpHotReloadError.NoChanges -> ()
                | other -> failwithf "Expected NoChanges, got %A" other

            let keepToken = tokenOf "keep"
            let first = updates (source "let added () = 42" 1)
            session.Commit()
            let addedToken = tokenOf "added"
            Assert.Equal<int list>([ addedToken ], first)
            Assert.True(addedToken > keepToken)

            let firstLine token =
                committed().SequencePoints[token].Points
                |> List.pick (function
                    | SequencePoints.PdbSequencePoint.Visible point -> Some point.StartLine
                    | SequencePoints.PdbSequencePoint.Hidden _ -> None)

            if portablePdb then
                Assert.Equal(3, firstLine addedToken)
                Assert.Equal(4, firstLine keepToken)
            else
                Assert.Empty(committed().SequencePoints)

            // An idle rebuild has nothing to emit, and an edit of 'keep' updates 'keep' alone.
            expectNoChanges (source "let added () = 42" 1)
            Assert.Equal<int list>([ keepToken ], updates (source "let added () = 42" 2))
            session.Commit()

            // An edit of the added function updates it alone. A discarded update leaves the committed
            // view, so the same build emits it again.
            Assert.Equal<int list>([ addedToken ], updates (source "let added () = 43" 2))
            session.Discard()
            Assert.Equal<int list>([ addedToken ], updates (source "let added () = 43" 2))
            session.Commit()
            expectNoChanges (source "let added () = 43" 2)

            // A body that moves a column recompiles the added function for its new sequence points.
            if portablePdb then
                Assert.Equal<int list>([ addedToken ], updates (source "let added () =  43" 2))
                session.Commit()

            expectNoChanges (source "let added () =  43" 2))

    /// A module whose only declaration is a literal has a portable PDB without sequence points. The
    /// session still tracks lines: the first function an edit adds gives the debugger its first
    /// points, and a later edit that only moves its code recompiles it. Without a portable PDB the
    /// session tracks no lines.
    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``A PDB without sequence points tracks the lines of the first function an edit adds`` (portablePdb: bool) =
        withProjectDir "fcs-hotreload-session-first-points" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")

            let source (added: string) =
                $"""module Sample.Lib

[<Literal>]
let Version = 1
{added}
"""

            File.WriteAllText(fsPath, source "")
            let checker = createChecker ()

            let options =
                prepareProjectOptions checker fsPath dllPath (source "") [ if not portablePdb then "--debug-" ]

            checker.InvalidateAll()
            compileProject checker options
            use session = checker.CreateHotReloadSession([ "Baseline"; "AddMethodToExistingType" ])
            addProjectOrFail session (createProjectSnapshot options)
            let committed () = (projectViewOrFail session (createProjectSnapshot options)).Project.Committed

            Assert.Equal(portablePdb, committed().Baseline.PortablePdb.IsSome)
            Assert.Empty(committed().SequencePoints)

            let emit source =
                writeAndCompile checker fsPath options source
                session.EmitDelta(createProjectSnapshot options) |> Async.RunSynchronouslyImmediate

            let deltaOf source =
                match emit source with
                | Ok delta -> delta
                | Error error -> failwithf "Expected a delta, got %A" error

            let updates source = (deltaOf source).UpdatedMethods

            let expectNoChanges source =
                match emit source with
                | Error FSharpHotReloadError.NoChanges -> ()
                | other -> failwithf "Expected NoChanges, got %A" other

            let pdbColumns (pdb: byte[]) =
                use provider = MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.CreateRange pdb)
                let reader = provider.GetMetadataReader()

                [
                    for handle in reader.MethodDebugInformation do
                        for point in reader.GetMethodDebugInformation(handle).GetSequencePoints() do
                            if not point.IsHidden then
                                point.StartLine, point.StartColumn, point.EndColumn
                ]

            let columns token =
                committed().SequencePoints[token].Points
                |> List.choose (function
                    | SequencePoints.PdbSequencePoint.Visible point -> Some(point.StartLine, point.StartColumn, point.EndColumn)
                    | SequencePoints.PdbSequencePoint.Hidden _ -> None)

            let first = "let added (x: int) = x + 1"
            let moved = "let added (x: int) =         x + 1"
            let changed = "let added (x: int) =         x + 2"

            let added = updates (source first)
            session.Commit()

            let addedToken =
                committed().Baseline.Definitions.Methods
                |> Seq.pick (fun (KeyValue(key, token)) -> if key.Name = "added" then Some token else None)

            Assert.Equal<int list>([ addedToken ], added)
            expectNoChanges (source first)

            if portablePdb then
                Assert.Equal<(int * int * int) list>([ 5, 22, 27 ], columns addedToken)

                // The move changes no IL, so only the sequence points recompile the function. A
                // discarded update keeps the committed points, so the same build emits it again.
                Assert.Equal<int list>([ addedToken ], updates (source moved))
                session.Discard()
                let movedDelta = deltaOf (source moved)
                Assert.Equal<int list>([ addedToken ], movedDelta.UpdatedMethods)
                Assert.Equal<(int * int * int) list>([ 5, 30, 35 ], pdbColumns (Option.get movedDelta.Pdb))
                session.Commit()
                Assert.Equal<(int * int * int) list>([ 5, 30, 35 ], columns addedToken)
            else
                Assert.Empty(committed().SequencePoints)

            expectNoChanges (source moved)
            Assert.Equal<int list>([ addedToken ], updates (source changed))
            session.Commit()
            expectNoChanges (source changed))

    [<Fact>]
    let ``Capabilities are session-wide across projects`` () =
        withProjectDir "fcs-hotreload-session-capabilities" (fun projectDir ->
            let genericFsPath = Path.Combine(projectDir, "GenericLib.fs")
            let genericDllPath = Path.Combine(projectDir, "GenericLib.dll")
            let plainFsPath = Path.Combine(projectDir, "PlainLib.fs")
            let plainDllPath = Path.Combine(projectDir, "PlainLib.dll")

            let genericSource (generation: int) =
                $"""
module GenericLib

type Calculator<'T>() =
    member _.Describe(value: 'T) = sprintf "generation {generation}: %%A" value
"""

            File.WriteAllText(genericFsPath, genericSource 0)
            File.WriteAllText(plainFsPath, libSource 0)

            let checker = createChecker ()
            let genericOptions = prepareProjectOptions checker genericFsPath genericDllPath (genericSource 0) []
            let plainOptions = prepareProjectOptions checker plainFsPath plainDllPath (libSource 0) []

            checker.InvalidateAll()
            compileProject checker genericOptions
            compileProject checker plainOptions

            // Created without capabilities: Roslyn-conservative BaselineOnly default.
            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot genericOptions)
            addProjectOrFail session (createProjectSnapshot plainOptions)

            // Body-editing a member of a generic type requires the GenericUpdateMethod
            // runtime capability; without it the edit is rude.
            writeAndCompile checker genericFsPath genericOptions (genericSource 1)

            match session.EmitDelta(createProjectSnapshot genericOptions) |> Async.RunSynchronouslyImmediate with
            | Error(FSharpHotReloadError.UnsupportedEdit _) -> ()
            | Error other -> failwithf "Expected UnsupportedEdit without GenericUpdateMethod, got %A" other
            | Ok _ -> failwith "Expected generic method edit to be rude under BaselineOnly capabilities."

            // One session-wide capability update unblocks the edit...
            session.UpdateCapabilities [ "GenericUpdateMethod" ]

            let genericDelta = emitOrFail session (createProjectSnapshot genericOptions)
            Assert.NotEmpty(genericDelta.UpdatedMethods)
            Assert.Equal<string list>([ "Baseline"; "GenericUpdateMethod" ], genericDelta.RequiredCapabilities)
            session.Commit()

            // ...and is visible through EVERY project's session view (session-wide state).
            let genericView =
                match session.TryGetProjectView(createProjectSnapshot genericOptions) with
                | ValueSome view -> view
                | ValueNone -> failwith "Expected a session view for the generic project."

            let plainView =
                match session.TryGetProjectView(createProjectSnapshot plainOptions) with
                | ValueSome view -> view
                | ValueNone -> failwith "Expected a session view for the plain project."

            Assert.True(genericView.Capabilities.Supports EditAndContinueCapability.GenericUpdateMethod)
            Assert.Equal<EditAndContinueCapabilities>(genericView.Capabilities, plainView.Capabilities))

    [<Theory>]
    [<InlineData("handler")>]
    [<InlineData("module")>]
    let ``A string edit updates the edited function and reports its user string`` (shape: string) =
        // The handler shape takes a type abbreviation for a function type and sits beside lambdas.
        let source (literal: string) =
            match shape with
            | "handler" ->
                $"""
module Sample.Handlers

type HttpFunc = string -> string

let handler1 (_: HttpFunc) (ctx: string) = "{literal}"

let endpointA: (HttpFunc -> string -> string) = fun (_: HttpFunc) (ctx: string) -> "Endpoint A"
let endpointB: (HttpFunc -> string -> string) = fun (_: HttpFunc) (ctx: string) -> "Endpoint B"
"""
            | _ ->
                $"""
module SessionLib

let handler1 () = "{literal}"

let probe () = handler1 ()
"""

        withProjectDir $"fcs-hotreload-string-edit-{shape}" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let checker = createChecker ()
            let options = prepareProjectOptions checker fsPath dllPath (source "Hello World") []
            writeAndCompile checker fsPath options (source "Hello World")

            let handlerToken =
                use peReader = new PEReader(ImmutableArray.CreateRange(File.ReadAllBytes dllPath))
                let reader = peReader.GetMetadataReader()

                reader.MethodDefinitions
                |> Seq.find (fun handle -> reader.GetString(reader.GetMethodDefinition(handle).Name) = "handler1")
                |> fun handle -> MetadataTokens.GetToken(EntityHandle.op_Implicit handle)

            use session = checker.CreateHotReloadSession()
            addProjectOrFail session (createProjectSnapshot options)

            writeAndCompile checker fsPath options (source "Hello World EDITED")
            let delta = emitOrFail session (createProjectSnapshot options)

            Assert.Equal<string list>([ "Baseline" ], delta.RequiredCapabilities)
            Assert.Equal<int list>([ handlerToken ], delta.UpdatedMethods)
            Assert.Equal<string list>([ "Hello World EDITED" ], userStringsOf delta))
