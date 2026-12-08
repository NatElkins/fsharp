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

    [<Fact>]
    let ``Optional debug-data read degrades only for ordinary unreadable-file failures`` () =
        let unreadableFailures: exn list =
            [ IOException "I/O failure"
              UnauthorizedAccessException "denied"
              System.Security.SecurityException "security policy"
              NotSupportedException "unsupported path" ]

        for failure in unreadableFailures do
            let result =
                FSharpHotReloadFileSystem.tryReadAllBytes (fun _ -> raise failure) "restricted.pdb"

            Assert.True(result.IsNone)

        Assert.Throws<OperationCanceledException>(fun () ->
            FSharpHotReloadFileSystem.tryReadAllBytes
                (fun _ -> raise (OperationCanceledException "cancelled"))
                "restricted.pdb"
            |> ignore)
        |> ignore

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


    let private libSource (generation: int) =
        $"""
module SessionLib

let libValue () = "lib generation {generation}"
"""

    let private userStringsOf (delta: FSharpHotReloadDelta) =
        delta.UserStringUpdates |> List.map (fun struct (_, _, value) -> value)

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
