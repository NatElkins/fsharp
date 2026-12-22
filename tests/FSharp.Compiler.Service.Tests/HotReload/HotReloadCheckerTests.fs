#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open System
open System.IO
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open Xunit

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.CodeAnalysis.Workspace
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.Text
open FSharp.Test
open FSharp.Test.Utilities

open FSharp.Compiler.Service.Tests.Common

[<Collection(nameof NotThreadSafeResourceCollection)>]
module HotReloadCheckerTests =

    let private baselineSource =
        """
namespace Sample

type Type =
    static member GetValue() = 1
"""

    let private updatedSource =
        """
namespace Sample

type Type =
    static member GetValue() = 2
"""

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

    let private compileProject (checker: FSharpChecker) (projectOptions: FSharpProjectOptions) =
        let argv =
            Array.concat [ [| "fsc.exe" |]; projectOptions.OtherOptions; projectOptions.SourceFiles ]

        let diagnostics, exOpt =
            checker.Compile(argv)
            |> Async.RunSynchronouslyImmediate

        let errors =
            diagnostics
            |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)

        match errors, exOpt with
        | [||], None -> ()
        | errs, _ ->
            failwithf "Compilation failed: %A" (errs |> Array.map (fun d -> d.Message))


    let private withTrackedResourceInput (projectOptions: FSharpProjectOptions) (resourcePath: string) =
        { projectOptions with
            OtherOptions =
                projectOptions.OtherOptions
                |> Array.append [| $"--resource:{resourcePath},HotReloadPayload" |] }

    let private toWorkspaceCompilerArgs (projectOptions: FSharpProjectOptions) =
        Array.append projectOptions.OtherOptions projectOptions.SourceFiles

    let private createProjectSnapshot (projectOptions: FSharpProjectOptions) =
        FSharpProjectSnapshot.FromOptions(projectOptions, DocumentSource.FileSystem)
        |> Async.RunSynchronouslyImmediate

    let private getMethodTokenInfos (dllPath: string) =
        use stream = File.OpenRead(dllPath)
        use peReader = new PEReader(stream)
        let metadataReader = peReader.GetMetadataReader()

        metadataReader.MethodDefinitions
        |> Seq.map (fun handle ->
            let methodDef = metadataReader.GetMethodDefinition(handle)
            let declaringType = metadataReader.GetTypeDefinition(methodDef.GetDeclaringType())
            let declaringTypeName = metadataReader.GetString(declaringType.Name)
            let methodName = metadataReader.GetString(methodDef.Name)
            let token = MetadataTokens.GetToken(EntityHandle.op_Implicit handle)
            declaringTypeName, methodName, token)
        |> Seq.toList

    let private getMethodToken (dllPath: string) (declaringType: string) (methodName: string) =
        getMethodTokenInfos dllPath
        |> List.tryFind (fun (typeName, name, _) -> typeName = declaringType && name = methodName)
        |> Option.map (fun (_, _, token) -> token)
        |> Option.defaultWith (fun () ->
            let available =
                getMethodTokenInfos dllPath
                |> List.map (fun (typeName, name, token) -> sprintf "%s::%s (0x%08X)" typeName name token)
                |> String.concat "; "

            failwithf
                "Failed to find method token for %s::%s in '%s'. Available methods: %s"
                declaringType
                methodName
                dllPath
                available)


    [<Fact>]
    let ``Workspace project snapshots drive hot reload session lifecycle`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-checker-workspace", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")
        let projectPath = Path.Combine(projectDir, "Library.fsproj")
        File.WriteAllText(projectPath, "<Project Sdk=\"Microsoft.NET.Sdk\"></Project>")
        File.WriteAllText(fsPath, baselineSource)

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath baselineSource
        let workspace = FSharpWorkspace(checker)
        let fileUri = Uri(fsPath)

        checker.InvalidateAll()
        compileProject checker projectOptions

        let projectIdentifier =
            workspace.Projects.AddOrUpdate(projectPath, dllPath, toWorkspaceCompilerArgs projectOptions)

        let baselineSnapshot =
            workspace.Query.GetProjectSnapshot(projectIdentifier)
            |> Option.defaultWith (fun () -> failwith "Expected workspace baseline snapshot.")

        use session = checker.CreateHotReloadSession()

        match session.AddProject(baselineSnapshot) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start hot reload session from workspace snapshot: %A" error
        | Ok () -> ()

        File.WriteAllText(fsPath, updatedSource)
        workspace.Files.Close(fileUri)
        compileProject checker projectOptions

        workspace.Projects.AddOrUpdate(projectPath, dllPath, toWorkspaceCompilerArgs projectOptions)
        |> ignore

        let updatedSnapshot =
            workspace.Query.GetProjectSnapshot(projectIdentifier)
            |> Option.defaultWith (fun () -> failwith "Expected workspace updated snapshot.")

        match session.EmitDelta(updatedSnapshot) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "EmitDelta failed for workspace snapshot input: %A" error
        | Ok delta ->
            Assert.NotEmpty(delta.Metadata)
            Assert.NotEmpty(delta.IL)
            Assert.NotEmpty(delta.UpdatedMethods)

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``EmitDelta rejects stale output assembly`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-stale-output", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        File.WriteAllText(fsPath, baselineSource)

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath baselineSource

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        File.WriteAllText(fsPath, updatedSource)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate

        // A timestamp-only touch is not proof that the edited source was rebuilt. The output
        // bytes are unchanged, so stale-output detection must still reject the update.
        File.SetLastWriteTimeUtc(dllPath, File.GetLastWriteTimeUtc(dllPath).AddSeconds(3.0))

        // Intentionally skip recompilation so the output assembly stays stale.
        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error (FSharpHotReloadError.DeltaEmissionFailed message) ->
            Assert.Contains("stale build output", message, StringComparison.OrdinalIgnoreCase)
        | Error other -> failwithf "Expected DeltaEmissionFailed for stale output, got %A" other
        | Ok _ -> failwith "Expected stale output detection to reject delta emission."

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``EmitDelta rejects stale output assembly after a rebuild without semantic changes`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-stale-after-no-changes", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")
        let resourcePath = Path.Combine(projectDir, "payload.xaml")

        File.WriteAllText(fsPath, baselineSource)
        File.WriteAllText(resourcePath, "<Page><TextBlock Text=\"v1\" /></Page>")

        try
            let checker = createChecker ()

            let projectOptions =
                prepareProjectOptions checker fsPath dllPath baselineSource |> withTrackedResourceInput <| resourcePath

            checker.InvalidateAll()
            compileProject checker projectOptions

            use session = checker.CreateHotReloadSession()

            match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "Failed to start session: %A" error
            | Ok () -> ()

            let emit () =
                session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate

            // The rebuilt output embeds the new resource, so its bytes change with nothing to apply.
            File.WriteAllText(resourcePath, "<Page><TextBlock Text=\"v2\" /></Page>")
            checker.InvalidateConfiguration(projectOptions)
            compileProject checker projectOptions

            for _ in 1..2 do
                match emit () with
                | Error FSharpHotReloadError.NoChanges -> ()
                | other -> failwithf "Expected NoChanges for a rebuild without semantic changes, got %A" other

            File.WriteAllText(fsPath, updatedSource)
            checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate

            match emit () with
            | Error(FSharpHotReloadError.DeltaEmissionFailed message) ->
                Assert.Contains("stale build output", message, StringComparison.OrdinalIgnoreCase)
            | other -> failwithf "Expected the source edit without a rebuild to be rejected as stale, got %A" other

            let getValueToken = getMethodToken dllPath "Type" "GetValue"
            compileProject checker projectOptions

            match emit () with
            | Ok delta -> Assert.Contains(getValueToken, delta.UpdatedMethods)
            | Error error -> failwithf "EmitDelta failed after rebuild: %A" error
        finally
            try
                Directory.Delete(projectDir, true)
            with _ -> ()

    // Rude edits: the session refuses changes that a delta cannot express.

    let private signatureBaseline =
        """
namespace Sample

type Type =
    static member GetValue(x: int) = x + 1
"""

    let private signatureChanged =
        """
namespace Sample

type Type =
    static member GetValue(x: string) = x.Length
"""

    let private recordBaseline =
        """
namespace Sample

type Person = { Name: string }

module Helpers =
    let greet (p: Person) = $"Hello, {p.Name}"
"""

    let private recordWithNewField =
        """
namespace Sample

type Person = { Name: string; Age: int }

module Helpers =
    let greet (p: Person) = $"Hello, {p.Name}, age {p.Age}"
"""

    let private unionBaseline =
        """
namespace Sample

type Shape =
    | Circle of radius: float
    | Square of side: float

module Shapes =
    let area shape =
        match shape with
        | Circle r -> System.Math.PI * r * r
        | Square s -> s * s
"""

    let private unionWithNewCase =
        """
namespace Sample

type Shape =
    | Circle of radius: float
    | Square of side: float
    | Triangle of base': float * height: float

module Shapes =
    let area shape =
        match shape with
        | Circle r -> System.Math.PI * r * r
        | Square s -> s * s
        | Triangle (b, h) -> 0.5 * b * h
"""

    let private rudeEditCase (case: string) =
        match case with
        | "signature" -> signatureBaseline, signatureChanged
        | "record field" -> recordBaseline, recordWithNewField
        | "union case" -> unionBaseline, unionWithNewCase
        | _ -> failwith $"Unknown case '{case}'."

    [<Theory>]
    [<InlineData("signature", "FSHRDL001", "Library.Sample.GetValue")>]
    [<InlineData("record field", "FSHRDL003", "Library.Sample.Person")>]
    [<InlineData("union case", "FSHRDL003", "Library.Sample.Shape")>]
    let ``EmitDelta refuses a signature or type layout change`` (case: string, id: string, symbolName: string) =
        let baseline, updated = rudeEditCase case
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-rude-edit", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        try
            File.WriteAllText(fsPath, baseline)

            let checker = createChecker ()
            let projectOptions = prepareProjectOptions checker fsPath dllPath baseline

            checker.InvalidateAll()
            compileProject checker projectOptions

            use session = checker.CreateHotReloadSession()

            match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "Failed to start session: %A" error
            | Ok () -> ()

            File.WriteAllText(fsPath, updated)
            checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
            compileProject checker projectOptions

            match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error(FSharpHotReloadError.UnsupportedEdit edits) ->
                Assert.Contains((id, Some symbolName), edits |> List.map (fun edit -> edit.Id, edit.SymbolName))
            | Error other -> failwithf "Expected UnsupportedEdit, got: %A" other
            | Ok _ -> failwith "Expected the edit to be refused."
        finally
            try
                Directory.Delete(projectDir, true)
            with _ -> ()

    [<Fact>]
    let ``A body edit with an uncalled added function is refused whole and a retry without it applies`` () =
        // One edit changes an existing body and adds a function nothing calls. The session must
        // apply neither change: it refuses the whole edit and stages nothing.
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-mixed-edit", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        let baseline =
            """
module Sample.Library

let message () = "baseline"
"""

        let withAddition =
            """
module Sample.Library

let message () = "updated"

let added (x: int) = x + 1
"""

        let bodyOnly =
            """
module Sample.Library

let message () = "updated"
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath baseline

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession([ "Baseline"; "AddMethodToExistingType" ])

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let messageToken = getMethodToken dllPath "Library" "message"

        let edit (source: string) =
            File.WriteAllText(fsPath, source)
            checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
            compileProject checker projectOptions
            session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate

        let expectRefusal result =
            match result with
            | Ok _ -> failwith "Expected the edit with an added function to be refused"
            | Error (FSharpHotReloadError.UnsupportedEdit edits) ->
                let edit = Assert.Single(edits)
                Assert.Equal("FSHRDL004", edit.Id)
                Assert.Equal(Some "Sample.Library.added", edit.SymbolName)
            | Error other -> failwithf "Expected UnsupportedEdit, got: %A" other

        expectRefusal (edit withAddition)

        // Had the refused emit staged the body change, this commit would move the committed
        // state past it and the next emit would refuse no longer.
        session.Commit()
        expectRefusal (session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate)

        match edit bodyOnly with
        | Error error -> failwithf "Expected the body edit alone to emit, got: %A" error
        | Ok delta -> Assert.Equal<int list>([ messageToken ], delta.UpdatedMethods)

        try Directory.Delete(projectDir, true) with _ -> ()
