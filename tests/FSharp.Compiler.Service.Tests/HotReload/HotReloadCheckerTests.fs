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
open FSharp.Compiler.HotReload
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


    let private withExecutableTarget (projectOptions: FSharpProjectOptions) =
        { projectOptions with
            OtherOptions =
                projectOptions.OtherOptions
                |> Array.map (fun opt ->
                    if String.Equals(opt, "--target:library", StringComparison.OrdinalIgnoreCase) then
                        "--target:exe"
                    else
                        opt) }

    let private withTrackedResourceInput (projectOptions: FSharpProjectOptions) (resourcePath: string) =
        { projectOptions with
            OtherOptions =
                projectOptions.OtherOptions
                |> Array.append [| $"--resource:{resourcePath},HotReloadPayload" |] }

    let private withReferences (referencePaths: string list) (projectOptions: FSharpProjectOptions) =
        let referenceArgs =
            referencePaths
            |> List.map (fun path -> "-r:" + path)
            |> List.toArray

        { projectOptions with
            OtherOptions =
                projectOptions.OtherOptions
                |> Array.append referenceArgs }

    let private getTypeProviderReferencePaths () =
#if DEBUG
        let csharpAnalysisPath =
            Path.Combine(__SOURCE_DIRECTORY__, "../../../artifacts/bin/TestTP/Debug/netstandard2.0/CSharp_Analysis.dll")
            |> Path.GetFullPath

        let testTypeProviderPath =
            Path.Combine(__SOURCE_DIRECTORY__, "../../../artifacts/bin/TestTP/Debug/netstandard2.0/TestTP.dll")
            |> Path.GetFullPath
#else
        let csharpAnalysisPath =
            Path.Combine(__SOURCE_DIRECTORY__, "../../../artifacts/bin/TestTP/Release/netstandard2.0/CSharp_Analysis.dll")
            |> Path.GetFullPath

        let testTypeProviderPath =
            Path.Combine(__SOURCE_DIRECTORY__, "../../../artifacts/bin/TestTP/Release/netstandard2.0/TestTP.dll")
            |> Path.GetFullPath
#endif

        if not (File.Exists(csharpAnalysisPath)) then
            failwithf "Expected type-provider dependency assembly to exist at '%s'." csharpAnalysisPath

        if not (File.Exists(testTypeProviderPath)) then
            failwithf "Expected type-provider assembly to exist at '%s'." testTypeProviderPath

        csharpAnalysisPath, testTypeProviderPath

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


    /// The type names of a method signature, so that overloads have distinct names.
    type private SignatureNames(reader: MetadataReader) =
        interface ISignatureTypeProvider<string, obj> with
            member _.GetPrimitiveType code = string code
            member _.GetTypeFromDefinition(_, handle, _) = reader.GetString(reader.GetTypeDefinition(handle).Name)
            member _.GetTypeFromReference(_, handle, _) = reader.GetString(reader.GetTypeReference(handle).Name)
            member _.GetTypeFromSpecification(_, _, _, _) = "<spec>"
            member _.GetSZArrayType element = element + "[]"
            member _.GetArrayType(element, _) = element + "[,]"
            member _.GetByReferenceType element = element + "&"
            member _.GetPointerType element = element + "*"
            member _.GetGenericInstantiation(generic, arguments) = $"""{generic}<{String.Join(", ", arguments)}>"""
            member _.GetGenericTypeParameter(_, index) = $"!{index}"
            member _.GetGenericMethodParameter(_, index) = $"!!{index}"
            member _.GetFunctionPointerType _ = "<fnptr>"
            member _.GetModifiedType(_, unmodified, _) = unmodified
            member _.GetPinnedType element = element

    /// Names the methods of the image at dllPath as Type::Name`arity(parameter types). Delta tokens
    /// use the baseline numbering, so read it before the edit.
    let private methodDisplays (dllPath: string) =
        use peReader = new PEReader(File.OpenRead dllPath)
        let reader = peReader.GetMetadataReader()
        let names = SignatureNames(reader)

        let displays =
            reader.MethodDefinitions
            |> Seq.map (fun handle ->
                let methodDef = reader.GetMethodDefinition handle
                let typeName = reader.GetString(reader.GetTypeDefinition(methodDef.GetDeclaringType()).Name)
                let signature = methodDef.DecodeSignature(names, null)

                MetadataTokens.GetToken(EntityHandle.op_Implicit handle),
                $"""{typeName}::{reader.GetString methodDef.Name}`{signature.GenericParameterCount}({String.Join(", ", signature.ParameterTypes)})""")
            |> Map.ofSeq

        fun (token: int) ->
            displays
            |> Map.tryFind token
            |> Option.defaultWith (fun () -> $"<unknown:0x{token:X8}>")

    [<Fact>]
    let ``HotReloadCapabilities expose supported flags`` () =
        let checker = createChecker ()
        let capabilities = checker.HotReloadCapabilities

        Assert.True(capabilities.SupportsIl, "Expected IL support flag to be set")
        Assert.True(capabilities.SupportsMetadata, "Expected metadata support flag to be set")
        Assert.True(capabilities.SupportsPortablePdb, "Expected portable PDB support flag to be set")
        Assert.True(capabilities.SupportsMultipleGenerations, "Expected multi-generation flag to be set")
        Assert.False(capabilities.SupportsRuntimeApply, "Runtime apply capability should require explicit opt-in")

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
    let ``Session refuses delta when tracked dependency input changes without rebuild`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-tracked-input-stale", Guid.NewGuid().ToString("N"))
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

            // Edit the tracked resource WITHOUT rebuilding: the session must detect that the
            // output assembly is stale relative to the tracked input instead of silently
            // emitting a delta that misses the change.
            File.WriteAllText(resourcePath, "<Page><TextBlock Text=\"v2\" /></Page>")
            File.SetLastWriteTimeUtc(resourcePath, DateTime.UtcNow.AddSeconds(3.0))

            match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error(FSharpHotReloadError.DeltaEmissionFailed message) ->
                Assert.Contains("stale build output", message, StringComparison.OrdinalIgnoreCase)
            | Error other -> failwithf "Expected DeltaEmissionFailed for changed tracked input, got %A" other
            | Ok _ -> failwith "Expected tracked input change without rebuild to reject delta emission."

            // Once the project is rebuilt (here together with a source edit), emission succeeds.
            File.WriteAllText(fsPath, updatedSource)
            checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
            compileProject checker projectOptions

            match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "EmitDelta failed after rebuild: %A" error
            | Ok delta ->
                Assert.NotEmpty(delta.Metadata)
                Assert.NotEmpty(delta.IL)
        finally
            try
                Directory.Delete(projectDir, true)
            with _ -> ()

    [<Theory>]
    [<InlineData("-o")>]
    [<InlineData("--out")>]
    let ``Session tracked inputs ignore split output option paths`` (outputSwitch: string) =
        let projectDir =
            Path.Combine(Path.GetTempPath(), "fcs-hotreload-split-output-tracking", Guid.NewGuid().ToString("N"))

        Directory.CreateDirectory(projectDir) |> ignore

        let dllPath = Path.Combine(projectDir, "Library.dll")
        let projectPath = Path.Combine(projectDir, "Library.fsproj")
        let resourcePath = Path.Combine(projectDir, "payload.xaml")
        let secondResourcePath = Path.Combine(projectDir, "second.xaml")

        File.WriteAllText(resourcePath, "<Page><TextBlock Text=\"v1\" /></Page>")
        File.WriteAllBytes(dllPath, [| 0uy |])
        File.WriteAllText(secondResourcePath, "second")

        try
            let options =
                [|
                    "--target:library"
                    outputSwitch
                    dllPath
                    $"--resource:{resourcePath},HotReloadPayload"
                    $"--resource:{secondResourcePath},SecondPayload"
                    $"--resource:{resourcePath},DuplicatePayload"
                    "--out"
                |]

            let pathEquals left right =
                String.Equals(Path.GetFullPath(left), Path.GetFullPath(right), StringComparison.Ordinal)

            let baselineTrackedInputs = TrackedInputs.compute projectPath options

            Assert.Equal<string list>(
                [ resourcePath; secondResourcePath ],
                baselineTrackedInputs |> List.map _.Path)

            let trackedResource =
                baselineTrackedInputs
                |> List.tryFind (fun input -> pathEquals input.Path resourcePath)
                |> Option.defaultWith (fun () -> failwith "Expected tracked resource input to be present.")

            Assert.True(
                baselineTrackedInputs
                |> List.forall (fun input -> not (pathEquals input.Path dllPath)),
                $"Output path '{dllPath}' should not be tracked for split option '{outputSwitch}'.")

            // Touching the output assembly must not change the tracked-input state...
            File.SetLastWriteTime(dllPath, trackedResource.LastModified.AddSeconds(1.0))
            Assert.Equal<TrackedInputs.TrackedInput list>(baselineTrackedInputs, TrackedInputs.compute projectPath options)

            // ...while touching the tracked resource must.
            File.WriteAllText(resourcePath, "<Page><TextBlock Text=\"v2\" /></Page>")
            File.SetLastWriteTime(resourcePath, trackedResource.LastModified.AddSeconds(2.0))

            Assert.True(
                TrackedInputs.compute projectPath options <> baselineTrackedInputs,
                "Expected tracked resource changes to update the tracked-input state."
            )
        finally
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

    let private moduleFunctionSource (generation: int) =
        $"""
module LoopDemo

let message () = "generation {generation}"

[<EntryPoint>]
let main _ =
    while true do
        printfn "%%s" (message ())
        System.Threading.Thread.Sleep(2000)

    0
"""

    let private propertyGetterSource (generation: int) =
        $"""
module LoopProperties

type Greeter() =
    member _.Message = "generation {generation}"

let greeter = Greeter()

[<EntryPoint>]
let main _ =
    while true do
        printfn "%%s" greeter.Message
        System.Threading.Thread.Sleep(2000)

    0
"""

    let private overloadByAritySource (generation: int) =
        $"""
module OverloadDemo

type Calculator() =
    member _.Compute(value: int) = value + 1
    member _.Compute(value: int, extra: int) = value + extra + {generation}
"""

    let private overloadByParameterTypeSource (generation: int) =
        $"""
module OverloadTypeDemo

type Calculator() =
    member _.Compute(value: int) = value + 1
    member _.Compute(value: string) = value.Length + {generation}
"""

    let private overloadByTypeParameterSource (generation: int) =
        $"""
module GenericOverloadDemo

type Calculator<'T>() =
    member _.Compute(value: 'T) = sprintf "generation {generation}:%%A" value
    member _.Compute(value: string) = "string:" + value
"""

    let private overloadByGenericAritySource (generation: int) =
        $"""
module GenericArityOverloadDemo

type Calculator() =
    member _.Compute(value: int) = value + 1
    member _.Compute<'T>(value: int) = value + typeof<'T>.Name.Length + {generation}
"""

    /// The source of a project at a generation, whether it builds an executable, the runtime
    /// capabilities the edit needs, and the methods that the edit to the next generation updates.
    type private BodyEditCase =
        {
            Source: int -> string
            IsExecutable: bool
            Capabilities: string list
            Updated: string list
        }

    let private bodyEditCase (case: string) =
        match case with
        | "module function" ->
            {
                Source = moduleFunctionSource
                IsExecutable = true
                Capabilities = []
                Updated = [ "LoopDemo::message`0()" ]
            }
        | "property getter" ->
            {
                Source = propertyGetterSource
                IsExecutable = true
                Capabilities = []
                Updated = [ "Greeter::get_Message`0()" ]
            }
        | "overload by arity" ->
            {
                Source = overloadByAritySource
                IsExecutable = false
                Capabilities = []
                Updated = [ "Calculator::Compute`0(Int32, Int32)" ]
            }
        | "overload by parameter type" ->
            {
                Source = overloadByParameterTypeSource
                IsExecutable = false
                Capabilities = []
                Updated = [ "Calculator::Compute`0(String)" ]
            }
        // Body-editing a member of a generic type or a generic method requires GenericUpdateMethod (Roslyn parity).
        | "overload by type parameter" ->
            {
                Source = overloadByTypeParameterSource
                IsExecutable = false
                Capabilities = [ "GenericUpdateMethod" ]
                Updated = [ "Calculator`1::Compute`0(!0)" ]
            }
        | "overload by generic arity" ->
            {
                Source = overloadByGenericAritySource
                IsExecutable = false
                Capabilities = [ "GenericUpdateMethod" ]
                Updated = [ "Calculator::Compute`1(Int32)" ]
            }
        | _ -> failwith $"Unknown case '{case}'."

    [<Theory>]
    [<InlineData("module function")>]
    [<InlineData("property getter")>]
    [<InlineData("overload by arity")>]
    [<InlineData("overload by parameter type")>]
    [<InlineData("overload by type parameter")>]
    [<InlineData("overload by generic arity")>]
    let ``A body edit updates only the method it changes`` (case: string) =
        let case = bodyEditCase case
        let source = case.Source
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-body-edit", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        try
            File.WriteAllText(fsPath, source 1)

            let checker = createChecker ()
            let libraryOptions = prepareProjectOptions checker fsPath dllPath (source 1)

            let projectOptions =
                if case.IsExecutable then
                    withExecutableTarget libraryOptions
                else
                    libraryOptions

            checker.InvalidateAll()
            compileProject checker projectOptions

            use session = checker.CreateHotReloadSession([ yield "Baseline"; yield! case.Capabilities ])

            match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "Failed to start session: %A" error
            | Ok () -> ()

            let displayOf = methodDisplays dllPath
            File.WriteAllText(fsPath, source 2)
            checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
            compileProject checker projectOptions

            match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
            | Error error -> failwithf "EmitDelta failed: %A" error
            | Ok delta -> Assert.Equal<string list>(case.Updated, delta.UpdatedMethods |> List.map displayOf)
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
    let ``An added indexer overload and an added read-write property declare each of their accessors`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-added-accessors", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        let source (additions: string) =
            $"""
namespace Sample

type Store() =
    let mutable value = 0
    member _.Item with get (index: int) = index + value
    member _.Read() = value
{additions}"""

        let added =
            """    member _.Item with get (key: string) = key.Length + value
    member _.Value with get () = value and set (next: int) = value <- next
"""

        File.WriteAllText(fsPath, source "")

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath (source "")

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession([ "Baseline"; "AddMethodToExistingType" ])

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let methodCount = (getMethodTokenInfos dllPath).Length
        let storeType =
            use peReader = new PEReader(File.OpenRead dllPath)
            let reader = peReader.GetMetadataReader()

            let handle =
                reader.TypeDefinitions
                |> Seq.find (fun handle -> reader.GetString(reader.GetTypeDefinition(handle).Name) = "Store")

            MetadataTokens.GetToken(TypeDefinitionHandle.op_Implicit handle: EntityHandle)

        File.WriteAllText(fsPath, source added)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Ok delta ->
            // get_Item(string), get_Value and set_Value, each as a new row.
            Assert.Equal<int list>([ for row in methodCount + 1 .. methodCount + 3 -> 0x06000000 + row ], List.sort delta.UpdatedMethods)
            Assert.Equal<int list>([ storeType ], delta.UpdatedTypes)
        | Error error -> failwithf "Expected the accessors to be added, got: %A" error

        try Directory.Delete(projectDir, true) with _ -> ()

    [<Fact>]
    let ``A body edit with an uncalled added function waits for the runtime capability and then applies both`` () =
        // One edit changes an existing body and adds a function nothing calls. Without the
        // capability the session refuses the whole edit and stages nothing.
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-mixed-edit", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        let source (message: string) (addedBody: string option) =
            let added =
                addedBody
                |> Option.map (fun body -> $"\nlet added (x: int) = {body}\n")
                |> Option.defaultValue ""

            $"\nmodule Sample.Library\n\nlet message () = \"{message}\"\n{added}"

        File.WriteAllText(fsPath, source "baseline" None)

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath (source "baseline" None)

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession([ "Baseline" ])

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let messageToken = getMethodToken dllPath "Library" "message"

        // A delta appends the added method after the last MethodDef row of the running module.
        let addedToken = 0x06000001 + (getMethodTokenInfos dllPath).Length

        let emit () =
            session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate

        let edit (text: string) =
            File.WriteAllText(fsPath, text)
            checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
            compileProject checker projectOptions
            emit ()

        let expectCapabilityRefusal result =
            match result with
            | Error (FSharpHotReloadError.UnsupportedEdit edits) ->
                let edit = Assert.Single(edits)
                Assert.Equal("FSHRDL016", edit.Id)
                Assert.Contains("AddMethodToExistingType", edit.Message)
            | other -> failwithf "Expected a capability refusal, got: %A" other

        let expectBoth result =
            match result with
            | Ok (delta: FSharpHotReloadDelta) -> Assert.Equal<int list>([ messageToken; addedToken ], List.sort delta.UpdatedMethods)
            | Error error -> failwithf "Expected the body edit and the addition to emit, got: %A" error

        expectCapabilityRefusal (edit (source "updated" (Some "x + 1")))

        // Had the refused emit staged the body change, this commit would move the committed
        // state past it and the next emit would refuse no longer.
        session.Commit()
        expectCapabilityRefusal (emit ())

        session.UpdateCapabilities([ "Baseline"; "AddMethodToExistingType" ])
        expectBoth (emit ())

        // A discarded addition is offered again in full.
        session.Discard()
        expectBoth (emit ())
        session.Commit()

        // The next generation updates the added method by the row the last delta gave it.
        match edit (source "updated" (Some "x + 2")) with
        | Ok delta -> Assert.Equal<int list>([ addedToken ], delta.UpdatedMethods)
        | Error error -> failwithf "Expected the added method to update, got: %A" error

        try Directory.Delete(projectDir, true) with _ -> ()

    // Compiler features that generate code around the edited method.

    [<Fact>]
    let ``Async method-body edit keeps updated methods user-authored`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-async-methods", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        let baseline =
            """
namespace AsyncMethods

module Demo =
    let GetMessage () =
        async {
            do! Async.Sleep 1
            return "generation 0"
        }
"""

        // The literal lives in a closure of the async builder, so the closure class is re-emitted.
        let updated =
            """
namespace AsyncMethods

module Demo =
    let GetMessage () =
        async {
            do! Async.Sleep 1
            return "generation 1"
        }
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath baseline

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let getMessageToken = getMethodToken dllPath "Demo" "GetMessage"
        let displayOf = methodDisplays dllPath
        File.WriteAllText(fsPath, updated)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "EmitDelta failed for async method edit: %A" error
        | Ok delta ->
            Assert.Contains(getMessageToken, delta.UpdatedMethods)

            let updatedMethodDisplays = delta.UpdatedMethods |> List.map displayOf
            let updatedMethodDisplayText = String.concat ", " updatedMethodDisplays

            Assert.True(
                updatedMethodDisplays |> List.forall (fun display -> not (display.StartsWith("<unknown", StringComparison.Ordinal))),
                $"Expected every updated method in the running module. Updated methods: {updatedMethodDisplayText}")

            Assert.True(
                updatedMethodDisplays |> List.exists (fun display -> display.StartsWith("GetMessage@", StringComparison.Ordinal)),
                $"Expected the async closure update. Updated methods: {updatedMethodDisplayText}")

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``Computation-expression usage edit updates user-authored view method token`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-ce-usage", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        let baseline =
            """
module UiDslDemo

type HtmlBuilder() =
    member _.Yield(text: string) = text
    member _.Combine(a: string, b: string) = a + b
    member _.Delay(f: unit -> string) = f()
    member _.Zero() = ""

let html = HtmlBuilder()

let view name =
    html {
        "Hello, "
        name
    }
"""

        let updated =
            """
module UiDslDemo

type HtmlBuilder() =
    member _.Yield(text: string) = text
    member _.Combine(a: string, b: string) = a + b
    member _.Delay(f: unit -> string) = f()
    member _.Zero() = ""

let html = HtmlBuilder()

let view name =
    html {
        "Welcome, "
        name
    }
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath baseline

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let viewToken = getMethodToken dllPath "UiDslDemo" "view"
        File.WriteAllText(fsPath, updated)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "EmitDelta failed for computation-expression usage edit: %A" error
        | Ok delta -> Assert.Contains(viewToken, delta.UpdatedMethods)

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``Computation-expression usage edit with local lambda still targets user-authored method token`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-ce-transformed-helpers", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")

        let baseline =
            """
module UiDslDemo

type HtmlBuilder() =
    member _.Yield(text: string) = text
    member _.Combine(a: string, b: string) = a + b
    member _.Delay(f: unit -> string) = f()
    member _.Zero() = ""

let html = HtmlBuilder()

let view name =
    let prefixFactory = fun () -> "Hello, "
    html {
        prefixFactory ()
        name
    }
"""

        let updated =
            """
module UiDslDemo

type HtmlBuilder() =
    member _.Yield(text: string) = text
    member _.Combine(a: string, b: string) = a + b
    member _.Delay(f: unit -> string) = f()
    member _.Zero() = ""

let html = HtmlBuilder()

let view name =
    let prefixFactory = fun () -> "Welcome, "
    html {
        prefixFactory ()
        name
    }
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()
        let projectOptions = prepareProjectOptions checker fsPath dllPath baseline

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let viewToken = getMethodToken dllPath "UiDslDemo" "view"
        let displayOf = methodDisplays dllPath
        File.WriteAllText(fsPath, updated)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error ->
            failwithf
                "EmitDelta failed for computation-expression transformed-helper edit: %A"
                error
        | Ok delta ->
            Assert.Contains(viewToken, delta.UpdatedMethods)

            let updatedMethodDisplays = delta.UpdatedMethods |> List.map displayOf
            let updatedMethodDisplayText = String.concat ", " updatedMethodDisplays

            // The edited literal is in the body of the local lambda.
            Assert.True(
                updatedMethodDisplays
                |> List.exists (fun display ->
                    display.StartsWith("prefixFactory@", StringComparison.Ordinal)
                    && display.IndexOf("::Invoke`", StringComparison.Ordinal) >= 0),
                $"Expected the local lambda update. Updated methods: {updatedMethodDisplayText}")

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``Type-provider erased usage edit updates user-authored method token`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-typeprovider-erased", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")
        let csharpAnalysisPath, testTypeProviderPath = getTypeProviderReferencePaths ()

        let baseline =
            """
namespace ProviderHotReload

type Provided = ErasedWithConstructor.Provided.MyType

module Demo =
    let render () =
        let provided = Provided()
        provided.DoNothing()
        "generation 0"
"""

        let updated =
            """
namespace ProviderHotReload

type Provided = ErasedWithConstructor.Provided.MyType

module Demo =
    let render () =
        let provided = Provided()
        provided.DoNothingOneArg()
        "generation 1"
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()

        let projectOptions =
            prepareProjectOptions checker fsPath dllPath baseline
            |> withReferences [ csharpAnalysisPath; testTypeProviderPath ]

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let renderToken = getMethodToken dllPath "Demo" "render"
        File.WriteAllText(fsPath, updated)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "EmitDelta failed for type-provider erased usage edit: %A" error
        | Ok delta -> Assert.Contains(renderToken, delta.UpdatedMethods)

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``Type-provider generative static-argument change updates only the consuming method`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-typeprovider-generative", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")
        let csharpAnalysisPath, testTypeProviderPath = getTypeProviderReferencePaths ()

        let baseline =
            """
namespace ProviderHotReload

type Generated = GeneratedWithConstructor.Provided.GenerativeProvider<3>

module Demo =
    let create () =
        let value = Generated()
        value.ToString()
"""

        let updated =
            """
namespace ProviderHotReload

type Generated = GeneratedWithConstructor.Provided.GenerativeProvider<4>

module Demo =
    let create () =
        let value = Generated()
        value.ToString()
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()

        let projectOptions =
            prepareProjectOptions checker fsPath dllPath baseline
            |> withReferences [ csharpAnalysisPath; testTypeProviderPath ]

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let createToken = getMethodToken dllPath "Demo" "create"
        File.WriteAllText(fsPath, updated)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        // The provider adds a member to the generated type, which no code calls. The session
        // updates the method that names the generated type and nothing else.
        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Ok delta -> Assert.Equal<int list>([ createToken ], delta.UpdatedMethods)
        | Error error -> failwithf "Expected the generative static-argument change to update its consumer, got: %A" error

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``Type-provider generative usage edit updates user-authored method token`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-typeprovider-generative-usage", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")
        let csharpAnalysisPath, testTypeProviderPath = getTypeProviderReferencePaths ()

        let baseline =
            """
namespace ProviderHotReload

type Generated = GeneratedWithConstructor.Provided.GenerativeProvider<3>

module Demo =
    let create () =
        let value = Generated()
        value.ToString()
"""

        let updated =
            """
namespace ProviderHotReload

type Generated = GeneratedWithConstructor.Provided.GenerativeProvider<3>

module Demo =
    let create () =
        let value = Generated()
        value.ToString() + "!"
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()

        let projectOptions =
            prepareProjectOptions checker fsPath dllPath baseline
            |> withReferences [ csharpAnalysisPath; testTypeProviderPath ]

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let createToken = getMethodToken dllPath "Demo" "create"
        File.WriteAllText(fsPath, updated)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "EmitDelta failed for type-provider generative usage edit: %A" error
        | Ok delta -> Assert.Contains(createToken, delta.UpdatedMethods)

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    [<Fact>]
    let ``Type-provider dependency timestamp invalidation keeps subsequent source edit hot-reloadable`` () =
        let projectDir = Path.Combine(Path.GetTempPath(), "fcs-hotreload-typeprovider-dependency", Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory(projectDir) |> ignore

        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")
        let csharpAnalysisSourcePath, testTypeProviderSourcePath = getTypeProviderReferencePaths ()

        let tpDir = Path.Combine(projectDir, "tp")
        Directory.CreateDirectory(tpDir) |> ignore

        let csharpAnalysisPath = Path.Combine(tpDir, "CSharp_Analysis.dll")
        let testTypeProviderPath = Path.Combine(tpDir, "TestTP.dll")

        File.Copy(csharpAnalysisSourcePath, csharpAnalysisPath, overwrite = true)
        File.Copy(testTypeProviderSourcePath, testTypeProviderPath, overwrite = true)

        let baseline =
            """
namespace ProviderHotReload

type Provided = ErasedWithConstructor.Provided.MyType

module Demo =
    let render () =
        let provided = Provided()
        provided.DoNothing()
        "generation 0"
"""

        let updated =
            """
namespace ProviderHotReload

type Provided = ErasedWithConstructor.Provided.MyType

module Demo =
    let render () =
        let provided = Provided()
        provided.DoNothingOneArg()
        "generation 1"
"""

        File.WriteAllText(fsPath, baseline)

        let checker = createChecker ()

        let projectOptions =
            prepareProjectOptions checker fsPath dllPath baseline
            |> withReferences [ csharpAnalysisPath; testTypeProviderPath ]

        checker.InvalidateAll()
        compileProject checker projectOptions

        use session = checker.CreateHotReloadSession()

        match session.AddProject(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error -> failwithf "Failed to start session: %A" error
        | Ok () -> ()

        let renderToken = getMethodToken dllPath "Demo" "render"

        // Simulate provider dependency refresh and force configuration invalidation before the source edit.
        let dependencyTimestamp = File.GetLastWriteTime(csharpAnalysisPath).AddSeconds(2.0)
        File.SetLastWriteTime(csharpAnalysisPath, dependencyTimestamp)
        checker.InvalidateConfiguration(projectOptions)
        compileProject checker projectOptions

        File.WriteAllText(fsPath, updated)
        checker.NotifyFileChanged(fsPath, projectOptions) |> Async.RunSynchronouslyImmediate
        compileProject checker projectOptions

        match session.EmitDelta(createProjectSnapshot projectOptions) |> Async.RunSynchronouslyImmediate with
        | Error error ->
            failwithf
                "EmitDelta failed after type-provider dependency invalidation: %A"
                error
        | Ok delta -> Assert.Contains(renderToken, delta.UpdatedMethods)

        try
            Directory.Delete(projectDir, true)
        with _ -> ()

    // -------------------------------------------------------------------------
    // Rude Edit Rejection Tests
    // -------------------------------------------------------------------------
    // These tests verify that disallowed edits are properly rejected at the
    // FSharpChecker API level, returning UnsupportedEdit errors.

    let private signatureChangeBaseline =
        """
namespace Sample

type Type =
    static member GetValue(x: int) = x + 1
"""

    let private signatureChangeUpdated =
        """
namespace Sample

type Type =
    static member GetValue(x: string) = x.Length
"""
