// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Hot reload sessions over ordinary builds. The runtime cases apply each update to a running
/// assembly through MetadataUpdater.
module HotReload.SessionRuntimeTests

open System
open System.IO
open System.Reflection
open Xunit

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.Text
open FSharp.Test
open FSharp.Test.Compiler

#nowarn "57" // FSharpHotReloadSession and FSharpProjectSnapshot are experimental

#if NETCOREAPP
open System.Reflection.Metadata
open System.Runtime.Loader

let private requireRuntimeUpdates () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")

let private apply (assembly: Assembly) (delta: FSharpHotReloadDelta) =
    MetadataUpdater.ApplyUpdate(assembly, ReadOnlySpan delta.Metadata, ReadOnlySpan delta.IL, ReadOnlySpan(Option.defaultValue [||] delta.Pdb))
#endif

/// A library project built by the command-line compiler, as an SDK build does it.
type private Project(checker: FSharpChecker, directory: string, name: string, source: string) =
    let sourcePath = Path.Combine(directory, $"{name}.fs")
    let outputPath = Path.Combine(directory, $"{name}.dll")

    do File.WriteAllText(sourcePath, source)

    let scriptOptions, _ =
        checker.GetProjectOptionsFromScript(
            sourcePath,
            SourceText.ofString source,
            assumeDotNetFramework = false,
            useSdkRefs = true,
            useFsiAuxLib = false
        )
        |> Async.RunSynchronously

    let mutable references: string list = []

    let options () =
        { scriptOptions with
            SourceFiles = [| sourcePath |]
            OtherOptions =
                [|
                    yield! [| "--target:library"; "--langversion:preview"; "--optimize-"; "--debug:portable"; "--deterministic"; $"--out:{outputPath}" |]
                    for reference in references do
                        yield $"-r:{reference}"
                    yield! scriptOptions.OtherOptions
                |]
        }

    /// The assemblies that the next build references besides the framework.
    member _.References
        with get () = references
        and set value = references <- value

    member _.Snapshot =
        FSharpProjectSnapshot.FromOptions(options (), DocumentSource.FileSystem)
        |> Async.RunSynchronously

    member _.Build() =
        let options = options ()

        let diagnostics, _ =
            checker.Compile(Array.concat [ [| "fsc.exe" |]; options.OtherOptions; options.SourceFiles ])
            |> Async.RunSynchronously

        match diagnostics |> Array.filter (fun d -> d.Severity = FSharpDiagnosticSeverity.Error) with
        | [||] -> ()
        | errors -> failwithf "Compilation failed: %A" (errors |> Array.map _.Message)

    /// Writes the source, builds it, and emits it as an update of the session.
    member this.Edit(session: FSharpHotReloadSession, source: string) =
        File.WriteAllText(sourcePath, source)
        checker.NotifyFileChanged(sourcePath, options ()) |> Async.RunSynchronously
        this.Build()
        session.EmitDelta(this.Snapshot) |> Async.RunSynchronously

#if NETCOREAPP
    /// Copies the build output to a path that later builds do not replace, and loads it in its own
    /// context, so builds of one assembly name can run side by side.
    member _.LoadRunningCopy() =
        let runningPath = Path.Combine(directory, "running", Path.GetFileName outputPath)
        Directory.CreateDirectory(Path.GetDirectoryName runningPath) |> ignore
        File.Copy(outputPath, runningPath, true)
        File.Copy(Path.ChangeExtension(outputPath, ".pdb"), Path.ChangeExtension(runningPath, ".pdb"), true)
        AssemblyLoadContext($"hot-reload-{Guid.NewGuid():N}").LoadFromAssemblyPath runningPath
#endif

let private createChecker () =
    FSharpChecker.Create(keepAssemblyContents = true)

let private startSession (checker: FSharpChecker) (project: Project) =
    let session = checker.CreateHotReloadSession()

    match session.AddProject(project.Snapshot) |> Async.RunSynchronously with
    | Ok() -> session
    | Result.Error error -> failwithf "AddProject failed: %A" error

let private expectDelta result =
    match result with
    | Ok(delta: FSharpHotReloadDelta) -> delta
    | Result.Error error -> failwithf "Expected a delta, got %A" error

let private expectRestart (result: Result<FSharpHotReloadDelta, FSharpHotReloadError>) =
    match result with
    | Result.Error(FSharpHotReloadError.UnsupportedEdit edits) -> edits |> List.map _.Message |> String.concat Environment.NewLine
    | other -> failwithf "Expected a restart, got %A" other

#if NETCOREAPP
let private messageSource (generation: int) =
    $"""
namespace Sample

type Type =
    static member GetMessage() = "Hello from generation {generation}"
"""

[<FactForNETCOREAPP>]
let ``Multi-generation user string literals resolve correctly`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "StringLiteralMultiGen", messageSource 0)
    project.Build()
    use session = startSession checker project

    let assembly = project.LoadRunningCopy()
    let getMessage () =
        assembly.GetType("Sample.Type").GetMethod("GetMessage").Invoke(null, [||]) :?> string

    Assert.Equal("Hello from generation 0", getMessage ())

    let first = project.Edit(session, messageSource 1) |> expectDelta
    apply assembly first
    session.Commit()
    Assert.Equal("Hello from generation 1", getMessage ())

    // The host does not apply this update. The retry must chain from the applied generation, or
    // its user strings would sit at heap offsets that the runtime does not have.
    let discarded = project.Edit(session, messageSource 2) |> expectDelta
    session.Discard()
    Assert.Equal(first.GenerationId, discarded.BaseGenerationId)
    Assert.Equal("Hello from generation 1", getMessage ())

    let retried = session.EmitDelta(project.Snapshot) |> Async.RunSynchronously |> expectDelta
    Assert.Equal(first.GenerationId, retried.BaseGenerationId)
    apply assembly retried
    session.Commit()
    Assert.Equal("Hello from generation 2", getMessage ())

    let third = project.Edit(session, messageSource 3) |> expectDelta
    Assert.Equal(retried.GenerationId, third.BaseGenerationId)
    apply assembly third
    session.Commit()
    Assert.Equal("Hello from generation 3", getMessage ())
#endif

[<Theory>]
[<InlineData("let helper (value: Shared.T) = 1\nlet getValue () = helper null + {0}")>]
[<InlineData("let mutable shared: Shared.T = null\nlet getValue () = if isNull shared then {0} else 2")>]
let ``An edit that uses a definition whose type moved to another assembly is refused and stages nothing`` (declarations: string) =
    let sharedAssembly name =
        let output =
            CSharp "namespace Shared { public class T { } }"
            |> withName name
            |> withOutputDirectory (Some(TestFramework.createTemporaryDirectory ()))
            |> compile
            |> shouldSucceed

        Option.get output.OutputPath

    let sharedA = sharedAssembly "SharedA"
    let sharedB = sharedAssembly "SharedB"
    let source (value: int) =
        "\nmodule Sample\n\n" + declarations.Replace("{0}", string value) + "\n"
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "MovedScope", source 1)
    project.References <- [ sharedA ]
    project.Build()
    use session = startSession checker project

    // Shared.T now comes from another assembly, so the running signature of a definition that
    // getValue uses no longer matches the build.
    project.References <- [ sharedB ]
    let message = project.Edit(session, source 2) |> expectRestart
    Assert.Contains("changed its signature", message)

    // Nothing was staged: the same edit against the original assembly applies.
    project.References <- [ sharedA ]
    let delta = project.Edit(session, source 2) |> expectDelta
    Assert.Equal(1, delta.UpdatedMethods.Length)
    session.Commit()
