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

[<Fact>]
let ``Disk-started flag-off session rejects pipeline stage added before existing closures`` () =
    // A plain build names closures by line and by their order in the file. A stage inserted before
    // the others renames every later closure, so the running image cannot identify them.
    let source (firstStage: string) (extraStage: string) =
        $"""
module Sample.PipeChain

let transform (input: int list) =
    input{extraStage}
    |> List.map (fun r -> {firstStage})
    |> List.filter (fun r -> r > 0)
    |> List.map (fun r -> r * 2)

let probe () = List.sum (transform [ 1; 2; 3 ])
"""

    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "PipeReject", source "r + 1" "")
    project.Build()
    use session = startSession checker project

    let message =
        project.Edit(session, source "r + 1" "\n    |> List.map (fun r -> r - 1)")
        |> expectRestart

    Assert.Contains("compiled without hot reload names", message)
    Assert.Contains("'transform' in 'Sample.PipeChain'", message)

    // The refusal staged nothing: an edit inside an existing stage applies.
    let delta = project.Edit(session, source "r + 3" "") |> expectDelta
    Assert.NotEmpty(delta.UpdatedMethods)

#if NETCOREAPP
/// Handlers whose results show which closure body runs. A `handler2Body` with a new line moves
/// the closures below it. `probeBody` is the body of the closure in `probe`.
let private orderedHandlersSource (handler2Body: string) (probeBody: string) =
    $"""module Sample.Probe

type Handler = int -> string

let handler2 value =
    {handler2Body}

let endpoints : Handler list =
    let local prefix value =
        prefix + string value

    [
        fun value -> string value
        local "foo="
        fun value -> string (value + 1)
        local "bar="
    ]

let probe input =
    endpoints |> List.sumBy (fun endpoint -> {probeBody})

let run () =
    let e = endpoints
    String.concat "," [ e.[0] 5; e.[1] 5; e.[2] 5; e.[3] 5 ] + "|" + handler2 1 + "|" + string (probe 7)
"""

[<FactForNETCOREAPP>]
let ``A baseline without hot reload names requires a restart when closures move and then applies body edits`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let probeBody = "endpoint input |> String.length"
    let baselineSource = orderedHandlersSource "string (value + 1)" probeBody
    let movedSource = orderedHandlersSource "// this line moves the closures below\n    string (value + 2)" probeBody
    let handlerEditSource = orderedHandlersSource "string (value + 2)" probeBody
    let closureEditSource = orderedHandlersSource "string (value + 2)" "String.length (endpoint input) + 1"

    let run (assembly: Assembly) =
        assembly.GetType("Sample.Probe").GetMethod("run").Invoke(null, [||]) :?> string

    // A full build of each source gives the expected result of `run`.
    let fullBuild (source: string) =
        let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "NoFlagClosureOrder", source)
        project.Build()
        run (project.LoadRunningCopy())

    let expectedBaseline = fullBuild baselineSource
    let expectedHandlerEdit = fullBuild handlerEditSource
    let expectedClosureEdit = fullBuild closureEditSource
    Assert.Equal("5,foo=5,6,bar=5|2|12", expectedBaseline)
    Assert.Equal("5,foo=5,6,bar=5|3|12", expectedHandlerEdit)
    Assert.Equal("5,foo=5,6,bar=5|3|16", expectedClosureEdit)

    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "NoFlagClosureOrder", baselineSource)
    project.Build()
    use session = startSession checker project
    let assembly = project.LoadRunningCopy()
    Assert.Equal(expectedBaseline, run assembly)

    let applyAndRun (source: string) =
        let delta = project.Edit(session, source) |> expectDelta
        apply assembly delta
        session.Commit()
        run assembly

    // The new line moves the closures. Their names come from source lines, so the running image
    // cannot show which closure is which, and the debugger cannot get their new lines: the session
    // requires a restart.
    let message = project.Edit(session, movedSource) |> expectRestart
    Assert.Contains("compiled without hot reload names", message)
    Assert.Equal(expectedBaseline, run assembly)

    // The session stays usable: an edit that keeps the closure lines applies.
    Assert.Equal(expectedHandlerEdit, applyAndRun handlerEditSource)

    // An edit inside the closure of `probe` keeps the closure names, so its body updates.
    Assert.Equal(expectedClosureEdit, applyAndRun closureEditSource)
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

#if NETCOREAPP
let private greetingSource (added: string option) =
    match added with
    | None -> "\nmodule Sample.Greeting\n\nlet greet () = \"plain\"\n"
    | Some body -> $"\nmodule Sample.Greeting\n\nlet added (name: string) = {body}\n\nlet greet () = added \"F#\"\n"

[<FactForNETCOREAPP>]
let ``An added function applies through the runtime and its body updates in the next generation`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedFunction", greetingSource None)
    project.Build()
    use session = checker.CreateHotReloadSession([ "Baseline"; "AddMethodToExistingType" ])

    match session.AddProject(project.Snapshot) |> Async.RunSynchronously with
    | Ok() -> ()
    | Result.Error error -> failwithf "AddProject failed: %A" error

    let assembly = project.LoadRunningCopy()

    let greet () =
        assembly.GetType("Sample.Greeting").GetMethod("greet").Invoke(null, [||]) :?> string

    Assert.Equal("plain", greet ())

    for body, expected in [ "\"hello \" + name", "hello F#"; "\"hi \" + name", "hi F#" ] do
        let delta = project.Edit(session, greetingSource (Some body)) |> expectDelta
        apply assembly delta
        session.Commit()
        Assert.Equal(expected, greet ())

let private tallySource (step: string option) =
    match step with
    | None -> "\nmodule Sample.Counter\n\nlet count () = 1\n"
    | Some step ->
        $"\nmodule Sample.Counter\n\ntype Tally(start: int) =\n    member _.Next(by: int) = start + {step}\n\nlet count () = Tally(40).Next 2\n"

[<FactForNETCOREAPP>]
let ``An added class applies through the runtime with its members and its method updates in the next generation`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedClass", tallySource None)
    project.Build()
    use session = checker.CreateHotReloadSession([ "Baseline"; "NewTypeDefinition" ])

    match session.AddProject(project.Snapshot) |> Async.RunSynchronously with
    | Ok() -> ()
    | Result.Error error -> failwithf "AddProject failed: %A" error

    let assembly = project.LoadRunningCopy()

    let count () =
        assembly.GetType("Sample.Counter").GetMethod("count").Invoke(null, [||]) :?> int

    Assert.Equal(1, count ())

    // The class comes with its constructor and its method: the edit declares the class alone.
    let added = project.Edit(session, tallySource (Some "by")) |> expectDelta
    Assert.Contains("NewTypeDefinition", added.RequiredCapabilities)
    apply assembly added
    session.Commit()
    Assert.Equal(42, count ())

    let updated = project.Edit(session, tallySource (Some "by * 2")) |> expectDelta
    apply assembly updated
    session.Commit()
    Assert.Equal(44, count ())
#endif

let private startSessionWith (checker: FSharpChecker) (project: Project) (capabilities: string list) =
    let session = checker.CreateHotReloadSession(capabilities)

    match session.AddProject(project.Snapshot) |> Async.RunSynchronously with
    | Ok() -> session
    | Result.Error error -> failwithf "AddProject failed: %A" error

#if NETCOREAPP
let private expectCapabilityRefusal (capability: string) (result: Result<FSharpHotReloadDelta, FSharpHotReloadError>) =
    match result with
    | Result.Error(FSharpHotReloadError.UnsupportedEdit [ edit ]) ->
        Assert.Equal("FSHRDL016", edit.Id)
        Assert.Contains(capability, edit.Message)
    | other -> failwithf "Expected a refusal for the missing %s capability, got %A" capability other
#endif

#if NETCOREAPP
// The attribute line stays empty in the baseline, so the method does not move.
let private describedSource (attribute: string) =
    $"\nmodule Sample.Described\n\n{attribute}\nlet existing () = 1\n"

let private described (text: string) =
    describedSource $"[<System.ComponentModel.Description(\"{text}\")>]"

[<FactForNETCOREAPP>]
let ``An attribute edit of an existing method waits for its capability and then applies in each generation`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AttributeEdit", describedSource "")
    project.Build()
    use session = startSessionWith checker project [ "Baseline" ]
    let assembly = project.LoadRunningCopy()
    let existing = assembly.GetType("Sample.Described").GetMethod("existing")

    let descriptions () =
        existing.GetCustomAttributes(typeof<System.ComponentModel.DescriptionAttribute>, false)
        |> Array.map (fun attribute -> (attribute :?> System.ComponentModel.DescriptionAttribute).Description)
        |> Array.toList

    project.Edit(session, described "a") |> expectCapabilityRefusal "ChangeCustomAttributes"
    session.Commit()
    session.UpdateCapabilities([ "Baseline"; "ChangeCustomAttributes" ])
    apply assembly (session.EmitDelta(project.Snapshot) |> Async.RunSynchronously |> expectDelta)
    session.Commit()
    Assert.Equal<string list>([ "a" ], descriptions ())

    // The next generations change the argument and then remove the attribute.
    for source, expected in [ described "b", [ "b" ]; describedSource "", [] ] do
        apply assembly (project.Edit(session, source) |> expectDelta)
        session.Commit()
        Assert.Equal<string list>(expected, descriptions ())
        Assert.Equal(1, existing.Invoke(null, [||]) :?> int)

let private scalerSource (defaultFactor: int) (body: string) =
    $"\nnamespace Sample\n\nopen System.Runtime.InteropServices\n\ntype Scaler =\n    static member Scale([<Optional; DefaultParameterValue({defaultFactor})>] factor: int) = {body}\n"

[<FactForNETCOREAPP>]
let ``An edit that changes only a parameter default is refused, and a retry that keeps the default applies`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "ParameterDefault", scalerSource 2 "factor * 10")
    project.Build()
    use session = startSession checker project
    let assembly = project.LoadRunningCopy()
    let scale = assembly.GetType("Sample.Scaler").GetMethod("Scale")
    let call (factor: int) = scale.Invoke(null, [| box factor |]) :?> int

    // Callers compile the default into their own code, so a running caller would keep 2. The
    // classifier refuses the edit as a signature change, before the emitter sees it.
    match project.Edit(session, scalerSource 3 "factor * 10") with
    | Result.Error(FSharpHotReloadError.UnsupportedEdit [ edit ]) ->
        Assert.Equal("FSHRDL001", edit.Id)
        Assert.Equal(Some "ParameterDefault.Sample.Scale", edit.SymbolName)
    | other -> failwithf "Expected the default change to be refused, got %A" other

    session.Commit()
    apply assembly (project.Edit(session, scalerSource 2 "factor * 100") |> expectDelta)
    session.Commit()
    Assert.Equal(400, call 4)
    let factor = scale.GetParameters() |> Array.exactlyOne
    Assert.Equal(box 2, factor.DefaultValue)
#endif

#if NETCOREAPP
// The property line stays empty in the baseline, so no existing method moves. The property comes
// first, so the rows of the fresh image differ from the running rows.
let private pointsSource (secondary: int option) (keep: int) =
    let property =
        secondary
        |> Option.map (fun value -> $"    member _.Secondary = {value}")
        |> Option.defaultValue ""

    $"\nmodule Sample.Points\n\ntype SampleType() =\n{property}\n    member _.Keep() = {keep}\n"

/// The commit keeps the sequence points of an added getter at its running token, so an idle
/// rebuild emits nothing and an edit of another method leaves the getter alone.
[<FactForNETCOREAPP>]
let ``An added getter updates only when an edit changes it`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedPoints", pointsSource None 1)
    project.Build()
    use session = startSessionWith checker project [ "Baseline"; "AddMethodToExistingType" ]
    let assembly = project.LoadRunningCopy()
    let sampleType = assembly.GetType("Sample.Points+SampleType")
    let sample = Activator.CreateInstance sampleType
    let keep = sampleType.GetMethod("Keep")

    let applyAndCommit source =
        let delta = project.Edit(session, source) |> expectDelta
        apply assembly delta
        session.Commit()
        delta.UpdatedMethods

    let expectNoChanges source =
        match project.Edit(session, source) with
        | Result.Error FSharpHotReloadError.NoChanges -> ()
        | other -> failwithf "Expected no changes, got %A" other

    let added = applyAndCommit (pointsSource (Some 42) 1)
    let getter = sampleType.GetProperty("Secondary").GetMethod
    Assert.Equal<int list>([ getter.MetadataToken ], added)
    Assert.Equal(42, getter.Invoke(sample, [||]) :?> int)

    expectNoChanges (pointsSource (Some 42) 1)
    Assert.Equal<int list>([ keep.MetadataToken ], applyAndCommit (pointsSource (Some 42) 2))
    Assert.Equal(2, keep.Invoke(sample, [||]) :?> int)

    // An edit of the property updates the getter that the first delta added.
    Assert.Equal<int list>([ getter.MetadataToken ], applyAndCommit (pointsSource (Some 43) 2))
    Assert.Equal(43, getter.Invoke(sample, [||]) :?> int)
    expectNoChanges (pointsSource (Some 43) 2)
#endif
