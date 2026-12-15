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
    let mutable extraOptions: string list = []

    let options () =
        { scriptOptions with
            SourceFiles = [| sourcePath |]
            OtherOptions =
                [|
                    yield! [| "--target:library"; "--langversion:preview"; "--optimize-"; "--debug:portable"; "--deterministic"; $"--out:{outputPath}" |]
                    for reference in references do
                        yield $"-r:{reference}"
                    yield! extraOptions
                    yield! scriptOptions.OtherOptions
                |]
        }

    /// The assemblies that the next build references besides the framework.
    member _.References
        with get () = references
        and set value = references <- value

    /// Compiler options that the next build adds after the defaults, such as another target.
    member _.Options
        with get () = extraOptions
        and set value = extraOptions <- value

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
    /// context, so builds of one assembly name can run side by side. The context does not look beside
    /// the assembly for a reference, so it loads the references first.
    member _.LoadRunningCopy() =
        let runningPath = Path.Combine(directory, "running", Path.GetFileName outputPath)
        Directory.CreateDirectory(Path.GetDirectoryName runningPath) |> ignore
        File.Copy(outputPath, runningPath, true)
        File.Copy(Path.ChangeExtension(outputPath, ".pdb"), Path.ChangeExtension(runningPath, ".pdb"), true)
        let context = AssemblyLoadContext($"hot-reload-{Guid.NewGuid():N}")

        for reference in references do
            context.LoadFromAssemblyPath reference |> ignore

        context.LoadFromAssemblyPath runningPath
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

// The declaration line stays empty in the baseline, so no existing method moves.
let private moduleValueSource (declaration: string) (readBody: string) =
    $"\nmodule Sample.Counter\n\n{declaration}\nlet read () = {readBody}\n"

#if NETCOREAPP
/// The HasCustomAttribute coded index of each attribute row of a delta, in row order.
let private attributeParents (delta: FSharpHotReloadDelta) =
    use provider =
        MetadataReaderProvider.FromMetadataImage(System.Collections.Immutable.ImmutableArray.CreateRange delta.Metadata)

    let reader = provider.GetMetadataReader()

    let tag (kind: HandleKind) =
        match kind with
        | HandleKind.MethodDefinition -> 0
        | HandleKind.FieldDefinition -> 1
        | HandleKind.TypeDefinition -> 3
        | HandleKind.Parameter -> 4
        | HandleKind.PropertyDefinition -> 9
        | other -> failwith $"Unexpected attribute parent {other}"

    [
        for handle in reader.CustomAttributes do
            let parent = reader.GetCustomAttribute(handle).Parent
            (Ecma335.MetadataTokens.GetRowNumber parent <<< 5) ||| tag parent.Kind
    ]

[<FactForNETCOREAPP>]
let ``An added module value waits for the static field capability and then reads and writes its field`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedModuleValue", moduleValueSource "" "0")
    project.Build()
    use session = startSessionWith checker project [ "Baseline"; "AddMethodToExistingType" ]
    let assembly = project.LoadRunningCopy()
    let counter = assembly.GetType("Sample.Counter")
    let read () = counter.GetMethod("read").Invoke(null, [||]) :?> int
    Assert.Equal(0, read ())

    // The startup class of the file has no type initializer, so the runtime counts it as initialized
    // once anything in the process loads it. Load it here, so the outcome does not depend on that.
    assembly.GetType("<StartupCode$AddedModuleValue>.$Sample.Counter", true) |> ignore

    let total = "[<System.ComponentModel.Description(\"running total\")>]\nlet mutable total = 41"
    project.Edit(session, moduleValueSource total "0") |> expectCapabilityRefusal "AddStaticFieldToExistingType"

    // Had the refused emit staged the value, this commit would hide it from the retry.
    session.Commit()
    session.UpdateCapabilities([ "Baseline"; "AddMethodToExistingType"; "AddStaticFieldToExistingType" ])
    let delta = session.EmitDelta(project.Snapshot) |> Async.RunSynchronously |> expectDelta
    Assert.Contains("AddStaticFieldToExistingType", delta.RequiredCapabilities)

    // The property, its accessors and the field get attribute rows, which the delta adds in the
    // order of their parents, as a sorted table needs.
    let parents = attributeParents delta
    Assert.True(parents.Length > 1, $"Expected several attribute rows, got %A{parents}")
    Assert.Equal<int list>(List.sort parents, parents)
    apply assembly delta
    session.Commit()

    // The class has initialized, so the new type initializer does not run and the value starts
    // at its default value.
    let property = counter.GetProperty("total")
    Assert.Equal(0, property.GetValue(null) :?> int)
    property.SetValue(null, 7)
    Assert.Equal(7, property.GetValue(null) :?> int)

    let description =
        property.GetCustomAttributes(typeof<System.ComponentModel.DescriptionAttribute>, false)
        |> Array.exactlyOne
        :?> System.ComponentModel.DescriptionAttribute

    Assert.Equal("running total", description.Description)

    // A later body edit reads the field that the delta added, and the field keeps its state.
    apply assembly (project.Edit(session, moduleValueSource total "total + 1") |> expectDelta)
    session.Commit()
    Assert.Equal(8, read ())

    // The file has initialized now. An edit that changes its startup code, or adds a side effect to
    // it, is refused whole, and the values keep their state.
    let extra = "let mutable extra = 7"
    let changedTotal = total.Replace("41", "42")

    for source, reason in
        [
            moduleValueSource $"{total}\n{extra}\ndo total <- 100" "total + extra", "cannot be reapplied"
            moduleValueSource $"{changedTotal}\n{extra}" "total + extra", "cannot be reapplied"
            // The existing value moves down a line, which renames the field that its initializer sets.
            moduleValueSource $"{extra}\n{total}" "total + extra", "total@"
        ] do
        Assert.Contains(reason, project.Edit(session, source) |> expectRestart)
        Assert.Equal(8, read ())

    // A second value goes into the type initializer of the file. The runtime does not run it again,
    // so the value starts at its default value.
    apply assembly (project.Edit(session, moduleValueSource $"{total}\n{extra}" "total + extra") |> expectDelta)
    session.Commit()
    let extraProperty = counter.GetProperty("extra")
    Assert.Equal(0, extraProperty.GetValue(null) :?> int)
    Assert.Equal(7, read ())
    extraProperty.SetValue(null, 13)
    Assert.Equal(13, extraProperty.GetValue(null) :?> int)
    Assert.Equal(7, property.GetValue(null) :?> int)
    property.SetValue(null, 9)
    Assert.Equal(22, read ())

/// The startup class of a file has a type initializer only if the file has static state. A class
/// without one counts as initialized once anything loads it, which a test cannot rule out, so each
/// row loads the class before the update.
[<TheoryForNETCOREAPP>]
[<InlineData("let mutable seed = 1", "the startup class", 5)>]
[<InlineData("let mutable seed = 1", "every type", 5)>]
[<InlineData("", "the startup class", 0)>]
[<InlineData("", "every type", 0)>]
let ``An added module puts its value on the startup class, which runs its initializer unless the class has initialized``
    (state: string, loaded: string, initialValue: int)
    =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedModule", moduleValueSource state "0")
    project.Build()

    use session =
        startSessionWith checker project [ "Baseline"; "NewTypeDefinition"; "AddMethodToExistingType"; "AddStaticFieldToExistingType" ]

    let assembly = project.LoadRunningCopy()

    match loaded with
    | "the startup class" -> assembly.GetType("<StartupCode$AddedModule>.$Sample.Counter", true) |> ignore
    | _ -> assembly.GetTypes() |> ignore

    let read () = assembly.GetType("Sample.Counter").GetMethod("read").Invoke(null, [||]) :?> int
    let tools = $"{state}\nmodule Tools =\n    let mutable counter = 5"

    // A loaded class whose type initializer has not run still runs it, so the updated initializer
    // sets the value. A loaded class without one has initialized, so the value starts at 0.
    apply assembly (project.Edit(session, moduleValueSource tools "Tools.counter") |> expectDelta)
    session.Commit()
    Assert.Equal(initialValue, read ())

    assembly.GetType("Sample.Counter+Tools").GetProperty("counter").SetValue(null, 6)
    apply assembly (project.Edit(session, moduleValueSource tools "Tools.counter * 2") |> expectDelta)
    session.Commit()
    Assert.Equal(12, read ())

let private counterClassSource (field: string) (snapshotBody: string) =
    $"\nmodule Sample.Fields\n\ntype Counter() =\n{field}\n    member _.Snapshot() = {snapshotBody}\n"

[<FactForNETCOREAPP>]
let ``An added instance field waits for its capability and runs its initializer in instances that the update constructs`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedInstanceField", counterClassSource "" "-1")
    project.Build()
    use session = startSessionWith checker project [ "Baseline" ]
    let assembly = project.LoadRunningCopy()
    let counterType = assembly.GetType("Sample.Fields+Counter")
    let snapshot (instance: obj) = counterType.GetMethod("Snapshot").Invoke(instance, [||]) :?> int
    let existing = Activator.CreateInstance counterType
    Assert.Equal(-1, snapshot existing)

    let field = "    let mutable total = 41"
    project.Edit(session, counterClassSource field "total") |> expectCapabilityRefusal "AddInstanceFieldToExistingType"
    session.Commit()
    session.UpdateCapabilities([ "Baseline"; "AddInstanceFieldToExistingType" ])
    apply assembly (session.EmitDelta(project.Snapshot) |> Async.RunSynchronously |> expectDelta)
    session.Commit()

    // An instance that the update did not construct holds the default value, as in C#.
    Assert.Equal(0, snapshot existing)
    let created = Activator.CreateInstance counterType
    Assert.Equal(41, snapshot created)

    let total = counterType.GetField("total", BindingFlags.NonPublic ||| BindingFlags.Instance)
    total.SetValue(created, 5)
    Assert.Equal(5, snapshot created)

    apply assembly (project.Edit(session, counterClassSource field "total + 1") |> expectDelta)
    session.Commit()
    Assert.Equal(6, snapshot created)
    Assert.Equal(1, snapshot existing)

[<FactForNETCOREAPP>]
let ``An added auto property applies with its backing field and the attribute of its property`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedAutoProperty", counterClassSource "" "-1")
    project.Build()
    use session = startSessionWith checker project [ "Baseline"; "AddMethodToExistingType"; "AddInstanceFieldToExistingType" ]
    let assembly = project.LoadRunningCopy()
    let counterType = assembly.GetType("Sample.Fields+Counter")

    let property =
        "    [<System.ComponentModel.Description(\"count\")>]\n    member val Count = 3 with get, set"

    apply assembly (project.Edit(session, counterClassSource property "-1") |> expectDelta)
    session.Commit()

    let count = counterType.GetProperty("Count")
    let created = Activator.CreateInstance counterType
    Assert.Equal(3, count.GetValue(created) :?> int)
    count.SetValue(created, 8)
    Assert.Equal(8, count.GetValue(created) :?> int)

    let description =
        count.GetCustomAttributes(typeof<System.ComponentModel.DescriptionAttribute>, false)
        |> Array.exactlyOne
        :?> System.ComponentModel.DescriptionAttribute

    Assert.Equal("count", description.Description)
#endif

let private greeterSource (selfIdentifier: string) (greetBody: string) =
    $"\nmodule Sample.Capture\n\ntype Greeter(name: string){selfIdentifier} =\n    let greeting = \"Hello\"\n    member _.Greet() = {greetBody}\n"

/// A member that starts to read a constructor parameter or a class let makes it a field, and a self
/// identifier adds a field that every member checks. An instance built before the edit lacks the
/// value of such a field. TypedTreeDiffTests checks the reason for each.
[<Theory>]
[<InlineData("", "\"Hi \" + name")>]
[<InlineData("", "greeting + \"!\"")>]
[<InlineData(" as this", "\"Hi\"")>]
let ``An edit that turns a value of a running instance into a field is refused, and a retry without it applies`` (selfIdentifier: string, greetBody: string) =
#if NETCOREAPP
    requireRuntimeUpdates ()
#endif
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "CapturedValue", greeterSource "" "\"Hi\"")
    project.Build()
    use session = startSessionWith checker project [ "Baseline"; "AddMethodToExistingType"; "AddInstanceFieldToExistingType" ]
#if NETCOREAPP
    let assembly = project.LoadRunningCopy()
    let greeter = assembly.GetType("Sample.Capture+Greeter")
    let existing = Activator.CreateInstance(greeter, [| box "Ada" |])
    let greet () = greeter.GetMethod("Greet").Invoke(existing, [||]) :?> string
#endif

    let refusal = project.Edit(session, greeterSource selfIdentifier greetBody) |> expectRestart
    Assert.Contains("Changing the representation of 'Sample.Capture.Greeter", refusal)

    // The refusal staged nothing, so the retry is a delta from the baseline.
    let retry = project.Edit(session, greeterSource "" "\"Hey\"") |> expectDelta
    Assert.Equal(1, retry.UpdatedMethods.Length)
#if NETCOREAPP
    Assert.Equal("Hi", greet ())
    apply assembly retry
    Assert.Equal("Hey", greet ())
#endif

#if NETCOREAPP
let private holderSource (field: string) (readBody: string) =
    $"\nmodule Sample.Slots\n\ntype Holder() =\n{field}\n    member this.Read() = {readBody}\n"

[<FactForNETCOREAPP>]
let ``An added DefaultValue field applies without a method update and a later edit reads it`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "AddedDefaultValueField", holderSource "" "-1")
    project.Build()
    use session = startSessionWith checker project [ "Baseline"; "AddInstanceFieldToExistingType" ]
    let assembly = project.LoadRunningCopy()
    let holderType = assembly.GetType("Sample.Slots+Holder")
    let holder = Activator.CreateInstance holderType
    let read () = holderType.GetMethod("Read").Invoke(holder, [||]) :?> int

    let field = "    [<DefaultValue>] val mutable Slot: int"
    let added = project.Edit(session, holderSource field "-1") |> expectDelta
    Assert.Empty(added.UpdatedMethods)
    apply assembly added
    session.Commit()

    holderType.GetField("Slot").SetValue(holder, 9)
    apply assembly (project.Edit(session, holderSource field "this.Slot") |> expectDelta)
    session.Commit()
    Assert.Equal(9, read ())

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

[<FactForNETCOREAPP>]
let ``A value added to the entry file of an executable after its entry point ran starts at its default value`` () =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let source declarations readBody = moduleValueSource declarations readBody + "\n[<EntryPoint>]\nlet main _ = 0\n"
    let total = "let mutable total = 41"
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, "EntryFileValue", source total "total", Options = [ "--target:exe" ])
    project.Build()
    use session = startSessionWith checker project [ "Baseline"; "AddMethodToExistingType"; "AddStaticFieldToExistingType" ]
    let assembly = project.LoadRunningCopy()
    assembly.EntryPoint.Invoke(null, [| box Array.empty<string> |]) |> ignore
    let counter = assembly.GetType("Sample.Counter")
    let read () = counter.GetMethod("read").Invoke(null, [||]) :?> int
    Assert.Equal(41, read ())

    apply assembly (project.Edit(session, source $"{total}\nlet mutable extra = 7" "total + extra") |> expectDelta)
    session.Commit()
    Assert.Equal(41, read ())
    counter.GetProperty("extra").SetValue(null, 13)
    Assert.Equal(54, read ())
#endif

/// An executable whose last file has no entry point sets its values in 'main@'. A --realsig+ build
/// sets them in a method that the type initializer of the module calls.
[<Theory>]
[<InlineData("--target:exe", "no single initializer")>]
[<InlineData("--realsig+", "does not set the field")>]
let ``A value whose field the type initializer does not set is refused and stages nothing`` (option: string, reason: string) =
#if NETCOREAPP
    requireRuntimeUpdates ()
#endif
    let checker = createChecker ()
    let total = "let mutable total = 41"
    let name = if option = "--realsig+" then "RealsigValue" else "MainValue"
    let project = Project(checker, TestFramework.createTemporaryDirectory().FullName, name, moduleValueSource total "total", Options = [ option ])
    project.Build()
    use session = startSessionWith checker project [ "Baseline"; "AddMethodToExistingType"; "AddStaticFieldToExistingType" ]
#if NETCOREAPP
    let assembly = project.LoadRunningCopy()

    match assembly.EntryPoint with
    | null -> ()
    | entryPoint -> entryPoint.Invoke(null, [||]) |> ignore

    let read () = assembly.GetType("Sample.Counter").GetMethod("read").Invoke(null, [||]) :?> int
    Assert.Equal(41, read ())
#endif
    Assert.Contains(reason, project.Edit(session, moduleValueSource $"{total}\nlet mutable extra = 7" "total + extra") |> expectRestart)

    // The refusal staged nothing, so the retry is a delta from the baseline.
    let retry = project.Edit(session, moduleValueSource total "total + 1") |> expectDelta
    Assert.Equal(1, retry.UpdatedMethods.Length)
#if NETCOREAPP
    apply assembly retry
    Assert.Equal(42, read ())

/// What an edit does to the running assembly, compared with a full build of the same source.
type private FullBuildExpectation =
    /// The delta applies, and `run` returns what a full build of the source returns.
    | MatchesFullBuild
    /// The session requires a restart and the running assembly keeps its last committed result.
    | RequiresRestart

let private allCapabilities =
    [
        "Baseline"
        "AddMethodToExistingType"
        "AddStaticFieldToExistingType"
        "AddInstanceFieldToExistingType"
        "NewTypeDefinition"
        "ChangeCustomAttributes"
        "UpdateParameters"
        "GenericUpdateMethod"
        "GenericAddMethodToExistingType"
        "GenericAddFieldToExistingType"
    ]

/// Builds the baseline with the option and the references, starts a session with the capabilities on it,
/// sends each edit through the same build, and compares `Sample.Probe.run` of the running assembly with a
/// full build of the edit.
let private runEditsAgainstFullBuildsWith
    (references: string list)
    (capabilities: string list)
    (name: string)
    (useHotReloadNames: bool)
    (baselineSource: string)
    (edits: (string * FullBuildExpectation) list)
    =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let options = if useHotReloadNames then [ "--test:HotReloadDeltas" ] else []

    let run (assembly: Assembly) =
        assembly.GetType("Sample.Probe").GetMethod("run").Invoke(null, [||]) :?> string

    let fullBuild (source: string) =
        let project =
            Project(checker, TestFramework.createTemporaryDirectory().FullName, name, source, Options = options, References = references)

        project.Build()
        run (project.LoadRunningCopy())

    let project =
        Project(checker, TestFramework.createTemporaryDirectory().FullName, name, baselineSource, Options = options, References = references)

    project.Build()

    use session = startSessionWith checker project capabilities

    let assembly = project.LoadRunningCopy()
    let mutable expected = fullBuild baselineSource
    Assert.Equal(expected, run assembly)

    for source, expectation in edits do
        match expectation with
        | MatchesFullBuild ->
            apply assembly (project.Edit(session, source) |> expectDelta)
            session.Commit()
            expected <- fullBuild source
        | RequiresRestart -> project.Edit(session, source) |> expectRestart |> ignore

        Assert.Equal(expected, run assembly)

let private runEditsAgainstFullBuilds name useHotReloadNames baselineSource edits =
    runEditsAgainstFullBuildsWith [] allCapabilities name useHotReloadNames baselineSource edits

/// A byte literal, a constant array and a quotation keep their data in FieldRVA fields that IlxGen
/// names after a source line. `run` reads the array without Array.sum, whose debug copy IlxGen
/// also names after a source line.
let private staticDataSource (bytes: string) (quotation: string) (lineAbove: string) (suffix: string) =
    $"""module Sample.Probe
let quotation () = <@ {quotation} @>
{lineAbove}let bytes () = "{bytes}"B
let numbers () = [| 1; 2; 3; 4; 5; 6; 7 |]

let run () =
    System.Text.Encoding.ASCII.GetString(bytes ()) + ":" + string ((numbers ()).[6] + (numbers ()).Length) + ":" + sprintf "%%A" (quotation ()) + "{suffix}"
"""

[<TheoryForNETCOREAPP>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``A line shift preserves static data and a byte literal or quotation edit requires a restart`` (useHotReloadNames: bool) =
    // The quotation stays above the inserted line: its data holds its source range.
    let moved = "// a line that moves the byte literal and the array\n"

    runEditsAgainstFullBuilds
        "StaticData"
        useHotReloadNames
        (staticDataSource "hello" "1 + 1" "" "|1")
        [
            staticDataSource "hello" "1 + 1" moved "|2", MatchesFullBuild
            staticDataSource "HELLO" "1 + 1" moved "|2", RequiresRestart
            staticDataSource "hello" "1 + 1" moved "|3", MatchesFullBuild
            staticDataSource "hello" "1 + 2" moved "|3", RequiresRestart
            staticDataSource "hello" "1 + 1" "" "|4", MatchesFullBuild
        ]

let private generatedClassSource (objectBody: string) (lambda: string) =
    $"""module Sample.Probe

let make (n: int) = {{ new System.Object() with member _.ToString() = {objectBody} }}

let numbers (xs: int list) = xs |> List.map ({lambda}) |> List.map string |> String.concat ","

let run () = (make 5).ToString() + "|" + numbers [ 1; 2; 3 ]
"""

[<TheoryForNETCOREAPP>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``Edits that change an object expression or closure class require a restart, and body edits of both apply`` (useHotReloadNames: bool) =
    // An object expression that gains a capture needs a constructor that the running class does not
    // have, and a lambda that returns another type needs another closure base type.
    runEditsAgainstFullBuilds
        "GeneratedClasses"
        useHotReloadNames
        (generatedClassSource "\"a\"" "fun x -> x + 1")
        [
            generatedClassSource "\"a\" + string n" "fun x -> x + 1", RequiresRestart
            generatedClassSource "\"b\"" "fun x -> x + 1", MatchesFullBuild
            generatedClassSource "\"b\"" "fun x -> float x + 0.5", RequiresRestart
            generatedClassSource "\"c\"" "fun x -> x + 2", MatchesFullBuild
        ]

/// Array.sum is inline. A debug build calls a copy of it that IlxGen names after the line of the
/// call, or with a hot reload name.
let private inlineCopySource (lineAbove: string) (suffix: string) =
    $"""module Sample.Probe
{lineAbove}let numbers () = [| 1; 2; 3 |]

let run () = string (Array.sum (numbers ())) + "{suffix}"
"""

[<TheoryForNETCOREAPP>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``A line shift that renames the debug copy of an inline function requires a restart without hot reload names`` (useHotReloadNames: bool) =
    // Without hot reload names the copy has a new name, and the session adds no compiler-generated
    // method to a running type.
    let shift =
        if useHotReloadNames then MatchesFullBuild else RequiresRestart

    runEditsAgainstFullBuilds
        "InlineCopy"
        useHotReloadNames
        (inlineCopySource "" "|1")
        [ inlineCopySource "// a line that moves the call of Array.sum\n" "|2", shift; inlineCopySource "" "|3", MatchesFullBuild ]

/// A.double and B.double give their copies one name and one signature, and run other code. So do A.pick
/// and B.pick, whose copy in a generic caller is a generic method that the caller calls through an
/// instantiation.
let private swappedCallersSource (lineAbove: string) (first: string) (second: string) (suffix: string) =
    $"""module Sample.Probe
module A =
    let inline double (x: ^T) : ^T = x + x
    let inline pick (_: 'T) (n: ^N) : ^N = n + n
module B =
    let inline double (x: ^T) : ^T = x + x + x
    let inline pick (_: 'T) (n: ^N) : ^N = n + n + n
{lineAbove}let {first}
let {second}
let run () = string (f () + g ()) + "{suffix}"
"""

[<TheoryForNETCOREAPP>]
[<InlineData(false, "", false)>]
[<InlineData(true, "", false)>]
[<InlineData(false, "// a line that moves the callers\n", false)>]
[<InlineData(true, "// a line that moves the callers\n", false)>]
[<InlineData(false, "", true)>]
[<InlineData(true, "", true)>]
[<InlineData(false, "// a line that moves the callers\n", true)>]
[<InlineData(true, "// a line that moves the callers\n", true)>]
let ``A debug copy that takes the code of another call never changes what an unchanged caller runs``
    (useHotReloadNames: bool, lineAbove: string, generic: bool)
    =
    // g moves above f and calls B's function. Its copy takes the name and ordinal of the running copy that f
    // calls. f does not change, so it must call the copy that runs A's function. Without hot reload names the
    // moved line renames the copies, and the session adds no compiler-generated method to a running type.
    let swap =
        if lineAbove = "" || useHotReloadNames then
            MatchesFullBuild
        else
            RequiresRestart

    let call caller (inlineModule: string) argument =
        if generic then
            $"{caller} (x: 'a) = {inlineModule}.pick x {argument}"
        else
            $"{caller} () = {inlineModule}.double {argument}"

    runEditsAgainstFullBuilds
        "SwappedCallers"
        useHotReloadNames
        (swappedCallersSource "" (call "f" "A" 1) (call "g" "A" 10) "|1")
        [
            swappedCallersSource lineAbove (call "g" "B" 10) (call "f" "A" 1) "|2", swap
            swappedCallersSource "" (call "f" "A" 1) (call "g" "A" 10) "|3", MatchesFullBuild
        ]

/// Inline functions of another assembly. A copy of one of them has no sequence points, so no line edit
/// shows that a moved call gave the copy the code of another function. A.double and B.double give their
/// copies one name, one signature and one size, and so do A.pick and B.pick.
let private hiddenLibrary () =
    let directory = TestFramework.createTemporaryDirectory().FullName

    let library =
        Project(
            createChecker (),
            directory,
            "Hidden",
            """namespace Hidden
module A =
    let inline double (x: ^T) : ^T = x + x
    let inline pick (_: 'T) (n: ^N) : ^N = n + n
module B =
    let inline double (x: ^T) : ^T = x * x
    let inline pick (_: 'T) (n: ^N) : ^N = n * n
"""
        )

    library.Build()
    Path.Combine(directory, "Hidden.dll")

let private hiddenCallersSource (first: string) (second: string) (suffix: string) =
    $"""module Sample.Probe
let {first}
let {second}
let run () = string (f () + g ()) + "{suffix}"
"""

[<TheoryForNETCOREAPP>]
[<InlineData(false, false)>]
[<InlineData(true, false)>]
[<InlineData(false, true)>]
[<InlineData(true, true)>]
let ``A debug copy of an inline function of another assembly never changes what an unchanged caller runs``
    (useHotReloadNames: bool, generic: bool)
    =
    // g moves above f and calls B's function. Its copy takes the name of the running copy that f calls, and
    // neither copy has a sequence point. f does not change, so it must call a copy that runs A's function.
    let call caller (inlineModule: string) argument =
        if generic then
            $"{caller} (x: 'a) = Hidden.{inlineModule}.pick x {argument}"
        else
            $"{caller} () = Hidden.{inlineModule}.double {argument}"

    runEditsAgainstFullBuildsWith
        [ hiddenLibrary () ]
        allCapabilities
        "HiddenCallers"
        useHotReloadNames
        (hiddenCallersSource (call "f" "A" 1) (call "g" "A" 10) "|1")
        [
            hiddenCallersSource (call "g" "B" 10) (call "f" "A" 1) "|2", MatchesFullBuild
            hiddenCallersSource (call "f" "A" 1) (call "g" "A" 10) "|3", MatchesFullBuild
        ]

[<TheoryForNETCOREAPP>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``A debug copy of an inline function of another assembly runs the function that its caller now calls``
    (useHotReloadNames: bool)
    =
    // f calls B.double instead of A.double. Its code still calls the same copy, which must run B.double.
    runEditsAgainstFullBuildsWith
        [ hiddenLibrary () ]
        [ "Baseline" ]
        "HiddenSwitch"
        useHotReloadNames
        (hiddenCallersSource "f () = Hidden.A.double 3" "g () = 10" "|1")
        [
            hiddenCallersSource "f () = Hidden.B.double 3" "g () = 10" "|2", MatchesFullBuild
            hiddenCallersSource "f () = Hidden.A.double 3" "g () = 10" "|3", MatchesFullBuild
        ]

[<TheoryForNETCOREAPP>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``A generic caller of a changed debug copy needs the generic update capability`` (useHotReloadNames: bool) =
    requireRuntimeUpdates ()
    let checker = createChecker ()
    let library = hiddenLibrary ()
    let options = if useHotReloadNames then [ "--test:HotReloadDeltas" ] else []

    let source (first: string) (second: string) (suffix: string) =
        $"""module Sample.Probe
let {first}
let {second}
let run () = string (f "s" + g ()) + "{suffix}"
"""

    let project =
        Project(
            checker,
            TestFramework.createTemporaryDirectory().FullName,
            "GenericCaller",
            source "f (x: 'a) = Hidden.A.double 1" "g () = Hidden.A.double 10" "|1",
            Options = options,
            References = [ library ]
        )

    project.Build()
    use session = startSessionWith checker project [ "Baseline" ]
    let assembly = project.LoadRunningCopy()

    let run () =
        assembly.GetType("Sample.Probe").GetMethod("run").Invoke(null, [||]) :?> string

    Assert.Equal("22|1", run ())

    // g does not need the capability, but f calls the copy that g's call takes, and f is generic.
    project.Edit(session, source "g () = Hidden.B.double 10" "f (x: 'a) = Hidden.A.double 1" "|2")
    |> expectCapabilityRefusal "GenericUpdateMethod"

    Assert.Equal("22|1", run ())

    // The refusal staged nothing, so an edit of run alone applies to the running code.
    let delta =
        project.Edit(session, source "f (x: 'a) = Hidden.A.double 1" "g () = Hidden.A.double 10" "|3")
        |> expectDelta

    apply assembly delta
    session.Commit()
    Assert.Equal("22|3", run ())
#endif
