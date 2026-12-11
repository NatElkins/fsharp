#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open System
open System.IO
open System.Reflection
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open System.Runtime.Loader
open System.Threading.Tasks
open Xunit

open Microsoft.FSharp.Reflection

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.HotReload
open FSharp.Compiler.Text
open FSharp.Test
open FSharp.Test.Utilities

/// A disk-started session of a --test:HotReloadDeltas project whose assembly runs in the test
/// process. Closures and state machines that exist before an edit run again after it: each edit
/// either makes them behave as a full build of the edited source would, or asks for a restart and
/// leaves them as they were.
[<Collection(nameof NotThreadSafeResourceCollection)>]
module ClosureIdentityTests =

    type private Outcome =
        | Applied
        | Restart of messages: string list

    type private Running =
        {
            Checker: FSharpChecker
            Options: FSharpProjectOptions
            SourcePath: string
            Session: FSharpHotReloadSession
            Assembly: Assembly
        }

        interface IDisposable with
            member this.Dispose() = (this.Session :> IDisposable).Dispose()

    let private requireRuntimeUpdates () =
        Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")

    /// The capabilities that this runtime reports, as a host passes them to the session.
    let private runtimeCapabilities () =
        let capabilities =
            typeof<MetadataUpdater>
                .GetMethod("GetCapabilities", BindingFlags.NonPublic ||| BindingFlags.Static)
                .Invoke(null, [||])
            :?> string

        capabilities.Split(' ', StringSplitOptions.RemoveEmptyEntries)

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

    /// Each project gets its own directory and assembly name, so the test process can load the
    /// running assembly and full builds side by side.
    let private projectOptionsWith (testFlags: string list) (checker: FSharpChecker) (source: string) =
        let name = $"ClosureIdentity{Guid.NewGuid():N}"
        let directory = Path.Combine(Path.GetTempPath(), "fcs-closure-identity", name)
        Directory.CreateDirectory directory |> ignore
        let sourcePath = Path.Combine(directory, "Library.fs")
        File.WriteAllText(sourcePath, source)

        let options, _ =
            checker.GetProjectOptionsFromScript(
                sourcePath,
                SourceText.ofString source,
                assumeDotNetFramework = false,
                useSdkRefs = true,
                useFsiAuxLib = false
            )
            |> Async.RunSynchronouslyImmediate

        let options =
            { options with
                SourceFiles = [| sourcePath |]
                OtherOptions =
                    Array.append
                        [|
                            "--target:library"
                            "--langversion:preview"
                            "--optimize-"
                            "--debug:portable"
                            for flag in testFlags do
                                $"--test:{flag}"
                            $"""-o:{Path.Combine(directory, name + ".dll")}"""
                        |]
                        options.OtherOptions
            }

        options, sourcePath

    let private projectOptions = projectOptionsWith [ "HotReloadDeltas" ]

    let private outputPath (options: FSharpProjectOptions) =
        options.OtherOptions
        |> Array.pick (fun option -> if option.StartsWith("-o:", StringComparison.Ordinal) then Some(option.Substring 3) else None)

    let private compile (checker: FSharpChecker) (options: FSharpProjectOptions) =
        let diagnostics, exn =
            checker.Compile(Array.concat [ [| "fsc.exe" |]; options.OtherOptions; options.SourceFiles ])
            |> Async.RunSynchronouslyImmediate

        let errors =
            diagnostics
            |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)

        if errors.Length > 0 || exn.IsSome then
            failwith $"Compilation failed: %A{errors |> Array.map _.Message} %A{exn}"

    let private snapshot (options: FSharpProjectOptions) =
        FSharpProjectSnapshot.FromOptions(options, DocumentSource.FileSystem)
        |> Async.RunSynchronouslyImmediate

    let private startWith (testFlags: string list) (source: string) =
        let checker = createChecker ()
        let options, sourcePath = projectOptionsWith testFlags checker source
        compile checker options
        let assembly = Assembly.Load(File.ReadAllBytes(outputPath options))
        let session = checker.CreateHotReloadSession(runtimeCapabilities ())

        match session.AddProject(snapshot options) |> Async.RunSynchronouslyImmediate with
        | Ok() -> ()
        | Error error -> failwith $"AddProject failed: %A{error}"

        {
            Checker = checker
            Options = options
            SourcePath = sourcePath
            Session = session
            Assembly = assembly
        }

    let private start = startWith [ "HotReloadDeltas" ]

    /// Builds the edited source and applies its delta to the running assembly.
    let private edit (running: Running) (source: string) =
        File.WriteAllText(running.SourcePath, source)

        running.Checker.NotifyFileChanged(running.SourcePath, running.Options)
        |> Async.RunSynchronouslyImmediate

        compile running.Checker running.Options

        match running.Session.EmitDelta(snapshot running.Options) |> Async.RunSynchronouslyImmediate with
        | Ok delta ->
            MetadataUpdater.ApplyUpdate(
                running.Assembly,
                ReadOnlySpan delta.Metadata,
                ReadOnlySpan delta.IL,
                ReadOnlySpan(Option.defaultValue [||] delta.Pdb)
            )

            running.Session.Commit()
            Applied
        | Error(FSharpHotReloadError.UnsupportedEdit edits) -> Restart(edits |> List.map _.Message)
        | Error error -> failwith $"EmitDelta failed: %A{error}"

    let private invoke (assembly: Assembly) (name: string) =
        assembly.GetType("Sample").GetMethod(name).Invoke(null, [||])

    /// Loads a fresh build of the source into its own load context, runs setup and returns what
    /// run gives.
    let private fullBuild (source: string) (setup: string) (run: Assembly -> 'T) =
        let checker = createChecker ()
        let options, _ = projectOptions checker source
        compile checker options
        let context = AssemblyLoadContext($"full build {Guid.NewGuid():N}", isCollectible = true)

        try
            use image = new MemoryStream(File.ReadAllBytes(outputPath options))
            let assembly = context.LoadFromStream image
            invoke assembly setup |> ignore
            run assembly
        finally
            context.Unload()

    let private handler (key: string) (body: string) =
        $"handlers[\"{key}\"] <- (fun (x: int) -> {body})"

    let private handlersSource (separator: string) (first: string) (second: string) =
        $"""
module Sample

let handlers = System.Collections.Generic.Dictionary<string, int -> int>()

let register () =
    {first}{separator}{second}

let run () = string (handlers["A"] 5) + "," + string (handlers["B"] 5)
"""

    let private onSeparateLines = "\n    "

    let private runHandlers assembly = invoke assembly "run" :?> string

    let private expectApplied outcome =
        match outcome with
        | Applied -> ()
        | Restart messages -> failwith $"Expected the edit to apply, got a restart: %A{messages}"

    let private expectRestart outcome =
        match outcome with
        | Restart messages -> Assert.NotEmpty messages
        | Applied -> failwith "Expected a restart."

    let private startHandlers source =
        let running = start source
        invoke running.Assembly "register" |> ignore
        running

    let private expectFullBuild (running: Running) source =
        Assert.Equal(fullBuild source "register" runHandlers, runHandlers running.Assembly)

    [<Fact>]
    let ``A body edit at a stable site reaches the closures that exist, edit after edit`` () =
        requireRuntimeUpdates ()
        use running = startHandlers (handlersSource onSeparateLines (handler "A" "x + 1") (handler "B" "x * 10"))
        Assert.Equal("6,50", runHandlers running.Assembly)

        for first, second in [ handler "A" "x + 2", handler "B" "x * 10"; handler "A" "x + 2", handler "B" "x * 20" ] do
            let source = handlersSource onSeparateLines first second
            edit running source |> expectApplied
            expectFullBuild running source

        Assert.Equal("7,100", runHandlers running.Assembly)

    /// Each closure keeps the class of its position, so these edits would give the handlers that
    /// exist the code of another handler. The session refuses them and stages nothing, so a later
    /// edit that keeps each handler at its receiver applies.
    [<Theory>]
    [<InlineData("A:x + 1", "B:x * 10", "B:x + 2", "A:x * 10", false)>]
    [<InlineData("A:x + 1", "B:x * 10", "B:x * 10", "A:x + 1", false)>]
    [<InlineData("A:x + 1", "B:x + 1", "B:x + 1", "A:x + 2", false)>]
    [<InlineData("A:x + 1", "B:x * 10", "B:x + 1", "A:x * 10", false)>]
    [<InlineData("A:x + 1", "B:x * 10", "B:x + 2", "A:x * 10", true)>]
    let ``Handlers that trade receivers ask for a restart, and a compatible retry applies``
        (baseFirst: string, baseSecond: string, editedFirst: string, editedSecond: string, sameLine: bool)
        =
        requireRuntimeUpdates ()
        let separator = if sameLine then "; " else onSeparateLines

        let source (first: string) (second: string) =
            let registration (spec: string) =
                let key, body = spec.Split(':', 2) |> fun parts -> parts[0], parts[1]
                handler key body

            handlersSource separator (registration first) (registration second)

        let baseline = source baseFirst baseSecond
        use running = startHandlers baseline
        let before = runHandlers running.Assembly

        edit running (source editedFirst editedSecond) |> expectRestart
        Assert.Equal(before, runHandlers running.Assembly)

        let retry = handlersSource separator (handler "A" "x + 3") (handler "B" "x * 10")
        edit running retry |> expectApplied
        expectFullBuild running retry

    /// Another module's register function shares the compiled name. Closure classes nest in the
    /// type of their member, so both functions still name their closures by occurrence.
    [<Fact>]
    let ``Handlers that trade receivers ask for a restart when another module has a function of the same name`` () =
        requireRuntimeUpdates ()

        let source first second =
            handlersSource onSeparateLines first second
            + "\nmodule Other =\n    let register () = Array.map (fun x -> x + 1) [| 0 |]\n"

        use running = startHandlers (source (handler "A" "x + 1") (handler "B" "x * 10"))
        Assert.Equal("6,50", runHandlers running.Assembly)

        edit running (source (handler "B" "x + 2") (handler "A" "x * 10")) |> expectRestart
        Assert.Equal("6,50", runHandlers running.Assembly)

        let retry = source (handler "A" "x + 2") (handler "B" "x * 10")
        edit running retry |> expectApplied
        expectFullBuild running retry

    [<Fact>]
    let ``An edit of one of two identical handlers at its receiver applies`` () =
        requireRuntimeUpdates ()
        use running = startHandlers (handlersSource onSeparateLines (handler "A" "x + 1") (handler "B" "x + 1"))
        let source = handlersSource onSeparateLines (handler "A" "x + 1") (handler "B" "x + 2")
        edit running source |> expectApplied
        expectFullBuild running source
        Assert.Equal("6,7", runHandlers running.Assembly)

    [<Fact>]
    let ``Edits of both handlers at their receivers apply`` () =
        requireRuntimeUpdates ()
        use running = startHandlers (handlersSource onSeparateLines (handler "A" "x + 1") (handler "B" "x * 10"))
        let source = handlersSource onSeparateLines (handler "A" "x * 10") (handler "B" "x + 1")
        edit running source |> expectApplied
        expectFullBuild running source
        Assert.Equal("50,6", runHandlers running.Assembly)

    /// The source of f with the outer bindings g and t in the given order, each with the inner name
    /// of its lambda, or with no lambda for an empty name. The lambda of g adds gConstant and the
    /// lambda of t adds tConstant. The form puts the lambda under the inner name directly, or
    /// through a call with the inner name as its other argument.
    let private scopedSource (form: string) (gConstant: int) (tConstant: int) (bindings: (string * string) list) =
        let binding (outer: string, inner: string) =
            let constant = if outer = "t" then tConstant else gConstant
            let lambda = $"(fun (v: int) -> k + v + {constant})"

            match inner, form with
            | "", _ -> $"    let {outer} : (int -> int)[] = [||]"
            | _, "call" -> $"    let {outer} =\n        let {inner} = 0\n        let h = pick {inner} {lambda}\n        [| h |]"
            | _ -> $"    let {outer} =\n        let {inner} = {lambda}\n        [| {inner} |]"

        $"""
module Sample

let pick (_: int) (f: int -> int) = f

let f (k: int) =
{bindings |> List.map binding |> String.concat "\n"}
    Array.append g t

let mutable kept: (int -> int)[] = [||]

let keep () = kept <- f 0

let run () = kept |> Array.map (fun c -> string (c 40)) |> String.concat ","
"""

    /// A session of the source whose closures from f are kept.
    let private startKept source =
        let running = start source
        invoke running.Assembly "keep" |> ignore
        running

    /// What the kept closures give, then what the closures that f makes now give.
    let private keptAndFresh (running: Running) =
        let existing = runHandlers running.Assembly
        let fresh =
            running.Assembly.GetType("Sample").GetMethod("f").Invoke(null, [| box 0 |]) :?> (int -> int)[]

        existing, (fresh |> Array.map (fun c -> string (c 40)) |> String.concat ",")

    /// g and t trade places, and each takes the inner name of the other. The closure of each keeps
    /// its position and its inner name, but not its outer binding, so nothing proves which lambda
    /// its class continues. The edit asks for a restart and the closures keep their code. An edit of
    /// both lambdas under their own bindings applies, to the closures that exist and to new ones.
    [<Theory>]
    [<InlineData("direct")>]
    [<InlineData("call")>]
    let ``Lambdas whose inner names trade outer bindings ask for a restart`` (form: string) =
        requireRuntimeUpdates ()
        use running = startKept (scopedSource form 1 101 [ "g", "item"; "t", "entry" ])
        Assert.Equal("41,141", runHandlers running.Assembly)

        edit running (scopedSource form 2 102 [ "t", "item"; "g", "entry" ]) |> expectRestart
        Assert.Equal("41,141", runHandlers running.Assembly)

        edit running (scopedSource form 3 103 [ "g", "item"; "t", "entry" ]) |> expectApplied
        Assert.Equal(("43,143", "43,143"), keptAndFresh running)

    /// The lambda of g moves to t under the same inner name, at the same position. The closures of
    /// g would run the code of t, so the edit asks for a restart. After an edit that removes the
    /// lambda, its class keeps the closures of g, and a lambda of t does not take it back.
    [<Theory>]
    [<InlineData("direct")>]
    [<InlineData("call")>]
    let ``A lambda whose inner name moves to another outer binding asks for a restart`` (form: string) =
        requireRuntimeUpdates ()
        use running = startKept (scopedSource form 1 101 [ "g", "item"; "t", "" ])
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (scopedSource form 2 102 [ "g", ""; "t", "item" ]) |> expectRestart
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (scopedSource form 3 103 [ "g", ""; "t", "" ]) |> expectApplied
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (scopedSource form 4 104 [ "g", ""; "t", "item" ]) |> expectRestart
        Assert.Equal("41", runHandlers running.Assembly)

    /// The lambdas of g and t have the same body, so the first edit can move them between the outer
    /// bindings without a change that a closure shows. It applies but proves no class: the next edit
    /// of the bodies asks for a restart, and the kept closures keep their code.
    [<Theory>]
    [<InlineData("direct", true)>]
    [<InlineData("call", true)>]
    [<InlineData("direct", false)>]
    [<InlineData("call", false)>]
    let ``Lambdas that move between outer bindings with the same body keep their code at a later body edit``
        (form: string, swap: bool)
        =
        requireRuntimeUpdates ()

        let baseline, moved, expected =
            if swap then
                [ "g", "item"; "t", "entry" ], [ "t", "item"; "g", "entry" ], "41,41"
            else
                [ "g", "item"; "t", "" ], [ "g", ""; "t", "item" ], "41"

        use running = startKept (scopedSource form 1 1 baseline)
        Assert.Equal(expected, runHandlers running.Assembly)

        edit running (scopedSource form 1 1 moved) |> expectApplied
        Assert.Equal((expected, expected), keptAndFresh running)

        edit running (scopedSource form 3 103 moved) |> expectRestart
        Assert.Equal(expected, runHandlers running.Assembly)

    /// g and t hold their lambdas under the same inner name, so only the outer binding tells the two
    /// receivers apart. Edits of both bodies apply in place, to the closures that exist and to new ones.
    [<Theory>]
    [<InlineData("direct")>]
    [<InlineData("call")>]
    let ``Lambdas under the same inner name in two outer bindings take body edits`` (form: string) =
        requireRuntimeUpdates ()
        use running = startKept (scopedSource form 1 101 [ "g", "item"; "t", "item" ])

        edit running (scopedSource form 2 102 [ "g", "item"; "t", "item" ]) |> expectApplied
        Assert.Equal(("42,142", "42,142"), keptAndFresh running)

        edit running (scopedSource form 3 103 [ "g", "item"; "t", "item" ]) |> expectApplied
        Assert.Equal(("43,143", "43,143"), keptAndFresh running)

    let private linesSource (literal: string) (inserted: bool) =
        let insertedInMember =
            if inserted then
                "    // an inserted line shifts the closures below\n"
            else
                ""

        let insertedAtTop =
            if inserted then
                "// an inserted line shifts the endpoints below\n"
            else
                ""

        $"""
module Sample

let makePair (input: int) =
    let message = "{literal}"
{insertedInMember}    let mapperA = fun (value: int) -> value + input
    let mapperB = fun (value: int) -> value * input
    message, mapperA, mapperB

{insertedAtTop}let handler (input: int) = input + 1

let endpoints: (int -> int) list =
    [
        fun value -> handler value
        fun value -> handler (value + 1)
    ]

let probe (input: int) =
    endpoints |> List.sumBy (fun endpoint -> endpoint input)
"""

    let private invokeWith (assembly: Assembly) (name: string) (args: obj[]) =
        assembly.GetType("Sample").GetMethod(name).Invoke(null, args)

    let private closureTypeNames (path: string) =
        use pe = new PEReader(File.OpenRead path)
        let reader = pe.GetMetadataReader()

        [
            for handle in reader.TypeDefinitions do
                let name = reader.GetString(reader.GetTypeDefinition(handle).Name)

                if name.Contains('@') then
                    yield name
        ]
        |> List.sort

    /// Occurrence names hold no source line, so a line inserted above closures renames none of
    /// them, and the closures that exist keep working after the update.
    [<Fact>]
    let ``A line inserted above closures keeps their names and their existing instances`` () =
        requireRuntimeUpdates ()
        use running = start (linesSource "baseline" false)
        let namesBefore = closureTypeNames (outputPath running.Options)

        let mapperA, mapperB =
            match FSharpValue.GetTupleFields(invokeWith running.Assembly "makePair" [| box 3 |]) with
            | [| _; mapperA; mapperB |] -> mapperA :?> (int -> int), mapperB :?> (int -> int)
            | fields -> failwith $"Unexpected pair %A{fields}"

        edit running (linesSource "edited" true) |> expectApplied

        Assert.Equal<string list>(namesBefore, closureTypeNames (outputPath running.Options))
        Assert.Contains("makePair@hotreload#g0_o0", namesBefore)
        Assert.Contains("endpoints@hotreload#g0_o0", namesBefore)
        Assert.Equal(5, mapperA 2)
        Assert.Equal(6, mapperB 2)
        Assert.Equal(5, invokeWith running.Assembly "probe" [| box 1 |] |> unbox<int>)

    let private registrySource (declarations: string) (body: string) =
        $"""
module Sample

{declarations}

let handlers = System.Collections.Generic.Dictionary<string, int -> int>()

let register () =
{body}

let run () =
    let parts = System.Collections.Generic.List<string>()

    for KeyValue(key, handler) in handlers do
        parts.Add(key + "=" + string (handler 5))

    System.String.Join(",", parts)
"""

    let private marker = "type Marker() =\n    member _.Value = 1"

    let private typeDefRows (path: string) =
        use pe = new PEReader(File.OpenRead path)
        let reader = pe.GetMetadataReader()

        [
            for handle in reader.TypeDefinitions do
                reader.GetString(reader.GetTypeDefinition(handle).Name), MetadataTokens.GetRowNumber handle
        ]
        |> Map.ofList

    /// The session proves each class by the fresh and running TypeDef rows of its full name. A
    /// type added ahead of the closures shifts their fresh rows, and a class that a delta added
    /// has the row that the delta gave it. The instances made before each update run its code.
    [<Fact>]
    let ``Closures keep their instances across generations that shift their rows and add closures`` () =
        requireRuntimeUpdates ()

        let generation0 =
            registrySource "" "    handlers[\"A\"] <- (fun (x: int) -> x + 1)\n    handlers[\"B\"] <- (fun (x: int) -> x * 10)"

        let registry a b c note =
            registrySource
                marker
                $"    let offset = {note}\n    handlers[\"{a}\"] <- (fun (x: int) -> x + 2)\n    handlers[\"{b}\"] <- (fun (x: int) -> {c})\n    handlers[\"C\"] <- (fun (x: int) -> x + offset)"

        use running = startHandlers generation0
        Assert.Equal("A=6,B=50", runHandlers running.Assembly)
        let runningRows = typeDefRows (outputPath running.Options)

        edit running (registry "A" "B" "x * 10" 3) |> expectApplied
        let freshRows = typeDefRows (outputPath running.Options)
        let first = "register@hotreload#g0_o0"
        Assert.NotEqual(runningRows[first], freshRows[first])
        Assert.Equal("A=7,B=50", runHandlers running.Assembly)
        invoke running.Assembly "register" |> ignore
        Assert.Equal("A=7,B=50,C=8", runHandlers running.Assembly)

        edit running (registry "B" "A" "x * 100" 3) |> expectRestart
        Assert.Equal("A=7,B=50,C=8", runHandlers running.Assembly)
        edit running (registry "A" "B" "x * 100" 3) |> expectApplied
        Assert.Equal("A=7,B=500,C=8", runHandlers running.Assembly)

        let generation3 =
            (registry "A" "B" "x * 100" 4).Replace("x + offset)", "x + offset * 2)")

        edit running generation3 |> expectApplied
        Assert.Equal("A=7,B=500,C=11", runHandlers running.Assembly)
        invoke running.Assembly "register" |> ignore
        expectFullBuild running generation3

    let private taskSource (body: string) =
        $"""
module Sample

open System.Threading.Tasks

let gate = TaskCompletionSource<int>()
let second = TaskCompletionSource<int>()

let compute () =
    task {{
        let! x = gate.Task
{body}
    }}

let release () = gate.SetResult 5
let releaseSecond () = second.SetResult 1000
"""

    [<Fact>]
    let ``A task suspended before an edit resumes into the edited code, and an added await asks for a restart`` () =
        requireRuntimeUpdates ()
        use running = start (taskSource "        return x + 1")
        let suspended = invoke running.Assembly "compute" :?> Task<int>
        Assert.False suspended.IsCompleted

        match edit running (taskSource "        let! y = second.Task\n        return x + y") with
        | Restart messages ->
            Assert.Contains(messages, fun message -> message.Contains("state machine", StringComparison.Ordinal))
        | Applied -> failwith "Expected a restart."

        edit running (taskSource "        return x + 100") |> expectApplied

        invoke running.Assembly "release" |> ignore
        Assert.True(suspended.Wait(TimeSpan.FromSeconds 10.0), "The task did not finish.")
        Assert.Equal(105, suspended.Result)

    let private firstAwaitSource (body: string) =
        $"""
module Sample

open System.Threading.Tasks

let gate = TaskCompletionSource<int>()
let mutable starts = 0

let compute () =
    task {{
        starts <- starts + 1
{body}
    }}

let release () = gate.SetResult 5
let startCount () = starts
"""

    /// With class state machines, a task that cannot suspend can take its first await: no run of
    /// it waits, and its class takes the new fields. Once it can suspend, its awaits keep their places.
    [<Fact>]
    let ``A task without awaits takes its first await with class state machines, and then keeps its awaits in place`` () =
        requireRuntimeUpdates ()

        use running =
            startWith [ "HotReloadDeltas"; "HotReloadClassStateMachines" ] (firstAwaitSource "        return 1")

        Assert.Equal(1, (invoke running.Assembly "compute" :?> Task<int>).Result)

        edit running (firstAwaitSource "        let! x = gate.Task\n        return x + 1") |> expectApplied
        let suspended = invoke running.Assembly "compute" :?> Task<int>
        Assert.False suspended.IsCompleted

        match edit running (firstAwaitSource "        do! Task.Yield()\n        let! x = gate.Task\n        return x + 1") with
        | Restart messages ->
            Assert.Contains(messages, fun message -> message.Contains("state machine", StringComparison.Ordinal))
        | Applied -> failwith "Expected a restart."

        edit running (firstAwaitSource "        let! x = gate.Task\n        return x + 100") |> expectApplied

        invoke running.Assembly "release" |> ignore
        Assert.True(suspended.Wait(TimeSpan.FromSeconds 10.0), "The task did not finish.")
        Assert.Equal(105, suspended.Result)
        // The suspended run went on from its await; a run that started over would count 3.
        Assert.Equal(2, invoke running.Assembly "startCount" :?> int)

    let private customMachineSource (body: string) =
        $"""
module Sample

#nowarn "57"

open System.Runtime.CompilerServices
open FSharp.Core.CompilerServices
open FSharp.Core.CompilerServices.StateMachineHelpers

let mutable calls = 0

let inline notify (machine: byref<'T> when 'T :> IAsyncStateMachine) = machine.SetStateMachine(null)
let inline step (machine: byref<'T> when 'T :> IAsyncStateMachine) = machine.MoveNext()

let run (offset: int) =
    __stateMachine<int, int>
        (MoveNextMethodImpl<_>(fun machine -> if __useResumableCode then machine.Data <- {body}))
        (SetStateMachineMethodImpl<_>(fun _ _ -> calls <- calls + 1))
        (AfterCode<_, _>(fun machine ->
            notify &machine
            step &machine
            machine.Data))

let callCount () = calls
"""

    /// With class state machines, a state machine whose SetStateMachine is not the forward of the
    /// FSharp.Core task builders stays a struct, so its own SetStateMachine still runs. An update that
    /// would give it a new field asks for a restart.
    [<Fact>]
    let ``A custom state machine stays a struct with class state machines and keeps its SetStateMachine`` () =
        requireRuntimeUpdates ()

        use running =
            startWith [ "HotReloadDeltas"; "HotReloadClassStateMachines" ] (customMachineSource "1")

        let run () =
            running.Assembly.GetType("Sample").GetMethod("run").Invoke(null, [| box 10 |]) :?> int

        let machine =
            running.Assembly.GetTypes()
            |> Array.filter typeof<System.Runtime.CompilerServices.IAsyncStateMachine>.IsAssignableFrom
            |> Array.exactlyOne

        Assert.True(machine.IsValueType, $"{machine.Name} is not a struct.")
        Assert.Equal(1, run ())
        Assert.Equal(1, invoke running.Assembly "callCount" :?> int)

        edit running (customMachineSource "2") |> expectApplied
        Assert.Equal(2, run ())
        Assert.Equal(2, invoke running.Assembly "callCount" :?> int)

        // Reading offset makes it a field of the machine, which a struct cannot take.
        match edit running (customMachineSource "offset + 2") with
        | Restart messages ->
            Assert.Contains(messages, fun message -> message.Contains("changed the shape of its compiler-generated class", StringComparison.Ordinal))
        | Applied -> failwith "Expected a restart."

        Assert.Equal(2, run ())

        edit running (customMachineSource "3") |> expectApplied
        Assert.Equal(3, run ())
        Assert.Equal(4, invoke running.Assembly "callCount" :?> int)

    let private orderedAwaits (first: string) (second: string) (separator: string) =
        $"""
module Sample

open System.Threading.Tasks

let seen = System.Collections.Generic.List<string>()
let first = TaskCompletionSource<int>()
let second = TaskCompletionSource<int>()

let compute () =
    task {{
{first}
{second}
        return System.String.Join("{separator}", seen)
    }}

let releaseFirst () = first.SetResult 1
let releaseSecond () = second.SetResult 2
"""

    let private awaitFirst = "        let! a = first.Task\n        seen.Add $\"a{a}\""
    let private awaitSecond = "        let! b = second.Task\n        seen.Add $\"b{b}\""

    /// A task numbers its resume points in the order of its awaits. If two awaits of one type
    /// traded places, a run suspended at the first would resume into the continuation of the
    /// other, with no change to the fields of the state machine to catch it.
    [<Theory>]
    [<InlineData(false)>]
    [<InlineData(true)>]
    let ``A task suspended at one of two awaits keeps its code when they trade places, and a result edit applies``
        (hotReloadDeltas: bool)
        =
        requireRuntimeUpdates ()
        use running =
            startWith [ if hotReloadDeltas then "HotReloadDeltas" ] (orderedAwaits awaitFirst awaitSecond ",")
        let suspended = invoke running.Assembly "compute" :?> Task<string>

        match edit running (orderedAwaits awaitSecond awaitFirst ",") with
        | Restart messages -> Assert.Contains(messages, fun message -> message.Contains("state machine", StringComparison.Ordinal))
        | Applied -> failwith "Expected a restart."

        edit running (orderedAwaits awaitFirst awaitSecond "+") |> expectApplied

        invoke running.Assembly "releaseFirst" |> ignore
        Assert.False(suspended.Wait(TimeSpan.FromMilliseconds 500.0), "The task finished without its second await.")
        invoke running.Assembly "releaseSecond" |> ignore
        Assert.True(suspended.Wait(TimeSpan.FromSeconds 10.0), "The task did not finish.")
        Assert.Equal("a1+b2", suspended.Result)


    let private withClassStateMachines (on: bool) (running: Running) =
        let flag = "--test:HotReloadClassStateMachines"

        let others =
            running.Options.OtherOptions
            |> Array.filter (fun option -> not (option.Equals(flag, StringComparison.Ordinal)))

        { running with
            Options =
                { running.Options with
                    OtherOptions = if on then Array.append [| flag |] others else others
                }
        }

    let private expectRestartWith (fragment: string) outcome =
        match outcome with
        | Restart messages -> Assert.Contains(messages, fun message -> message.Contains(fragment, StringComparison.Ordinal))
        | Applied -> failwith "Expected a restart."

    let private resultOf (task: Task<int>) =
        Assert.True(task.Wait(TimeSpan.FromSeconds 10.0), "The task did not finish.")
        task.Result

    let private classFlags (classStateMachines: bool) =
        [ "HotReloadDeltas"; if classStateMachines then "HotReloadClassStateMachines" ]

    /// The class state machine setting of an edit differs from the one of the running module, so each
    /// state machine that the edit compiles has the other shape.
    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``A first await compiled with the other class state machine setting needs a restart`` (classStateMachines: bool) =
        requireRuntimeUpdates ()
        use running = startWith (classFlags classStateMachines) (firstAwaitSource "        return 1")
        let other = withClassStateMachines (not classStateMachines) running
        Assert.Equal(1, resultOf (invoke running.Assembly "compute" :?> Task<int>))

        // An edit compiled without the flag has a struct state machine, which can suspend, so its new
        // await is a change of steps. An edit compiled with the flag has a class state machine, and the
        // running module has a struct, so the shape check refuses it.
        edit other (firstAwaitSource "        let! x = gate.Task\n        return x + 1") |> expectRestart
        Assert.Equal(1, resultOf (invoke running.Assembly "compute" :?> Task<int>))
        edit running (firstAwaitSource "        return 3") |> expectApplied
        Assert.Equal(3, resultOf (invoke running.Assembly "compute" :?> Task<int>))

    [<Theory>]
    [<InlineData(true)>]
    [<InlineData(false)>]
    let ``A suspended task keeps its code when an edit has the other class state machine setting, and a matched retry applies``
        (classStateMachines: bool)
        =
        requireRuntimeUpdates ()

        use running =
            startWith (classFlags classStateMachines) (firstAwaitSource "        let! x = gate.Task\n        return x + 1")

        let suspended = invoke running.Assembly "compute" :?> Task<int>
        let other = withClassStateMachines (not classStateMachines) running

        edit other (firstAwaitSource "        let! x = gate.Task\n        return x + 100")
        |> expectRestartWith "changed the shape of its compiler-generated class"

        edit other (firstAwaitSource "        do! Task.Yield()\n        let! x = gate.Task\n        return x + 100")
        |> expectRestartWith "state machine"

        Assert.False(suspended.IsCompleted)
        edit running (firstAwaitSource "        let! x = gate.Task\n        return x + 100") |> expectApplied
        invoke running.Assembly "release" |> ignore
        Assert.Equal(105, resultOf suspended)
        Assert.Equal(1, invoke running.Assembly "startCount" :?> int)

    let private backgroundTaskSource (variant: string) (body: string) =
        let compute =
            match variant with
            | "generic-context" ->
                $"""
let computeOf<'T> (value: 'T) =
    backgroundTask {{
        starts <- starts + 1
        ignore value
{body}
    }}

let compute () = computeOf "generic"
"""
            | "closure-context" ->
                $"""
let compute () =
    let count = fun () -> starts
    backgroundTask {{
        starts <- starts + 1
        ignore (count ())
{body}
    }}
"""
            | "two state machines" ->
                $"""
let compute () =
    let first = backgroundTask {{ return 0 }}
    ignore first
    backgroundTask {{
        starts <- starts + 1
{body}
    }}
"""
            | "captured value-context" ->
                $"""
let mutable seed = 7

let compute () =
    let n = seed
    backgroundTask {{
        starts <- starts + 1
{body}
    }}
"""
            | _ ->
                $"""
let compute () =
    backgroundTask {{
        starts <- starts + 1
{body}
    }}
"""

        // Under a synchronization context, backgroundTask starts its state machine with Task.Run.
        let run =
            if variant.EndsWith("context", StringComparison.Ordinal) then
                """
let run () =
    let previous = SynchronizationContext.Current
    SynchronizationContext.SetSynchronizationContext(SynchronizationContext())

    try
        compute ()
    finally
        SynchronizationContext.SetSynchronizationContext previous
"""
            else
                "\nlet run () = compute ()\n"

        $"""
module Sample

open System.Threading
open System.Threading.Tasks

let gate = TaskCompletionSource<int>()
let mutable starts = 0
{compute}
{run}
let release () = gate.SetResult 5
let startCount () = starts
"""

    /// backgroundTask constructs its class state machine in the method and, under a synchronization
    /// context, hands it to a closure that Task.Run starts. That closure names the state machine but
    /// does not construct it, so the state machine still takes the fields of its first await.
    [<Theory>]
    [<InlineData("direct")>]
    [<InlineData("generic-context")>]
    [<InlineData("closure-context")>]
    let ``A backgroundTask without awaits takes its first await with class state machines, also when Task.Run starts it``
        (variant: string)
        =
        requireRuntimeUpdates ()

        use running =
            startWith [ "HotReloadDeltas"; "HotReloadClassStateMachines" ] (backgroundTaskSource variant "        return 1")

        let run () = invoke running.Assembly "run" :?> Task<int>
        Assert.Equal(1, resultOf (run ()))

        edit running (backgroundTaskSource variant "        let! x = gate.Task\n        return x + 1")
        |> expectApplied

        let suspended = run ()
        Assert.False(suspended.Wait(TimeSpan.FromMilliseconds 300.0), "The task finished without its await.")

        edit running (backgroundTaskSource variant "        do! Task.Yield()\n        let! x = gate.Task\n        return x + 100")
        |> expectRestartWith "state machine"

        edit running (backgroundTaskSource variant "        let! x = gate.Task\n        return x + 100")
        |> expectApplied

        invoke running.Assembly "release" |> ignore
        Assert.Equal(105, resultOf suspended)
        Assert.Equal(2, invoke running.Assembly "startCount" :?> int)

    /// A closure that Task.Run starts can start a state machine that the method constructed before the
    /// update, so a new captured value, which only the method sets, would read as its default. A method
    /// with two state machines has no single state map to give the new resume points.
    [<Theory>]
    [<InlineData("captured value-context", "the code that creates their instances changed")>]
    [<InlineData("two state machines", "changed the shape of its compiler-generated class")>]
    let ``A backgroundTask first await needs a restart when its state machine cannot be told apart, and the running code stays``
        (variant: string)
        (reason: string)
        =
        requireRuntimeUpdates ()

        use running =
            startWith [ "HotReloadDeltas"; "HotReloadClassStateMachines" ] (backgroundTaskSource variant "        return 1")

        let run () = invoke running.Assembly "run" :?> Task<int>
        Assert.Equal(1, resultOf (run ()))

        let firstAwait =
            if variant = "two state machines" then
                "        let! x = Task.FromResult 5\n        return x + 1"
            else
                "        let! x = Task.FromResult 5\n        return x + n"

        edit running (backgroundTaskSource variant firstAwait) |> expectRestartWith reason
        Assert.Equal(1, resultOf (run ()))
        edit running (backgroundTaskSource variant "        return 2") |> expectApplied
        Assert.Equal(2, resultOf (run ()))

    let private twoAwaitSource (steps: string) =
        $"""
module Sample

open System.Threading.Tasks

let first = TaskCompletionSource<int>()
let second = TaskCompletionSource<int>()
let mutable runs = 0

let compute () =
    task {{
        runs <- runs + 1
{steps}
    }}

let releaseFirst () = first.SetResult 1
let releaseSecond () = second.SetResult 2
let runCount () = runs
"""

    let private twoAwaits = "        let! a = first.Task\n        let! b = second.Task\n"
    let private doubledAwaits = "        let! a = first.Task\n        let doubled = a * 2\n        let! b = second.Task\n"

    /// A run that waits at an await already ran the code before it. A new field that the edited code
    /// sets before that await, or reads after it, would read as its default when the run resumes, and the
    /// same edit can be safe for a run that waits elsewhere. So an edit that gives a task that can
    /// suspend a new field asks for a restart, and an edit without one applies.
    [<Theory>]
    [<InlineData(false, "        let offset = runs * 1000\n        let! a = first.Task\n        let! b = second.Task\n        return a + b + offset", 30)>]
    [<InlineData(true, "        let! a = first.Task\n        let doubled = int64 a * 2L\n        let! b = second.Task\n        return int doubled + b", 40)>]
    let ``An edit that gives a suspended task a new field needs a restart, and an edit without one applies``
        (waitsAtSecond: bool)
        (refusedSteps: string)
        (expected: int)
        =
        requireRuntimeUpdates ()
        // The run that waits at the second await already set doubled, which the refused edit moves to a
        // new field of another type.
        let awaits = if waitsAtSecond then doubledAwaits else twoAwaits
        let result = if waitsAtSecond then "doubled + b" else "a + b"

        use running =
            startWith [ "HotReloadDeltas"; "HotReloadClassStateMachines" ] (twoAwaitSource (awaits + $"        return {result}"))

        let suspended = invoke running.Assembly "compute" :?> Task<int>

        if waitsAtSecond then
            invoke running.Assembly "releaseFirst" |> ignore
            Assert.False(suspended.Wait(TimeSpan.FromMilliseconds 300.0), "The task finished without its second await.")

        edit running (twoAwaitSource refusedSteps)
        |> expectRestartWith "changed the shape of its compiler-generated class"

        edit running (twoAwaitSource (awaits + $"        return ({result}) * 10")) |> expectApplied

        if not waitsAtSecond then
            invoke running.Assembly "releaseFirst" |> ignore

        invoke running.Assembly "releaseSecond" |> ignore
        Assert.Equal(expected, resultOf suspended)
        Assert.Equal(1, invoke running.Assembly "runCount" :?> int)
