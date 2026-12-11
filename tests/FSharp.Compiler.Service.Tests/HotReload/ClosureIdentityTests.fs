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
    let private projectOptionsWith (hotReloadDeltas: bool) (extraOptions: string list) (checker: FSharpChecker) (source: string) =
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
                            if hotReloadDeltas then
                                "--test:HotReloadDeltas"
                            $"""-o:{Path.Combine(directory, name + ".dll")}"""
                        |]
                        [| yield! extraOptions; yield! options.OtherOptions |]
            }

        options, sourcePath

    let private projectOptions = projectOptionsWith true []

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

    let private startWithOptions (hotReloadDeltas: bool) (extraOptions: string list) (source: string) =
        let checker = createChecker ()
        let options, sourcePath = projectOptionsWith hotReloadDeltas extraOptions checker source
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

    let private startWith hotReloadDeltas = startWithOptions hotReloadDeltas []

    let private start = startWith true

    /// Builds the edited source and asks the session for its delta.
    let private emitDelta (running: Running) (source: string) =
        File.WriteAllText(running.SourcePath, source)

        running.Checker.NotifyFileChanged(running.SourcePath, running.Options)
        |> Async.RunSynchronouslyImmediate

        compile running.Checker running.Options
        running.Session.EmitDelta(snapshot running.Options) |> Async.RunSynchronouslyImmediate

    /// Builds the edited source and applies its delta to the running assembly.
    let private edit (running: Running) (source: string) =
        match emitDelta running source with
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

    /// A build with hot reload names and one without name their closures differently, so neither
    /// generation can prove the closures of the other.
    [<Fact>]
    let ``Turning on hot reload names asks for a restart, and a retry without them applies`` () =
        requireRuntimeUpdates ()
        use running = startWith false (handlersSource onSeparateLines (handler "A" "x + 1") (handler "B" "x * 10"))
        invoke running.Assembly "register" |> ignore
        let source = handlersSource onSeparateLines (handler "A" "x + 2") (handler "B" "x * 10")

        let named =
            { running with
                Options =
                    { running.Options with
                        OtherOptions = Array.append [| "--test:HotReloadDeltas" |] running.Options.OtherOptions
                    }
            }

        match edit named source with
        | Restart messages -> Assert.Contains(messages, fun message -> message.Contains("--test:HotReloadDeltas", StringComparison.Ordinal))
        | Applied -> failwith "Expected a restart."

        Assert.Equal("6,50", runHandlers running.Assembly)
        edit running source |> expectApplied
        Assert.Equal("7,50", runHandlers running.Assembly)

    /// The lambda of g returns 40 plus the step, and the lambda of t 140 plus it.
    let private keptLambda (name: string) (step: int) =
        let offset = if name = "t" then 100 else 0
        $"(fun (v: int) -> v + k + {offset + step})"

    /// The source of f, which binds each of the names to its lambda through List.head, so no
    /// receiver names a lambda, and returns the closures of the kept names.
    let private keptSource (step: int) (names: string list) (kept: string list) =
        let bindings =
            names
            |> List.map (fun name -> $"    let {name} = List.head [ {keptLambda name step} ]")
            |> String.concat "\n"

        let returned = kept |> List.filter (fun name -> List.contains name names) |> String.concat "; "

        $"""
module Sample

let f (k: int) =
{bindings}
    [| {returned} |]

let mutable kept: (int -> int)[] = [||]

let keep () = kept <- f 0

let run () = kept |> Array.map (fun c -> string (c 40)) |> String.concat ","
"""

    let private startKept source =
        let running = start source
        invoke running.Assembly "keep" |> ignore
        running

    /// A list element has a positional receiver, but each binding holds one lambda and names it. So
    /// an edit of both lambdas applies, and so does an edit that removes t: its class and the closures
    /// of it stay. When t comes back at its receiver and in the place of its class, it takes the
    /// class back, and the closures that exist run its new code. A t that comes back before g would
    /// give the class of g the code of t, so that edit asks for a restart.
    [<Fact>]
    let ``Lambdas of named bindings take body edits, and a removed lambda takes back its class`` () =
        requireRuntimeUpdates ()
        let both = [ "g"; "t" ]
        use running = startKept (keptSource 1 both both)
        Assert.Equal("41,141", runHandlers running.Assembly)

        edit running (keptSource 2 both both) |> expectApplied
        Assert.Equal("42,142", runHandlers running.Assembly)

        edit running (keptSource 3 [ "g" ] both) |> expectApplied
        Assert.Equal("43,142", runHandlers running.Assembly)

        edit running (keptSource 4 [ "t"; "g" ] both) |> expectRestart
        Assert.Equal("43,142", runHandlers running.Assembly)

        edit running (keptSource 5 both both) |> expectApplied
        Assert.Equal("45,145", runHandlers running.Assembly)

    /// The update of a body edit has the right code, but the host does not apply it. The session
    /// then compares the next edit with the code that runs.
    [<Fact>]
    let ``A discarded edit of lambdas leaves their closures as they were, and the next edit applies`` () =
        requireRuntimeUpdates ()
        let both = [ "g"; "t" ]
        use running = startKept (keptSource 1 both both)

        match emitDelta running (keptSource 2 both both) with
        | Ok _ -> running.Session.Discard()
        | Error error -> failwith $"Expected an update, got %A{error}"

        Assert.Equal("41,141", runHandlers running.Assembly)
        edit running (keptSource 3 both both) |> expectApplied
        Assert.Equal("43,143", runHandlers running.Assembly)

    let private pairSource (lambdas: string) (constant: int) =
        $"""
module Sample

let f (k: int) =
    let pair = [ {lambdas} ]
    pair

let mutable kept: (int -> int) list = []

let keep () = kept <- f 0

let run () = (kept |> List.map (fun c -> string (c 40)) |> String.concat ",") + "," + string {constant}
"""

    /// Two lambdas of one shape in one binding: nothing tells which of them a changed lambda
    /// continues, when both change, when one goes and the other changes, or when they trade places.
    /// Each such edit asks for a restart and leaves the closures as they were. An edit that leaves
    /// both lambdas as they are applies.
    [<Fact>]
    let ``Lambdas that one binding holds ask for a restart when they change`` () =
        requireRuntimeUpdates ()
        let lambdas (first, firstStep) (second, secondStep) =
            $"{keptLambda first firstStep}; {keptLambda second secondStep}"

        use running = startKept (pairSource (lambdas ("g", 1) ("t", 1)) 0)
        Assert.Equal("41,141,0", runHandlers running.Assembly)

        for edited in [ lambdas ("g", 2) ("t", 2); keptLambda "g" 2; lambdas ("t", 1) ("g", 1) ] do
            edit running (pairSource edited 0) |> expectRestart
            Assert.Equal("41,141,0", runHandlers running.Assembly)

        edit running (pairSource (lambdas ("g", 1) ("t", 1)) 1) |> expectApplied
        Assert.Equal("41,141,1", runHandlers running.Assembly)

    let private insertionSource (step: int) (inserted: bool) =
        let h0 =
            if inserted then
                "    let h0 = fun (v: int) -> v * k + 1\n    ignore h0\n"
            else
                ""

        $"""
module Sample

let f (k: int) =
{h0}    let g = fun (v: int) -> v + k + {step}
    [| g |]

let mutable kept: (int -> int)[] = [||]

let keep () = kept <- f 0

let run () = kept |> Array.map (fun c -> string (c 40)) |> String.concat ","
"""

    /// Closure classes take the names of their positions. A lambda inserted before g takes the
    /// class of g, and the binding proves that the closures of g would run its code, so the edit
    /// asks for a restart. A later edit that keeps g in its place applies.
    [<Fact>]
    let ``A lambda inserted before a kept lambda asks for a restart, and an edit without it applies`` () =
        requireRuntimeUpdates ()
        use running = startKept (insertionSource 1 false)
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (insertionSource 2 true) |> expectRestart
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (insertionSource 3 false) |> expectApplied
        Assert.Equal("43", runHandlers running.Assembly)

    /// The source of f with the outer bindings in the given order, each with the inner name of its
    /// lambda, or with no lambda for an empty name. The form puts the lambda under the inner name:
    /// directly, through List.head, or through a call with the inner name as its other argument.
    let private scopedSource (form: string) (step: int) (bindings: (string * string) list) =
        let binding (outer: string, inner: string) =
            let constant = if outer = "t" then 100 + step else step
            let lambda = $"(fun (v: int) -> k + v + {constant})"

            match inner, form with
            | "", _ -> $"    let {outer} : (int -> int)[] = [||]"
            | _, "direct" -> $"    let {outer} =\n        let {inner} = {lambda}\n        [| {inner} |]"
            | _, "call" -> $"    let {outer} =\n        let {inner} = 0\n        let h = pick {inner} {lambda}\n        [| h |]"
            | _ -> $"    let {outer} =\n        let {inner} = List.head [ {lambda} ]\n        [| {inner} |]"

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

    /// The closures that exist and the ones that f makes after the update, in that order.
    let private keptAndFresh (running: Running) =
        let existing = runHandlers running.Assembly
        invoke running.Assembly "keep" |> ignore
        existing, runHandlers running.Assembly

    /// g and t trade places, and each takes the inner name of the other. The closure of each keeps
    /// its position and its inner name, but not its outer binding, so nothing proves which lambda
    /// its class continues. The edit asks for a restart and the closures keep their code. An edit of
    /// both lambdas under their own bindings applies, to the closures that exist and to new ones.
    [<Theory>]
    [<InlineData("head")>]
    [<InlineData("direct")>]
    [<InlineData("call")>]
    let ``Lambdas whose inner names trade outer bindings ask for a restart`` (form: string) =
        requireRuntimeUpdates ()
        use running = startKept (scopedSource form 1 [ "g", "item"; "t", "entry" ])
        Assert.Equal("41,141", runHandlers running.Assembly)

        edit running (scopedSource form 2 [ "t", "item"; "g", "entry" ]) |> expectRestart
        Assert.Equal("41,141", runHandlers running.Assembly)

        edit running (scopedSource form 3 [ "g", "item"; "t", "entry" ]) |> expectApplied
        Assert.Equal(("43,143", "43,143"), keptAndFresh running)

    /// The lambda of g moves to t under the same inner name, at the same position. The closures of
    /// g would run the code of t, so the edit asks for a restart. After an edit that removes the
    /// lambda, its class keeps the closures of g, and a lambda of t does not take it back.
    [<Theory>]
    [<InlineData("head")>]
    [<InlineData("direct")>]
    [<InlineData("call")>]
    let ``A lambda whose inner name moves to another outer binding asks for a restart`` (form: string) =
        requireRuntimeUpdates ()
        use running = startKept (scopedSource form 1 [ "g", "item"; "t", "" ])
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (scopedSource form 2 [ "g", ""; "t", "item" ]) |> expectRestart
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (scopedSource form 3 [ "g", ""; "t", "" ]) |> expectApplied
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (scopedSource form 4 [ "g", ""; "t", "item" ]) |> expectRestart
        Assert.Equal("41", runHandlers running.Assembly)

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

    /// A member ahead of the handlers, with both of its closures or only the first, and a value
    /// that register sets, so an edit can change the code of register itself.
    let private early (withFilter: bool) =
        let filter =
            if withFilter then
                " |> List.filter (fun x -> x > 2)"
            else
                ""

        $"let early () = [ 1; 2 ] |> List.map (fun x -> x + 1){filter}\n\nlet mutable registrations = 0"

    let private typeDefRows (path: string) =
        use pe = new PEReader(File.OpenRead path)
        let reader = pe.GetMetadataReader()

        [
            for handle in reader.TypeDefinitions do
                reader.GetString(reader.GetTypeDefinition(handle).Name), MetadataTokens.GetRowNumber handle
        ]
        |> Map.ofList

    /// The session proves each class by the fresh and running TypeDef rows of its full name. An
    /// edit that removes a closure ahead of the handlers shifts their fresh rows. Each edit also
    /// changes register, which creates the closures, so the emitter needs the proof. The instances
    /// made before each update run its code.
    [<Fact>]
    let ``Closures keep their instances across generations that shift their rows`` () =
        requireRuntimeUpdates ()

        let generation0 =
            registrySource
                (early true)
                "    registrations <- 1\n    handlers[\"A\"] <- (fun (x: int) -> x + 1)\n    handlers[\"B\"] <- (fun (x: int) -> x * 10)"

        let registry a b c (count: int) =
            registrySource
                (early false)
                $"    registrations <- {count}\n    handlers[\"{a}\"] <- (fun (x: int) -> x + 2)\n    handlers[\"{b}\"] <- (fun (x: int) -> {c})"

        use running = startHandlers generation0
        Assert.Equal("A=6,B=50", runHandlers running.Assembly)
        let runningRows = typeDefRows (outputPath running.Options)

        edit running (registry "A" "B" "x * 10" 2) |> expectApplied
        let freshRows = typeDefRows (outputPath running.Options)
        let first = "register@hotreload#g0_o0"
        Assert.NotEqual(runningRows[first], freshRows[first])
        Assert.Equal("A=7,B=50", runHandlers running.Assembly)

        edit running (registry "B" "A" "x * 100" 3) |> expectRestart
        Assert.Equal("A=7,B=50", runHandlers running.Assembly)

        let generation2 = registry "A" "B" "x * 100" 3
        edit running generation2 |> expectApplied
        Assert.Equal("A=7,B=500", runHandlers running.Assembly)
        expectFullBuild running generation2

    let private declaredSource (value: int) (radius: int) =
        $"""
module Sample

type ``Customer@hotreload#g0_o0``() =
    member _.Value = {value}

module Inner =
    type ``Order@hotreload#guide``() =
        member _.Value = {value}

type Shape =
    | ``Circle@hotreload#g0_o0`` of int
    | Square

let make () =
    ``Customer@hotreload#g0_o0``(), Inner.``Order@hotreload#guide``(), ``Circle@hotreload#g0_o0`` {radius}

let mutable kept = make ()

let keep () = kept <- make ()

let run () =
    let customer, order, shape = kept

    let radius =
        match shape with
        | ``Circle@hotreload#g0_o0`` radius -> radius
        | Square -> 0

    string (customer.Value + order.Value) + "," + string radius
"""

    /// The source can name a type, a type in a nested module and a union case like a closure class.
    /// They are not closures, so an edit of the code that creates them applies, and so does an edit
    /// of their members with that code, to the instances that exist.
    [<Theory>]
    [<InlineData(false)>]
    [<InlineData(true)>]
    let ``Types that the source names like closures take edits like other types`` (hotReloadDeltas: bool) =
        requireRuntimeUpdates ()
        use running = startWith hotReloadDeltas (declaredSource 10 1)
        let run () = invoke running.Assembly "run" :?> string

        let keepAndRun () =
            invoke running.Assembly "keep" |> ignore
            run ()

        Assert.Equal("20,1", run ())
        edit running (declaredSource 10 2) |> expectApplied
        Assert.Equal("20,1", run ())
        Assert.Equal("20,2", keepAndRun ())
        edit running (declaredSource 20 3) |> expectApplied
        Assert.Equal("40,2", run ())
        Assert.Equal("40,3", keepAndRun ())

    let private membersSource (inNamespace: bool) (step: int) =
        let header, moduleHeader, indent =
            if inNamespace then
                "namespace global", "module Sample =\n", "    "
            else
                "module Sample", "", ""

        let moduleLines =
            [
                "let mutable kept = Unchecked.defaultof<(int -> int) * System.Func<int, int> * (int -> int)>"
                "let keep () = kept <- (Customer().Make 0, Customer().MakeFunc 0, (new Writer()).Make 0)"
                "let run () ="
                "    let make, makeFunc, write = kept"
                "    string (make 40) + \",\" + string (makeFunc.Invoke 40) + \",\" + string (write 40)"
            ]
            |> List.map (fun line -> indent + line)
            |> String.concat "\n"

        $"""
{header}

type Customer() =
    member _.Make(k: int) = fun (v: int) -> v + k + {step}
    member _.MakeFunc(k: int) = System.Func<int, int>(fun v -> v + k + {step})

type Writer() =
    inherit System.IO.StringWriter()
    member this.Make(k: int) = fun (v: int) -> v + k + {step} + this.CoreNewLine.Length - this.CoreNewLine.Length

{moduleHeader}{moduleLines}
"""

    /// IlxGen nests the closures of a member in the module, or in the startup class of the file for
    /// a type of a namespace, under --realsig-, unless the body reads a protected field. Under
    /// --realsig+ they nest in the member's type. The session names them where they nest, so a
    /// lambda edit reaches the closures and the delegate that the members made before it.
    [<Theory>]
    [<InlineData("--realsig-", false)>]
    [<InlineData("--realsig-", true)>]
    [<InlineData("--realsig+", false)>]
    [<InlineData("--realsig+", true)>]
    let ``A lambda edit in class members reaches the closures and delegates that exist`` (realsig: string, inNamespace: bool) =
        requireRuntimeUpdates ()
        use running = startWithOptions true [ realsig ] (membersSource inNamespace 1)
        invoke running.Assembly "keep" |> ignore
        Assert.Equal("41,41,41", runHandlers running.Assembly)

        edit running (membersSource inNamespace 2) |> expectApplied

        Assert.Equal("42,42,42", runHandlers running.Assembly)

    let private shadowedSource (step: int) =
        $"""
module Sample

type ``f@hotreload#g0_o0``() =
    member _.Value = 0

let f (k: int) = id (fun (v: int) -> v + k + {step})

let mutable kept = Unchecked.defaultof<int -> int>

let keep () = kept <- f 0

let run () = string (kept 40)
"""

    /// The type f@hotreload#g0_o0 has the occurrence name of the closure of f, so f keeps a replay
    /// name. The source compiles, as it does without the flag, and an edit of the lambda reaches the
    /// closure that exists.
    [<Theory>]
    [<InlineData("--realsig-")>]
    [<InlineData("--realsig+")>]
    let ``A type with the occurrence name of a closure leaves the closure on a replay name`` (realsig: string) =
        requireRuntimeUpdates ()
        use running = startWithOptions true [ realsig; "--nowarn:1104" ] (shadowedSource 1)
        invoke running.Assembly "keep" |> ignore
        Assert.Equal("41", runHandlers running.Assembly)

        edit running (shadowedSource 2) |> expectApplied

        Assert.Equal("42", runHandlers running.Assembly)

    let private replayNamedSource (step: int) =
        $"""
module Sample

type ``Make@hotreload``() =
    member _.Value = 7

[<CompiledName("Make@hotreload-1")>]
type Taken() =
    member _.Value = 8

type Customer() =
    member _.Make(k: int) = System.Func<int, int>(fun v -> v + k + {step})

module Elsewhere =
    let Make (k: int) = System.Func<int, int>(fun v -> v - k - {step})

let mutable kept = Unchecked.defaultof<System.Func<int, int> * System.Func<int, int>>

let keep () = kept <- (Customer().Make 0, Elsewhere.Make 0)

let run () =
    let make, elsewhere = kept
    let types = ``Make@hotreload``().Value + Taken().Value
    string (make.Invoke 40) + "," + string (elsewhere.Invoke 40) + "," + string types
"""

    /// The class of a delegate takes a replay name. Under --realsig- the class of Customer.Make nests
    /// in Sample, where the source declares the first two replay names of Make, so it takes the third.
    /// Edits reach the delegates that exist, and the last edit compiles to the names of the baseline.
    [<Theory>]
    [<InlineData("--realsig-")>]
    [<InlineData("--realsig+")>]
    let ``A delegate class skips the replay names of declared types, edit after edit`` (realsig: string) =
        requireRuntimeUpdates ()
        use running = startWithOptions true [ realsig; "--nowarn:1104" ] (replayNamedSource 1)
        let namesBefore = closureTypeNames (outputPath running.Options)
        invoke running.Assembly "keep" |> ignore
        Assert.Equal("41,39,15", runHandlers running.Assembly)

        edit running (replayNamedSource 2) |> expectApplied
        Assert.Equal("42,38,15", runHandlers running.Assembly)
        edit running (replayNamedSource 3) |> expectApplied
        Assert.Equal("43,37,15", runHandlers running.Assembly)

        Assert.Equal<string list>(namesBefore, closureTypeNames (outputPath running.Options))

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
        use running = startWith hotReloadDeltas (orderedAwaits awaitFirst awaitSecond ",")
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
