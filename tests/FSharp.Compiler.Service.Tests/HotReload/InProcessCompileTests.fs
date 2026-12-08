#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open System
open System.IO
open System.Reflection
open System.Reflection.Metadata
open Xunit

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.CompilerGeneratedNameMapState
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.HotReload.InProcessCompile
open FSharp.Test
open FSharp.Test.Utilities

open FSharp.Compiler.Service.Tests.HotReload.HotReloadTestProjects

/// Tests of the compile that writes a hot reload project's output from the results of its check.
module InProcessCompileTests =

    let private withProjectDir name (test: string -> unit) =
        let projectDir = Path.Combine(Path.GetTempPath(), name, Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory projectDir |> ignore

        try
            test projectDir
        finally
            try
                Directory.Delete(projectDir, true)
            with :? IOException | :? UnauthorizedAccessException ->
                ()

    /// Code that gives code generation closures, generated names, a state machine and an inline function.
    let private librarySource (offset: int) =
        $"""module Library

type Shape =
    | Circle of radius: float
    | Square of side: float

let inline twice (x: int) = x + x

let area shape =
    match shape with
    | Circle radius -> System.Math.PI * radius * radius
    | Square side -> side * side

let scaled (factor: int) (values: int list) =
    values |> List.map (fun value -> twice value * factor + {offset})

let firstPositive (values: int list) =
    values |> List.tryFind (fun value -> value > {offset})

let sumAsync (values: int list) =
    async {{
        let mutable total = 0
        for value in values do
            do! Async.Sleep 0
            total <- total + value + {offset}
        return total
    }}

let point = {{| X = {offset}; Y = 2 |}}
"""

    /// fsc compiles with project rules, so an in-process compile needs a check with them too.
    let private projectOptions extraOptions checker fsPath dllPath source =
        { prepareProjectOptions OutputSwitch.Long extraOptions checker fsPath dllPath source with
            UseScriptResolutionRules = false
        }

    let private outputs (dllPath: string) (extraOptions: string list) =
        [
            dllPath
            Path.ChangeExtension(dllPath, ".pdb")
            for option in extraOptions do
                if option.StartsWith("--refout:", StringComparison.Ordinal) then
                    option.Substring "--refout:".Length
        ]

    let private readOutputs paths =
        paths |> List.map (fun path -> path, File.ReadAllBytes path)

    let private deleteOutputs paths =
        for path in paths do
            File.Delete path

    let private check (checker: FSharpChecker) (options: FSharpProjectOptions) =
        let results = checker.ParseAndCheckProject options |> Async.RunSynchronouslyImmediate

        let errors =
            results.Diagnostics
            |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)

        Assert.Empty(errors)
        results

    let private assertSameBytes (expected: (string * byte[]) list) (actual: (string * byte[]) list) =
        for (path, expectedBytes), (_, actualBytes) in List.zip expected actual do
            Assert.True(expectedBytes.AsSpan().SequenceEqual(ReadOnlySpan actualBytes), $"{Path.GetFileName path} differs from the fsc output")

    [<Theory>]
    [<InlineData("")>]
    [<InlineData("--test:HotReloadDeltas")>]
    [<InlineData("--always-inline+")>]
    [<InlineData("--refout")>]
    [<InlineData("--optimize+")>]
    let ``An in-process compile writes the bytes that fsc writes, also after an edit`` (option: string) =
        withProjectDir "fcs-hotreload-inprocess-parity" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")

            // The signature data holds the include folder. fsc takes the working folder and the checker the
            // project folder, the same folder when MSBuild runs fsc, so the map gives them one name here.
            let pathMap = $"--pathmap:{projectDir}=/src,{Directory.GetCurrentDirectory()}=/src"

            let extraOptions =
                pathMap
                :: match option with
                   | "" -> []
                   | "--refout" -> [ $"""--refout:{Path.Combine(projectDir, "ref", "Library.dll")}""" ]
                   | option -> [ option ]

            let checker = createChecker ()
            let paths = outputs dllPath extraOptions

            // The second generation checks with the TcGlobals of the first one, as an edit loop does.
            for offset in [ 1; 2 ] do
                let source = librarySource offset
                File.WriteAllText(fsPath, source)
                let options = projectOptions extraOptions checker fsPath dllPath source

                compileProject checker options
                let expected = readOutputs paths
                deleteOutputs paths

                let results = check checker options

                match compile results [ fsPath ] dllPath with
                | InProcessCompileResult.Written -> ()
                | other -> failwithf "The in-process compile failed: %A" other

                assertSameBytes expected (readOutputs paths))

    [<Fact>]
    let ``Parallel in-process compiles of projects that share TcGlobals each write the fsc bytes`` () =
        withProjectDir "fcs-hotreload-inprocess-parallel" (fun root ->
            let checker = createChecker ()
            let projectDirs = [ for index in 1..2 -> Path.Combine(root, $"Project{index}") ]

            // One map for both projects, since the checker gives a project with another map its own TcGlobals.
            let pathMap =
                [ for dir in Directory.GetCurrentDirectory() :: projectDirs -> $"{dir}=/src" ]
                |> String.concat ","

            let projects =
                [
                    for index in 1..2 ->
                        let projectDir = projectDirs[index - 1]
                        Directory.CreateDirectory projectDir |> ignore
                        let fsPath = Path.Combine(projectDir, "Library.fs")
                        let dllPath = Path.Combine(projectDir, $"Library{index}.dll")
                        let source = librarySource index
                        File.WriteAllText(fsPath, source)

                        let extraOptions = [ $"--pathmap:{pathMap}"; "--test:HotReloadDeltas" ]

                        let options = projectOptions extraOptions checker fsPath dllPath source
                        compileProject checker options
                        let paths = outputs dllPath []
                        let expected = readOutputs paths
                        struct (fsPath, dllPath, paths, expected, check checker options)
                ]

            let tcGlobals =
                projects
                |> List.map (fun struct (_, _, _, _, results) -> results.CompilationData.Value.TcGlobals)

            // Code generation of both projects uses one CompilerGlobalState.
            Assert.Same(tcGlobals[0], tcGlobals[1])

            for _ in 1..4 do
                let results =
                    projects
                    |> List.map (fun struct (fsPath, dllPath, _, _, results) ->
                        Async.StartAsTask(async { return compile results [ fsPath ] dllPath }))
                    |> List.map _.Result

                Assert.All(results, fun result -> Assert.Equal(InProcessCompileResult.Written, result))

                for struct (_, _, paths, expected, _) in projects do
                    assertSameBytes expected (readOutputs paths))

    [<Theory>]
    [<InlineData("")>]
    [<InlineData("--test:HotReloadDeltas")>]
    [<InlineData("--optimize+")>]
    let ``A second in-process compile of the same check writes the fsc bytes again`` (option: string) =
        withProjectDir "fcs-hotreload-inprocess-twice" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()

            let extraOptions =
                [
                    $"--pathmap:{projectDir}=/src,{Directory.GetCurrentDirectory()}=/src"
                    if option <> "" then
                        option
                ]

            let options = projectOptions extraOptions checker fsPath dllPath source
            compileProject checker options
            let paths = outputs dllPath []
            let expected = readOutputs paths
            let results = check checker options

            for _ in 1..2 do
                Assert.Equal(InProcessCompileResult.Written, compile results [ fsPath ] dllPath)
                assertSameBytes expected (readOutputs paths))

    [<Fact>]
    let ``An in-process compile reports the code generation errors that fsc reports and keeps the output`` () =
        withProjectDir "fcs-hotreload-inprocess-errors" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let checker = createChecker ()

            let compileWith (recursion: string) =
                let source =
                    $"module Library\n[<TailCall>]\nlet rec f (n: int) : int = if n = 0 then 0 else {recursion}\n"

                File.WriteAllText(fsPath, source)
                projectOptions [ "--warnaserror+:3569" ] checker fsPath dllPath source

            let accepted = compileWith "f (n - 1)"
            compileProject checker accepted
            let committed = readOutputs (outputs dllPath [])

            let rejected = compileWith "1 + f (n - 1)"

            let fscErrors, _ =
                checker.Compile(Array.concat [ [| "fsc.exe" |]; rejected.OtherOptions; rejected.SourceFiles ])
                |> Async.RunSynchronouslyImmediate

            let errorNumbers (diagnostics: FSharpDiagnostic[]) =
                diagnostics
                |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)
                |> Array.map _.ErrorNumber
                |> Array.distinct
                |> List.ofArray

            Assert.Equal<int list>([ 3569 ], errorNumbers fscErrors)

            match compile (check checker rejected) [ fsPath ] dllPath with
            | InProcessCompileResult.Failed diagnostics -> Assert.Equal<int list>(errorNumbers fscErrors, errorNumbers diagnostics)
            | other -> failwithf "Expected the errors of fsc, got %A" other

            assertSameBytes committed (readOutputs (outputs dllPath [])))

    [<Fact>]
    let ``A hot reload compile in process leaves no generated-name map for later checks`` () =
        withProjectDir "fcs-hotreload-inprocess-names" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()

            let options =
                projectOptions [ "--test:HotReloadDeltas" ] checker fsPath dllPath source

            let results = check checker options
            Assert.Equal(InProcessCompileResult.Written, compile results [ fsPath ] dllPath)

            let compilerGlobalState =
                results.CompilationData.Value.TcGlobals.CompilerGlobalState.Value

            Assert.True((tryGetCompilerGeneratedNameMap (compilerGlobalState :> obj)).IsNone))

    [<Fact>]
    let ``An in-process compile that stops before code generation leaves the output to the build`` () =
        withProjectDir "fcs-hotreload-inprocess-stopped" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()
            let options = projectOptions [] checker fsPath dllPath source
            compileProject checker options
            let built = readOutputs (outputs dllPath [])

            // A check-only configuration makes fsc stop without errors before it writes anything.
            let checkOnly = { options with OtherOptions = Array.append options.OtherOptions [| "--typecheckonly" |] }

            match compile (check checker checkOnly) [ fsPath ] dllPath with
            | InProcessCompileResult.NotWritten _ -> ()
            | other -> failwithf "Expected a compile that does not write, got %A" other

            assertSameBytes built (readOutputs (outputs dllPath [])))

    [<Fact>]
    let ``An in-process compile leaves a project checked with script rules to the build`` () =
        withProjectDir "fcs-hotreload-inprocess-script" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()
            let options = prepareProjectOptions OutputSwitch.Long [] checker fsPath dllPath source
            Assert.True(options.UseScriptResolutionRules)

            match compile (check checker options) [ fsPath ] dllPath with
            | InProcessCompileResult.NotWritten _ -> ()
            | other -> failwithf "Expected a compile that does not write, got %A" other

            Assert.False(File.Exists dllPath))

/// Hot reload sessions that write each edit's output in process. The opt-in is a process-wide
/// environment variable, so these tests share the collection of the other session tests.
[<Collection(nameof NotThreadSafeResourceCollection)>]
module InProcessCompileSessionTests =

    type private Project =
        {
            Checker: FSharpChecker
            Options: FSharpProjectOptions
            SourcePath: string
            OutputPath: string
            Session: FSharpHotReloadSession
        }

        interface IDisposable with
            member this.Dispose() = (this.Session :> IDisposable).Dispose()

    let private withProjectDir name (test: string -> unit) =
        let projectDir = Path.Combine(Path.GetTempPath(), name, Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory projectDir |> ignore

        try
            test projectDir
        finally
            try
                Directory.Delete(projectDir, true)
            with :? IOException | :? UnauthorizedAccessException ->
                ()

    let private withInProcessCompile (action: unit -> 'T) =
        Environment.SetEnvironmentVariable(EnvironmentVariable, "1")

        try
            action ()
        finally
            Environment.SetEnvironmentVariable(EnvironmentVariable, null)

    /// The capabilities that this runtime reports, as a host passes them to the session.
    let private runtimeCapabilities () =
        let capabilities =
            typeof<MetadataUpdater>
                .GetMethod("GetCapabilities", BindingFlags.NonPublic ||| BindingFlags.Static)
                .Invoke(null, [||])
            :?> string

        capabilities.Split(' ', StringSplitOptions.RemoveEmptyEntries)

    let private librarySource (generation: int) =
        $"""module Library

let message () = "generation {generation}"

let scaled (values: int list) =
    values |> List.map (fun value -> value * {generation + 1})

let total () = scaled [ 1; 2; 3 ] |> List.sum
"""

    let private snapshot options =
        FSharpProjectSnapshot.FromOptions(options, DocumentSource.FileSystem)
        |> Async.RunSynchronouslyImmediate

    /// Builds generation 0 of the library with fsc and starts a session from that build. Library.fs,
    /// the file that the tests edit, comes after earlierFiles.
    let private startProject
        scriptRules
        (checker: FSharpChecker)
        projectDir
        (assemblyName: string)
        extraOptions
        (earlierFiles: (string * string) list)
        (source: string)
        =
        Directory.CreateDirectory projectDir |> ignore
        let sourcePath = Path.Combine(projectDir, "Library.fs")
        let outputPath = Path.Combine(projectDir, $"{assemblyName}.dll")
        File.WriteAllText(sourcePath, source)

        let earlierPaths =
            [|
                for fileName, earlierSource in earlierFiles ->
                    let path = Path.Combine(projectDir, fileName)
                    File.WriteAllText(path, earlierSource)
                    path
            |]

        let options =
            { prepareProjectOptions OutputSwitch.Long extraOptions checker sourcePath outputPath source with
                SourceFiles = Array.append earlierPaths [| sourcePath |]
                UseScriptResolutionRules = scriptRules
            }

        compileProject checker options
        let session = checker.CreateHotReloadSession(runtimeCapabilities ())

        match session.AddProject(snapshot options) |> Async.RunSynchronouslyImmediate with
        | Ok() -> ()
        | Error error -> failwith $"AddProject failed: %A{error}"

        {
            Checker = checker
            Options = options
            SourcePath = sourcePath
            OutputPath = outputPath
            Session = session
        }

    let private startWith scriptRules checker projectDir assemblyName extraOptions source =
        startProject scriptRules checker projectDir assemblyName extraOptions [] source

    let private start = startWith false

    /// Saves the edit. Only the build that a test runs, or the in-process compile, writes the output.
    let private save (project: Project) (source: string) =
        File.WriteAllText(project.SourcePath, source)

        project.Checker.NotifyFileChanged(project.SourcePath, project.Options)
        |> Async.RunSynchronouslyImmediate

    let private emit (project: Project) =
        project.Session.EmitDelta(snapshot project.Options)
        |> Async.RunSynchronouslyImmediate

    let private emitOrFail project =
        match emit project with
        | Ok delta -> delta
        | Error error -> failwith $"EmitDelta failed: %A{error}"

    let private outputBytes (project: Project) =
        [
            File.ReadAllBytes project.OutputPath
            File.ReadAllBytes(Path.ChangeExtension(project.OutputPath, ".pdb"))
        ]

    let private invoke (assembly: Assembly) (name: string) =
        assembly.GetType("Library").GetMethod(name).Invoke(null, [||])

    let private errorNumbers (diagnostics: FSharpDiagnostic[]) =
        diagnostics |> Array.map _.ErrorNumber |> Array.distinct |> List.ofArray

    [<Fact>]
    let ``Successive in-process edits write the build output and apply as the disk edits do`` () =
        Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")

        withProjectDir "fcs-hotreload-inprocess-session" (fun root ->
            let diskDir = Path.Combine(root, "disk")
            let inProcessDir = Path.Combine(root, "inprocess")
            let assemblyName = $"InProcessSession{Guid.NewGuid():N}"
            let checker = createChecker ()

            // Both projects build the same source, so the map gives their folders one name.
            let options =
                [
                    $"--pathmap:{diskDir}=/src,{inProcessDir}=/src,{Directory.GetCurrentDirectory()}=/src"
                    "--test:HotReloadDeltas"
                ]

            use disk = start checker diskDir assemblyName options (librarySource 0)
            use inProcess = start checker inProcessDir assemblyName options (librarySource 0)
            Assert.Equal<byte[] list>(outputBytes disk, outputBytes inProcess)
            let assembly = Assembly.Load(File.ReadAllBytes inProcess.OutputPath)

            for generation in 1..3 do
                save disk (librarySource generation)
                compileProject checker disk.Options
                let diskDelta = emitOrFail disk

                save inProcess (librarySource generation)
                let inProcessDelta = withInProcessCompile (fun () -> emitOrFail inProcess)

                Assert.Equal<byte[] list>(outputBytes disk, outputBytes inProcess)
                Assert.True(diskDelta.IL.AsSpan().SequenceEqual(ReadOnlySpan inProcessDelta.IL), "The IL deltas differ")
                Assert.Equal<int list>(diskDelta.UpdatedMethods, inProcessDelta.UpdatedMethods)
                Assert.NotEmpty(inProcessDelta.UpdatedMethods)

                MetadataUpdater.ApplyUpdate(
                    assembly,
                    ReadOnlySpan inProcessDelta.Metadata,
                    ReadOnlySpan inProcessDelta.IL,
                    ReadOnlySpan(Option.defaultValue [||] inProcessDelta.Pdb)
                )

                disk.Session.Commit()
                inProcess.Session.Commit()
                Assert.Equal($"generation {generation}", invoke assembly "message" :?> string)
                Assert.Equal(6 * (generation + 1), invoke assembly "total" :?> int))

    [<Fact>]
    let ``An in-process edit of a later file writes the build output while the earlier file keeps its check`` () =
        withProjectDir "fcs-hotreload-inprocess-earlier" (fun root ->
            let diskDir = Path.Combine(root, "disk")
            let inProcessDir = Path.Combine(root, "inprocess")
            let assemblyName = $"InProcessEarlier{Guid.NewGuid():N}"
            let checker = createChecker ()

            // The optimizer marks these functions, and the session optimizes the check of Shared.fs too.
            let shared =
                "module Shared

"
                + "let inline twice (x: int) = x + x

"
                + "let rec isEven n = if n = 0 then true else isOdd (n - 1)
"
                + "and isOdd n = if n = 0 then false else isEven (n - 1)

"
                + "let describe (values: int list) = values |> List.map (fun v -> if isEven v then \"even\" else \"odd\")
"

            let library (generation: int) =
                $"module Library

let message () = Shared.describe [ {generation}; twice {generation} ] |> String.concat \",\"
"
                    .Replace("twice", "Shared.twice")

            let options =
                [
                    $"--pathmap:{diskDir}=/src,{inProcessDir}=/src,{Directory.GetCurrentDirectory()}=/src"
                    "--test:HotReloadDeltas"
                ]

            let startIn dir =
                startProject false checker dir assemblyName options [ "Shared.fs", shared ] (library 0)

            use disk = startIn diskDir
            use inProcess = startIn inProcessDir

            for generation in 1..3 do
                save disk (library generation)
                compileProject checker disk.Options
                let diskDelta = emitOrFail disk

                save inProcess (library generation)
                let inProcessDelta = withInProcessCompile (fun () -> emitOrFail inProcess)

                Assert.Equal<byte[] list>(outputBytes disk, outputBytes inProcess)
                Assert.True(diskDelta.IL.AsSpan().SequenceEqual(ReadOnlySpan inProcessDelta.IL), "The IL deltas differ")
                Assert.Equal<int list>(diskDelta.UpdatedMethods, inProcessDelta.UpdatedMethods)
                disk.Session.Commit()
                inProcess.Session.Commit())

    [<Fact>]
    let ``Without the opt-in, EmitDelta refuses an edit that no build wrote`` () =
        withProjectDir "fcs-hotreload-inprocess-off" (fun projectDir ->
            use project =
                start (createChecker ()) projectDir "InProcessOff" [] (librarySource 0)

            let built = outputBytes project
            save project (librarySource 1)

            match emit project with
            | Error(FSharpHotReloadError.DeltaEmissionFailed message) -> Assert.Contains("did not change", message)
            | other -> failwith $"Expected the stale output to be refused, got %A{other}"

            Assert.Equal<byte[] list>(built, outputBytes project))

    [<Fact>]
    let ``An in-process compile error reaches the caller and leaves the session ready for the next edit`` () =
        withProjectDir "fcs-hotreload-inprocess-error" (fun projectDir ->
            let source (recursion: string) =
                $"module Library\n[<TailCall>]\nlet rec f (n: int) : int = if n = 0 then 0 else {recursion}\n"

            use project =
                start (createChecker ()) projectDir "InProcessError" [ "--warnaserror+:3569" ] (source "f (n - 1)")

            let built = outputBytes project
            save project (source "1 + f (n - 1)")

            match withInProcessCompile (fun () -> emit project) with
            | Error(FSharpHotReloadError.CompilationFailed errors) -> Assert.Equal<int list>([ 3569 ], errorNumbers errors)
            | other -> failwith $"Expected the compile errors, got %A{other}"

            Assert.Equal<byte[] list>(built, outputBytes project)

            save project (source "f (n - 2)")
            let delta = withInProcessCompile (fun () -> emitOrFail project)
            Assert.NotEmpty(delta.UpdatedMethods))

    [<Fact>]
    let ``An in-process compile that cannot run falls back to the build output`` () =
        withProjectDir "fcs-hotreload-inprocess-fallback" (fun projectDir ->
            // A check with script rules cannot give the output of fsc, so the build supplies it.
            use project =
                startWith true (createChecker ()) projectDir "InProcessFallback" [] (librarySource 0)

            save project (librarySource 1)
            compileProject project.Checker project.Options
            let built = outputBytes project
            let writeTime = File.GetLastWriteTimeUtc project.OutputPath

            let delta = withInProcessCompile (fun () -> emitOrFail project)
            Assert.NotEmpty(delta.UpdatedMethods)
            Assert.Equal(writeTime, File.GetLastWriteTimeUtc project.OutputPath)
            Assert.Equal<byte[] list>(built, outputBytes project))

    [<Fact>]
    let ``An in-process compile leaves the output of an untracked project untouched`` () =
        withProjectDir "fcs-hotreload-inprocess-untracked" (fun projectDir ->
            use project =
                start (createChecker ()) projectDir "InProcessTracked" [] (librarySource 0)

            let untrackedSource = Path.Combine(projectDir, "Untracked.fs")
            let untrackedOutput = Path.Combine(projectDir, "Untracked.dll")
            File.WriteAllText(untrackedSource, librarySource 0)

            let untracked =
                { prepareProjectOptions OutputSwitch.Long [] project.Checker untrackedSource untrackedOutput (librarySource 0) with
                    UseScriptResolutionRules = false
                }

            let result =
                withInProcessCompile (fun () ->
                    project.Session.EmitDelta(snapshot untracked)
                    |> Async.RunSynchronouslyImmediate)

            match result with
            | Error FSharpHotReloadError.NoActiveSession -> ()
            | other -> failwith $"Expected NoActiveSession, got %A{other}"

            Assert.False(File.Exists untrackedOutput))
