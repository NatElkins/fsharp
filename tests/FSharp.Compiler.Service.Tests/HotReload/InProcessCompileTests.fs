#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open System
open System.IO
open Xunit

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CompilerGeneratedNameMapState
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.HotReload.InProcessCompile
open FSharp.Test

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
