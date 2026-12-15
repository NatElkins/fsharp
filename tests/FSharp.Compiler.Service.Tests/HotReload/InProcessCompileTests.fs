#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open System
open System.IO
open System.Reflection
open System.Reflection.Metadata
open System.Threading
open System.Threading.Tasks
open Xunit

open FSharp.Compiler
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.CompilerGeneratedNameMapState
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.HotReload.InProcessCompile
open FSharp.Compiler.IO
open FSharp.Compiler.Symbols
open FSharp.Test
open FSharp.Test.Utilities

open FSharp.Compiler.Service.Tests.HotReload.HotReloadTestProjects

/// Isolates the output directory, file system, and process settings used by in-process compiler tests.
module internal InProcessCompileTestHelpers =

    /// A stream that runs afterClose when it closes.
    type ClosingStream(inner: Stream, afterClose: unit -> unit) =
        inherit Stream()
        let mutable closed = false

        override _.CanRead = inner.CanRead
        override _.CanSeek = inner.CanSeek
        override _.CanWrite = inner.CanWrite
        override _.Length = inner.Length

        override _.Position
            with get () = inner.Position
            and set value = inner.Position <- value

        override _.Flush() = inner.Flush()
        override _.Read(buffer, offset, count) = inner.Read(buffer, offset, count)
        override _.Seek(offset, origin) = inner.Seek(offset, origin)
        override _.SetLength(value) = inner.SetLength value
        override _.Write(buffer, offset, count) = inner.Write(buffer, offset, count)

        override _.Dispose(disposing) =
            if disposing && not closed then
                closed <- true
                inner.Dispose()
                afterClose ()

            base.Dispose(disposing)

    /// The default file system, except that it calls beforeWrite before it deletes a file under folder or opens
    /// one for writing, and afterWrite when a file that it opened for writing closes.
    type WatchedWrites(folder: string, beforeWrite: string -> unit, afterWrite: string -> unit) =
        inherit DefaultFileSystem()

        let under (path: string) =
            Path.GetFullPath(path).StartsWith(folder, StringComparison.Ordinal)

        override _.FileDeleteShim(path) =
            if under path then
                beforeWrite (Path.GetFullPath path)

            base.FileDeleteShim path

        override _.OpenFileForWriteShim(path: string, ?fileMode: FileMode, ?fileAccess: FileAccess, ?fileShare: FileShare) : Stream =
            if under path then
                beforeWrite (Path.GetFullPath path)

            let stream =
                base.OpenFileForWriteShim(path, ?fileMode = fileMode, ?fileAccess = fileAccess, ?fileShare = fileShare)

            if under path then
                new ClosingStream(stream, fun () -> afterWrite (Path.GetFullPath path))
            else
                stream

    /// Runs action with fileSystem as the FileSystem of the process.
    let withFileSystem (fileSystem: IFileSystem) (action: unit -> 'T) =
        let original = FileSystem
        FileSystem <- fileSystem

        try
            action ()
        finally
            FileSystem <- original

    let withProjectDir name (test: string -> unit) =
        let projectDir = Path.Combine(Path.GetTempPath(), name, Guid.NewGuid().ToString("N"))
        Directory.CreateDirectory projectDir |> ignore

        try
            test projectDir
        finally
            try
                Directory.Delete(projectDir, true)
            with :? IOException | :? UnauthorizedAccessException ->
                ()

    /// Sets the opt-in, or clears it, for the action, and then restores the value it had before.
    let withInProcessCompileEnabled (enabled: bool) (action: unit -> 'T) =
        let original = Environment.GetEnvironmentVariable EnvironmentVariable
        Environment.SetEnvironmentVariable(EnvironmentVariable, (if enabled then "1" else null))

        try
            action ()
        finally
            Environment.SetEnvironmentVariable(EnvironmentVariable, original)

    let withInProcessCompile (action: unit -> 'T) = withInProcessCompileEnabled true action

    /// References the FSharp.Core build for .NET Core, which has the runtime async helpers.
    let withRuntimeAsyncCore (options: FSharpProjectOptions) =
        { options with
            OtherOptions =
                options.OtherOptions
                |> Array.map (fun option ->
                    if
                        option.StartsWith("-r:", StringComparison.Ordinal)
                        && option.EndsWith("FSharp.Core.dll", StringComparison.OrdinalIgnoreCase)
                    then
                        $"-r:{TargetFrameworkUtil.shippedNetFSharpCorePath.Value}"
                    else
                        option)
        }

    let runtimeAsyncLibrary body =
        "module Library\nopen System\nopen System.Threading.Tasks\nopen System.Runtime.CompilerServices\nopen Microsoft.FSharp.Core.CompilerServices\n"
        + body

open InProcessCompileTestHelpers

/// Tests of the compile that writes a hot reload project's output from the results of its check. Some tests
/// replace the FileSystem of the process, so the module shares the collection of the other such tests.
[<Collection(nameof NotThreadSafeResourceCollection)>]
module InProcessCompileTests =

    /// Code that gives code generation closures, generated names, pattern values with stable names, a state
    /// machine and an inline function.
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

let low, high = List.min [ 3; {offset} ], List.max [ 3; {offset} ]

let first, rest =
    match [ {offset}; 4 ] with
    | head :: tail -> head, tail
    | [] -> 0, []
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
                for prefix in [ "--refout:"; "--doc:" ] do
                    if option.StartsWith(prefix, StringComparison.Ordinal) then
                        option.Substring prefix.Length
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

    let private written result =
        match result with
        | InProcessCompileResult.Written binary -> binary
        | other -> failwithf "The in-process compile failed: %A" other

    /// The image and PDB that the compile returns, as the files that hold them.
    let private returned (dllPath: string) (binary: FSharp.Compiler.Driver.WrittenBinary) =
        [ dllPath, binary.Image; Path.ChangeExtension(dllPath, ".pdb"), binary.Pdb.Value ]

    let private pathMapOf projectDir =
        $"--pathmap:{projectDir}=/src,{Directory.GetCurrentDirectory()}=/src"

    /// The values of the project that take stable names (Val.CompiledName), such as patternInput.
    let private stableNamed (results: FSharpCheckProjectResults) =
        let values = ResizeArray<TypedTree.Val>()

        let folder =
            { TypedTreeOps.ExprFolding.ExprFolder0 with
                valBindingSiteIntercept =
                    fun () (_, value) ->
                        if
                            value.IsCompiledAsTopLevel
                            && not value.IsMember
                            && (value.IsCompilerGenerated || not value.IsMemberOrModuleBinding)
                        then
                            values.Add value
            }

        for file in results.CompilationData.Value.ImplementationFiles do
            TypedTreeOps.ExprFolding.FoldImplFile folder () file

        List.ofSeq values

    let private compiledNames (results: FSharpCheckProjectResults) values =
        let state = results.CompilationData.Value.TcGlobals.CompilerGlobalState
        values |> List.map (fun (value: TypedTree.Val) -> value.CompiledName state)

    /// Runs action on a thread that does not take the calling flow, as a check of another caller runs, and waits
    /// for it. A task could run inline on the waiting thread, in the flow of the compile.
    let private onAnotherFlow (action: unit -> 'T) =
        let result =
            ref (Result.Error(InvalidOperationException "The action did not run.") : Result<'T, exn>)

        let thread =
            Thread(fun () ->
                result.Value <-
                    try
                        Ok(action ())
                    with e ->
                        Result.Error e)

        do
            use _ = ExecutionContext.SuppressFlow()
            thread.Start()

        thread.Join()

        match result.Value with
        | Ok value -> value
        | Result.Error e -> raise (AggregateException(e))

    let private signingKey name =
        Path.Combine(__SOURCE_DIRECTORY__, "..", "..", "fsharp", "core", "signedtests", name)

    [<Theory>]
    [<InlineData("")>]
    [<InlineData("--test:HotReloadDeltas")>]
    [<InlineData("--always-inline+")>]
    [<InlineData("--refout")>]
    [<InlineData("--doc")>]
    [<InlineData("--keyfile")>]
    [<InlineData("--delaysign")>]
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
                   | "--doc" -> [ $"""--doc:{Path.Combine(projectDir, "Library.xml")}""" ]
                   | "--keyfile" -> [ $"""--keyfile:{signingKey "sha1024full.snk"}""" ]
                   | "--delaysign" -> [ "--delaysign+"; $"""--keyfile:{signingKey "sha1024delay.snk"}""" ]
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
                let binary = written (compile results [ fsPath ] dllPath)
                assertSameBytes expected (readOutputs paths)
                assertSameBytes expected[0..1] (returned dllPath binary))

    /// The source files of a project, by path under the project folder, and its extra options.
    let private codeThatFscCompiles (code: string) =
        match code with
        | "runtime async with an await in a finally block" ->
            [
                "Library.fs",
                runtimeAsyncLibrary
                    "let run (gate: Task<int>) (cleanup: Task) (cleanupStarted: TaskCompletionSource) =\n    StateMachineHelpers.__runtimeAsyncReturn (\n        try\n            AsyncHelpers.Await gate + 2\n        finally\n            cleanupStarted.SetResult()\n            AsyncHelpers.Await cleanup)\n"
            ],
            [],
            withRuntimeAsyncCore
        | "assembly version attribute" ->
            [ "Library.fs", "module Library\n[<assembly: System.Reflection.AssemblyVersion(\"1.2.3.4\")>]\ndo ()\n" ], [], id
        | "assembly version attribute and --version" ->
            [ "Library.fs", "module Library\n[<assembly: System.Reflection.AssemblyVersion(\"1.2.3.4\")>]\ndo ()\n" ],
            [ "--version:2.0.0.0" ],
            id
        // fsc gives the startup class of the second file a new name. Neither file uses the other.
        | "two files with one name in different folders" ->
            [
                Path.Combine("First", "Types.fs"), "namespace Shapes.First\n\nmodule Values =\n    let first = [ 1; 2 ]\n"
                Path.Combine("Second", "Types.fs"), "namespace Shapes.Second\n\nmodule Values =\n    let second = [ 3; 4 ]\n"
            ],
            [],
            id
        | _ -> failwith $"Unknown code '{code}'"

    [<Theory>]
#if NETCOREAPP
    [<InlineData("runtime async with an await in a finally block", false)>]
    [<InlineData("runtime async with an await in a finally block", true)>]
#endif
    [<InlineData("assembly version attribute", false)>]
    [<InlineData("assembly version attribute", true)>]
    [<InlineData("assembly version attribute and --version", false)>]
    [<InlineData("assembly version attribute and --version", true)>]
    [<InlineData("two files with one name in different folders", false)>]
    let ``An in-process compile writes the bytes that fsc writes for this code`` (code: string, transparentCompiler: bool) =
        withProjectDir "fcs-hotreload-inprocess-code" (fun projectDir ->
            let files, extraOptions, adjust = codeThatFscCompiles code
            let dllPath = Path.Combine(projectDir, "Library.dll")

            let paths =
                [
                    for relativePath, source in files ->
                        let path = Path.Combine(projectDir, relativePath)
                        Directory.CreateDirectory(Path.GetDirectoryName path) |> ignore
                        File.WriteAllText(path, source)
                        path
                ]

            let checker =
                FSharpChecker.Create(keepAssemblyContents = true, useTransparentCompiler = transparentCompiler)

            // The project folder is the include folder of the check, as the working folder is for fsc.
            let options =
                { projectOptions (pathMapOf projectDir :: extraOptions) checker paths.Head dllPath (snd files.Head) with
                    ProjectFileName = Path.Combine(projectDir, "Library.fsproj")
                    SourceFiles = Array.ofList paths
                }
                |> adjust

            let outputPaths = outputs dllPath []
            compileProject checker options
            let expected = readOutputs outputPaths
            deleteOutputs outputPaths

            let binary = written (compile (check checker options) paths dllPath)
            assertSameBytes expected (readOutputs outputPaths)
            assertSameBytes expected (returned dllPath binary))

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

                for struct (_, dllPath, paths, expected, _), result in List.zip projects results do
                    assertSameBytes expected (readOutputs paths)
                    assertSameBytes expected (returned dllPath (written result)))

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
                let binary = written (compile results [ fsPath ] dllPath)
                assertSameBytes expected (readOutputs paths)
                assertSameBytes expected (returned dllPath binary))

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
    let ``A hot reload compile in process leaves no generated-name map or closure names for later checks`` () =
        withProjectDir "fcs-hotreload-inprocess-names" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()

            let options =
                projectOptions [ "--test:HotReloadDeltas" ] checker fsPath dllPath source

            let results = check checker options
            written (compile results [ fsPath ] dllPath) |> ignore

            let compilerGlobalState =
                results.CompilationData.Value.TcGlobals.CompilerGlobalState.Value

            Assert.True((tryGetCompilerGeneratedNameMap (compilerGlobalState :> obj)).IsNone)
            Assert.True((ClosureNameAllocationState.tryGetClosureNameState (compilerGlobalState :> obj)).IsNone))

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

    [<Theory>]
    [<InlineData("")>]
    [<InlineData("--test:HotReloadDeltas")>]
    let ``An in-process compile writes the fsc outputs at paths relative to the project folder`` (option: string) =
        withProjectDir "fcs-hotreload-inprocess-relative" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            // A name that no folder has, so that a write in the working folder shows.
            let folder = $"out{Guid.NewGuid():N}"
            let dllPath = Path.Combine(projectDir, folder, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()

            let optionsIn (root: string) =
                [
                    pathMapOf projectDir
                    $"""--refout:{Path.Combine(root, folder, "ref", "Library.dll")}"""
                    $"""--doc:{Path.Combine(root, folder, "Library.xml")}"""
                    if option <> "" then
                        option
                ]

            // fsc in the project folder, as MSBuild runs it, writes the files that these names give. It writes the
            // XML doc first and does not make its folder, which MSBuild makes.
            Directory.CreateDirectory(Path.GetDirectoryName dllPath) |> ignore
            let absolute = projectOptions (optionsIn projectDir) checker fsPath dllPath source
            compileProject checker absolute
            let paths = outputs dllPath (optionsIn projectDir)
            let expected = readOutputs paths
            deleteOutputs paths

            // The check has the relative names that MSBuild passes, and the PDB takes its name from the binary.
            let relative = projectOptions (optionsIn "") checker fsPath dllPath source
            let binary = written (compile (check checker relative) [ fsPath ] (Path.Combine(folder, "Library.dll")))
            assertSameBytes expected (readOutputs paths)
            assertSameBytes expected[0..1] (returned dllPath binary)
            Assert.False(Directory.Exists(Path.Combine(Directory.GetCurrentDirectory(), folder))))

    [<Theory>]
    [<InlineData("--refonly")>]
    [<InlineData("--sig")>]
    [<InlineData("--pdb")>]
    let ``An in-process compile leaves outputs that it cannot write as fsc does to the build`` (option: string) =
        withProjectDir "fcs-hotreload-inprocess-unsupported" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()

            let extraOptions =
                match option with
                | "--sig" -> [ $"""--sig:{Path.Combine(projectDir, "Library.fsi")}""" ]
                // ilwrite.fs writes this PDB over the binary.
                | "--pdb" -> [ $"--pdb:{dllPath}" ]
                | option -> [ option ]

            let options = projectOptions extraOptions checker fsPath dllPath source

            match compile (check checker options) [ fsPath ] dllPath with
            | InProcessCompileResult.NotWritten _ -> ()
            | other -> failwithf "Expected a compile that does not write, got %A" other

            Assert.Equal<string[]>([| fsPath |], Directory.GetFiles(projectDir, "*", SearchOption.AllDirectories)))

#if NETCOREAPP
    [<Fact>]
    let ``An output in a folder that cannot be read counts as unknown, not as missing`` () =
        Assert.SkipWhen(OperatingSystem.IsWindows(), "The test denies access with a Unix file mode.")

        withProjectDir "fcs-hotreload-inprocess-denied" (fun projectDir ->
            let folder = Path.Combine(projectDir, "bin")
            Directory.CreateDirectory folder |> ignore
            let path = Path.Combine(folder, "Library.dll")
            File.WriteAllBytes(path, [| 1uy; 2uy; 3uy |])
            File.SetUnixFileMode(folder, UnixFileMode.None)

            try
                // File.Exists gives false, as it does for a file that is not there.
                Assert.SkipWhen(File.Exists path, "The process can read the folder without permission.")
                Assert.False(File.Exists path)
                let content = outputContent path

                match content with
                | OutputContent.Unreadable -> ()
                | other -> failwithf "Expected a file that cannot be read, got %A" other

                Assert.False(sameContent OutputContent.Missing content)
                Assert.False(sameContent content content)
            finally
                File.SetUnixFileMode(folder, UnixFileMode.UserRead ||| UnixFileMode.UserWrite ||| UnixFileMode.UserExecute))
#endif

    [<Theory>]
    [<InlineData(false)>]
    [<InlineData(true)>]
    let ``An in-process compile that stops after it writes the binary reports the change, also when the length and time stay``
        (relative: bool)
        =
        withProjectDir "fcs-hotreload-inprocess-partial" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let pdbPath = Path.ChangeExtension(dllPath, ".pdb")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()
            let options = projectOptions [ "--test:HotReloadDeltas" ] checker fsPath dllPath source
            let results = check checker options
            let outputPath = if relative then "Library.dll" else dllPath
            let compiled = written (compile results [ fsPath ] outputPath)

            // Old files with the length of the new ones and one other byte, from a coarse file system that gives
            // old and new the same write time.
            let writeTime = DateTime(2020, 1, 1, 0, 0, 0, DateTimeKind.Utc)

            for path in [ dllPath; pdbPath ] do
                let bytes = File.ReadAllBytes path
                bytes[bytes.Length - 1] <- ~~~bytes[bytes.Length - 1]
                File.WriteAllBytes(path, bytes)
                File.SetLastWriteTimeUtc(path, writeTime)

            let old = readOutputs [ dllPath; pdbPath ]

            // The compile stops when it starts on the PDB, after it wrote the binary.
            let stopAtPdb (path: string) =
                if String.Equals(path, pdbPath, StringComparison.Ordinal) then
                    File.SetLastWriteTimeUtc(dllPath, writeTime)
                    raise StopProcessing

            let result =
                withFileSystem (WatchedWrites(projectDir, stopAtPdb, ignore)) (fun () -> compile results [ fsPath ] outputPath)

            // Only the content tells the new binary from the old one.
            Assert.Equal(writeTime, File.GetLastWriteTimeUtc dllPath)
            Assert.Equal((snd old[0]).LongLength, FileInfo(dllPath).Length)
            Assert.True((compiled.Image = File.ReadAllBytes dllPath), "The binary has the bytes of the compile.")
            Assert.True((snd old[1] = File.ReadAllBytes pdbPath), "The PDB has its old bytes.")

            match result with
            | InProcessCompileResult.PartlyWritten _ -> ()
            | other -> failwithf "Expected a compile that changed the output, got %A" other)

    [<Theory>]
    [<InlineData(".dll", true)>]
    [<InlineData(".pdb", false)>]
    let ``An interrupted output write propagates to the in-process caller`` (extension: string, cancelled: bool) =
        withProjectDir "fcs-hotreload-interrupted-write" (fun directory ->
            let checker = createChecker ()
            let fsPath = Path.Combine(directory, "Library.fs")
            let dllPath = Path.Combine(directory, "Library.dll")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let results = check checker (projectOptions [ "--test:HotReloadDeltas" ] checker fsPath dllPath source)
            let output = Path.ChangeExtension(dllPath, extension)
            let interruption: exn = if cancelled then OperationCanceledException() else OutOfMemoryException()
            let mutable interrupted = false

            let interrupt path =
                if path = output && not interrupted then
                    interrupted <- true
                    raise interruption

            let observed =
                Record.Exception(fun () ->
                    withFileSystem (WatchedWrites(directory, interrupt, ignore)) (fun () -> compile results [ fsPath ] dllPath |> ignore))

            Assert.Same(interruption, observed))

    [<Fact>]
    let ``An in-process compile returns the bytes that it wrote, also when another writer replaces the files`` () =
        withProjectDir "fcs-hotreload-inprocess-other-writer" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let pdbPath = Path.ChangeExtension(dllPath, ".pdb")
            let source = librarySource 1
            File.WriteAllText(fsPath, source)
            let checker = createChecker ()

            let options =
                projectOptions [ pathMapOf projectDir; "--test:HotReloadDeltas" ] checker fsPath dllPath source

            compileProject checker options
            let paths = outputs dllPath []
            let expected = readOutputs paths
            let results = check checker options

            // When the compile closes the PDB, another writer puts other files in place of both.
            let replace (path: string) =
                if String.Equals(path, pdbPath, StringComparison.Ordinal) then
                    for path in paths do
                        File.WriteAllBytes(path, [| 1uy; 2uy; 3uy |])

            let binary =
                withFileSystem (WatchedWrites(projectDir, ignore, replace)) (fun () -> written (compile results [ fsPath ] dllPath))

            assertSameBytes expected (returned dllPath binary)

            for path in paths do
                Assert.True(([| 1uy; 2uy; 3uy |] = File.ReadAllBytes path), $"{Path.GetFileName path} has the bytes of the other writer."))

    [<Theory>]
    [<InlineData("")>]
    [<InlineData("--test:HotReloadDeltas")>]
    let ``Another check of the project during an in-process compile changes neither the compile's names nor the check's`` (option: string) =
        withProjectDir "fcs-hotreload-inprocess-background-check" (fun projectDir ->
            let fsPath = Path.Combine(projectDir, "Library.fs")
            let dllPath = Path.Combine(projectDir, "Library.dll")
            let xmlPath = Path.Combine(projectDir, "Library.xml")
            let checker = createChecker ()

            let extraOptions =
                [
                    pathMapOf projectDir
                    $"--doc:{xmlPath}"
                    if option <> "" then
                        option
                ]

            let recheck offset =
                let source = librarySource offset
                File.WriteAllText(fsPath, source)
                let options = projectOptions extraOptions checker fsPath dllPath source

                checker.NotifyFileChanged(fsPath, options)
                |> Async.RunSynchronouslyImmediate

                struct (options, check checker options)

            // The check's names of its patternInput values come from counters that every check of the TcGlobals
            // shares. The names of an earlier version of the file move them past the names that fsc gives.
            let struct (_, earlier) = recheck 0
            compiledNames earlier (stableNamed earlier) |> ignore
            let struct (options, results) = recheck 1
            compileProject checker options
            let paths = outputs dllPath extraOptions
            let expected = readOutputs paths
            let values = stableNamed results
            Assert.NotEmpty(values)
            let checkNames = compiledNames results values
            Assert.All(checkNames, fun name -> Assert.Contains("-", name))

            // An editor checks the project again and asks for the compiled names of its symbols. The checker
            // gives it the checked trees that the compile uses.
            let checkWithSymbols () =
                let other = check checker options

                let rec names declaration =
                    match declaration with
                    | FSharpImplementationFileDeclaration.Entity(_, declarations) -> List.collect names declarations
                    | FSharpImplementationFileDeclaration.MemberOrFunctionOrValue(value, _, _) -> [ value.CompiledName ]
                    | FSharpImplementationFileDeclaration.InitAction _ -> []

                let symbolNames =
                    other.AssemblyContents.ImplementationFiles
                    |> List.collect (_.Declarations >> List.collect names)

                struct (other, symbolNames, compiledNames other values)

            let mutable checkedDuringCompile = false

            // The compile writes the XML doc before it optimizes and generates code, which name the values.
            let checkDuringCompile (path: string) =
                if String.Equals(path, xmlPath, StringComparison.Ordinal) then
                    let struct (other, symbolNames, otherNames) = onAnotherFlow checkWithSymbols
                    Assert.Same(results.CompilationData.Value.TcGlobals, other.CompilationData.Value.TcGlobals)
                    Assert.Equal<string list>(checkNames, otherNames)

                    for name in checkNames do
                        Assert.Contains(name, symbolNames)

                    checkedDuringCompile <- true

            withFileSystem (WatchedWrites(projectDir, checkDuringCompile, ignore)) (fun () ->
                written (compile results [ fsPath ] dllPath) |> ignore)

            Assert.True(checkedDuringCompile)
            assertSameBytes expected (readOutputs paths)
            Assert.Equal<string list>(checkNames, compiledNames results values))

/// Optimizations of a checked project that run outside an in-process compile. The opt-in is a process-wide
/// environment variable, so these tests share the collection of the session tests.
[<Collection(nameof NotThreadSafeResourceCollection)>]
module InProcessCompileOptimizationTests =

    let private library =
        """module Library

let scaled (factor: int) (values: int list) =
    values |> List.map (fun value -> value * factor)

let rec sum (values: int list) =
    match values with
    | [] -> 0
    | head :: tail -> head + sum tail

let low, high = List.min [ 3; 1 ], List.max [ 3; 1 ]
"""

    /// Builds the library with fsc, checks it, and gives the check with the bytes that fsc wrote.
    let private checkedLibrary projectDir (extraOptions: string list) =
        let fsPath = Path.Combine(projectDir, "Library.fs")
        let dllPath = Path.Combine(projectDir, "Library.dll")
        File.WriteAllText(fsPath, library)
        let checker = createChecker ()

        let extraOptions =
            $"--pathmap:{projectDir}=/src,{Directory.GetCurrentDirectory()}=/src"
            :: extraOptions

        let options =
            { prepareProjectOptions OutputSwitch.Long extraOptions checker fsPath dllPath library with
                UseScriptResolutionRules = false
            }

        compileProject checker options
        let paths = [ dllPath; Path.ChangeExtension(dllPath, ".pdb") ]
        let expected = paths |> List.map File.ReadAllBytes
        let results = checker.ParseAndCheckProject options |> Async.RunSynchronouslyImmediate
        Assert.False(results.HasCriticalErrors)
        struct (results, fsPath, dllPath, paths, expected)

    let private assertFscBytes (paths: string list) (expected: byte[] list) =
        for path, expectedBytes in List.zip paths expected do
            Assert.True(expectedBytes.AsSpan().SequenceEqual(ReadOnlySpan(File.ReadAllBytes path)), $"{Path.GetFileName path} differs from the fsc output")

    let private written result =
        match result with
        | InProcessCompileResult.Written binary -> binary
        | other -> failwithf "The in-process compile failed: %A" other

    let private withInProcessProjectDir name test =
        withProjectDir name (fun directory -> withInProcessCompile (fun () -> test directory))

    [<Theory>]
    [<InlineData("")>]
    [<InlineData("--optimize+")>]
    let ``An optimization of the checked project before an in-process compile leaves the compile the checked values`` (option: string) =
        withInProcessProjectDir "fcs-hotreload-inprocess-optimized-before" (fun projectDir ->
            let struct (results, fsPath, dllPath, paths, expected) =
                checkedLibrary projectDir [ if option <> "" then option ]

            // Another caller optimizes the trees of the check and keeps the optimized contents.
            let contents = results.GetOptimizedAssemblyContents()
            written (compile results [ fsPath ] dllPath) |> ignore
            assertFscBytes paths expected
            Assert.NotEmpty(contents.ImplementationFiles))

    [<Fact>]
    let ``An optimization of the checked project during an in-process compile waits for the compile`` () =
        withInProcessProjectDir "fcs-hotreload-inprocess-optimized-during" (fun projectDir ->
            let xmlPath = Path.Combine(projectDir, "Library.xml")

            let struct (results, fsPath, dllPath, paths, expected) =
                checkedLibrary projectDir [ $"--doc:{xmlPath}" ]

            let optimization = ref ValueNone
            let finishedDuringCompile = ref false

            // The compile writes the XML doc before it optimizes the checked values.
            let optimizeDuringCompile (path: string) =
                if String.Equals(path, xmlPath, StringComparison.Ordinal) then
                    // A thread of its own, since a task could run inline on the waiting thread, in the compile's flow.
                    let task = TaskCompletionSource<FSharpAssemblyContents>()

                    let thread =
                        Thread(fun () ->
                            try
                                task.SetResult(results.GetOptimizedAssemblyContents())
                            with e ->
                                task.SetException e)

                    do
                        use _ = ExecutionContext.SuppressFlow()
                        thread.Start()

                    optimization.Value <- ValueSome task.Task
                    finishedDuringCompile.Value <- task.Task.Wait(TimeSpan.FromSeconds 2.0)

            withFileSystem (WatchedWrites(projectDir, optimizeDuringCompile, ignore)) (fun () ->
                written (compile results [ fsPath ] dllPath) |> ignore)

            Assert.False(finishedDuringCompile.Value, "The optimization ran while the compile used the checked values")
            Assert.NotEmpty(optimization.Value.Value.Result.ImplementationFiles)
            assertFscBytes paths expected)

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

#if NETCOREAPP
    /// The capabilities that this runtime reports, as a host passes them to the session.
    let private runtimeCapabilities () =
        let capabilities =
            typeof<MetadataUpdater>
                .GetMethod("GetCapabilities", BindingFlags.NonPublic ||| BindingFlags.Static)
                .Invoke(null, [||])
            :?> string

        capabilities.Split([| ' ' |], StringSplitOptions.RemoveEmptyEntries)

    let private createSession (checker: FSharpChecker) =
        checker.CreateHotReloadSession(runtimeCapabilities ())
#else
    // .NET Framework has no runtime updates. The session gets its default capabilities.
    let private createSession (checker: FSharpChecker) = checker.CreateHotReloadSession()
#endif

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
    /// the file that the tests edit, comes after earlierFiles. adjust changes the options of the project.
    let private startProjectWith
        (adjust: FSharpProjectOptions -> FSharpProjectOptions)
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
            |> adjust

        compileProject checker options
        let session = createSession checker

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

    let private startProject = startProjectWith id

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

#if NETCOREAPP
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
            use inProcess = withInProcessCompile (fun () -> start checker inProcessDir assemblyName options (librarySource 0))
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
#endif

    [<Fact>]
    let ``EmitDelta takes the bytes of its in-process compile, also when another writer replaces the output`` () =
        withProjectDir "fcs-hotreload-inprocess-replaced" (fun root ->
            let diskDir = Path.Combine(root, "disk")
            let inProcessDir = Path.Combine(root, "inprocess")
            let assemblyName = $"InProcessReplaced{Guid.NewGuid():N}"
            let checker = createChecker ()

            let options =
                [
                    $"--pathmap:{diskDir}=/src,{inProcessDir}=/src,{Directory.GetCurrentDirectory()}=/src"
                    "--test:HotReloadDeltas"
                ]

            use disk = start checker diskDir assemblyName options (librarySource 0)
            use inProcess = withInProcessCompile (fun () -> start checker inProcessDir assemblyName options (librarySource 0))
            let generation0 = outputBytes inProcess
            let pdbPath = Path.ChangeExtension(inProcess.OutputPath, ".pdb")

            save disk (librarySource 1)
            compileProject checker disk.Options
            let diskDelta = emitOrFail disk
            save inProcess (librarySource 1)

            // When the compile closes the PDB, another writer puts the build of generation 0 back.
            let putGeneration0Back (path: string) =
                if String.Equals(path, pdbPath, StringComparison.Ordinal) then
                    File.WriteAllBytes(inProcess.OutputPath, generation0[0])
                    File.WriteAllBytes(pdbPath, generation0[1])

            let inProcessDelta =
                withFileSystem (WatchedWrites(inProcessDir, ignore, putGeneration0Back)) (fun () ->
                    withInProcessCompile (fun () -> emitOrFail inProcess))

            Assert.Equal<byte[] list>(generation0, outputBytes inProcess)
            Assert.True(diskDelta.IL.AsSpan().SequenceEqual(ReadOnlySpan inProcessDelta.IL), "The IL deltas differ")
            Assert.Equal<int list>(diskDelta.UpdatedMethods, inProcessDelta.UpdatedMethods)
            Assert.NotEmpty(inProcessDelta.UpdatedMethods))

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
            use inProcess = withInProcessCompile (fun () -> startIn inProcessDir)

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
            withInProcessCompileEnabled false (fun () ->
                use project =
                    start (createChecker ()) projectDir "InProcessOff" [] (librarySource 0)

                let built = outputBytes project
                save project (librarySource 1)

                match emit project with
                | Error(FSharpHotReloadError.DeltaEmissionFailed message) -> Assert.Contains("did not change", message)
                | other -> failwith $"Expected the stale output to be refused, got %A{other}"

                Assert.Equal<byte[] list>(built, outputBytes project)))

    [<Fact>]
    let ``A session that started without the opt-in leaves the output to the build when the opt-in is set later`` () =
        withProjectDir "fcs-hotreload-inprocess-off-at-start" (fun projectDir ->
            withInProcessCompileEnabled false (fun () ->
                use project =
                    start (createChecker ()) projectDir "InProcessOffAtStart" [ "--test:HotReloadDeltas" ] (librarySource 0)

                let built = outputBytes project
                save project (librarySource 1)

                // The session optimized the checked values of its first check without the record that a compile needs.
                match withInProcessCompile (fun () -> emit project) with
                | Error(FSharpHotReloadError.DeltaEmissionFailed message) -> Assert.Contains("did not change", message)
                | other -> failwith $"Expected the stale output to be refused, got %A{other}"

                Assert.Equal<byte[] list>(built, outputBytes project)))

    /// The source before the edit, an edit that the phases after type checking can reject, a later edit that
    /// fsc accepts, the extra options, and the change to the options of the project.
    let private editAfterTypeChecking (edit: string) =
        match edit with
        | "byref-like local after a suspension" ->
            let library body =
                runtimeAsyncLibrary ("let f () : Task<int> =\n    StateMachineHelpers.__runtimeAsyncReturn (\n" + body + ")\n")

            library "        AsyncHelpers.Await(Task.Delay 1)\n        1",
            library "        let span = ReadOnlySpan<int>([| 1; 2 |])\n        AsyncHelpers.Await(Task.Delay 1)\n        span[0]",
            library "        AsyncHelpers.Await(Task.Delay 1)\n        2",
            [],
            withRuntimeAsyncCore
        | "suspension outside a runtime async method" ->
            let library body =
                runtimeAsyncLibrary ("let f () : Task<int> =\n" + body)

            library "    Task.FromResult 1\n",
            library "    AsyncHelpers.Await(Task.Delay 1)\n    Task.FromResult 1\n",
            library "    Task.FromResult 2\n",
            [],
            withRuntimeAsyncCore
        | "async sequence without a static recipe" ->
            let library body =
                runtimeAsyncLibrary ("let f (items: seq<int>) : obj = box (" + body + ")\n")

            library "items", library "StateMachineHelpers.__runtimeAsyncSequence (fun () -> items)", library "Seq.length items", [], withRuntimeAsyncCore
        | "custom marshaller" ->
            let library declaration (result: int) =
                "module Library\nopen System.Runtime.InteropServices\n"
                + declaration
                + $"let f () : int = {result}\n"

            library "" 1,
            library "[<DllImport(\"native\")>]\nextern void g([<MarshalAs(UnmanagedType.CustomMarshaler)>] int value)\n" 1,
            library "" 2,
            [],
            id
        | "non-tail call as an error"
        | "non-tail call as a warning" ->
            let library (recursion: string) =
                $"module Library\n[<TailCall>]\nlet rec f (n: int) : int = if n = 0 then 0 else {recursion}\n"

            library "f (n - 1)",
            library "1 + f (n - 1)",
            library "f (n - 2)",
            (if edit = "non-tail call as an error" then [ "--warnaserror+:3569" ] else []),
            id
        | "wildcard assembly version" ->
            let library (version: string) (result: int) =
                $"module Library\n[<assembly: System.Reflection.AssemblyVersion(\"{version}\")>]\ndo ()\nlet f () = {result}\n"

            library "1.2.3.4" 1, library "1.2.*" 1, library "1.2.3.4" 2, [], id
        | _ -> failwith $"Unknown edit '{edit}'"

    /// The errors of fsc for the project as the disk holds it, written to another output.
    let private fscErrors (project: Project) (outputPath: string) =
        let options =
            project.Options.OtherOptions
            |> Array.filter (fun option -> not (option.StartsWith("--out:", StringComparison.Ordinal)))

        let diagnostics, _ =
            project.Checker.Compile(Array.concat [ [| "fsc.exe"; $"--out:{outputPath}" |]; options; project.Options.SourceFiles ])
            |> Async.RunSynchronouslyImmediate

        diagnostics

    let private errorsOf (diagnostics: FSharpDiagnostic[]) =
        diagnostics
        |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)
        |> Array.map (fun diagnostic -> diagnostic.ErrorNumber, diagnostic.Range.StartLine, diagnostic.Message)
        |> Array.sort
        |> List.ofArray

    // The rejected edits are compiled only. They never run.
    [<Theory>]
#if NETCOREAPP
    [<InlineData("byref-like local after a suspension", 3919)>]
    [<InlineData("suspension outside a runtime async method", 3918)>]
    [<InlineData("async sequence without a static recipe", 3922)>]
#endif
    [<InlineData("custom marshaller", 980)>]
    [<InlineData("non-tail call as an error", 3569)>]
    [<InlineData("non-tail call as a warning", 0)>]
    [<InlineData("wildcard assembly version", 2025)>]
    let ``An in-process compile error reaches the caller and leaves the session ready for the next edit`` (edit: string, error: int) =
        withProjectDir "fcs-hotreload-inprocess-error" (fun projectDir ->
            let baseline, rejected, accepted, extraOptions, adjust = editAfterTypeChecking edit

            use project =
                withInProcessCompile (fun () ->
                    startProjectWith adjust false (createChecker ()) projectDir "InProcessError" extraOptions [] baseline)

            let built = outputBytes project
            save project rejected
            let expected = errorsOf (fscErrors project (Path.Combine(projectDir, "fsc", "InProcessError.dll")))

            Assert.Equal<int list>(
                (if error = 0 then [] else [ error ]),
                expected |> List.map (fun (number, _, _) -> number) |> List.distinct
            )

            match withInProcessCompile (fun () -> emit project) with
            | Error(FSharpHotReloadError.CompilationFailed errors) ->
                Assert.Equal<(int * int * string) list>(expected, errorsOf errors)
                Assert.Equal<byte[] list>(built, outputBytes project)
            | Ok delta when error = 0 ->
                Assert.NotEmpty(delta.UpdatedMethods)
                project.Session.Discard()
            | other -> failwith $"Expected the errors of fsc, got %A{other}"

            save project accepted
            let delta = withInProcessCompile (fun () -> emitOrFail project)
            Assert.NotEmpty(delta.UpdatedMethods))

    [<Fact>]
    let ``An in-process compile that cannot run falls back to the build output`` () =
        withProjectDir "fcs-hotreload-inprocess-fallback" (fun projectDir ->
            // A check with script rules cannot give the output of fsc, so the build supplies it.
            use project =
                withInProcessCompile (fun () -> startWith true (createChecker ()) projectDir "InProcessFallback" [] (librarySource 0))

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
                withInProcessCompile (fun () -> start (createChecker ()) projectDir "InProcessTracked" [] (librarySource 0))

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

    /// An edit in the last file, after a file whose inline builder members give closures in every compile.
    /// IlxGen nests the closures of the builder's members in the type of the module, not of the class.
    [<Theory>]
    [<InlineData("")>]
    [<InlineData("--test:HotReloadDeltas")>]
    let ``An in-process edit after unchanged inline builder helpers writes the build output and the disk delta``
        (option: string)
        =
        withProjectDir "fcs-hotreload-inprocess-helpers" (fun root ->
            let diskDir = Path.Combine(root, "disk")
            let inProcessDir = Path.Combine(root, "inprocess")
            let assemblyName = $"InProcessHelpers{Guid.NewGuid():N}"
            let checker = createChecker ()

            let markup =
                """namespace DslIsolation

module Markup =
    type FragmentBuilder() =
        member _.Add(_text: string) = ()

        member inline _.Combine
            ([<InlineIfLambda>] first: FragmentBuilder -> unit, [<InlineIfLambda>] second: FragmentBuilder -> unit)
            : FragmentBuilder -> unit =
            fun builder ->
                first builder
                second builder

        member inline _.Zero() : FragmentBuilder -> unit = ignore

        member inline _.Delay([<InlineIfLambda>] delay: unit -> FragmentBuilder -> unit) : FragmentBuilder -> unit =
            delay ()

        member inline this.Yield(text: string) : FragmentBuilder -> unit = fun _ -> this.Add text

        member inline this.Run([<InlineIfLambda>] runExpr: FragmentBuilder -> unit) =
            runExpr this
            this

    let render value =
        FragmentBuilder() {
            "Value: " + string value
            [ value; value + 1 ] |> List.map string |> String.concat ","
        }
        |> ignore

        string value

    let renderDetails value =
        FragmentBuilder() {
            "Details: " + string value
            [ value; value + 1; value + 2 ] |> List.filter (fun item -> item > 0) |> List.map string |> String.concat ","
        }
        |> ignore

        string value

    let handlers: (int -> string) list = [ (fun value -> render value); (fun value -> renderDetails (value + 1)) ]
"""

            let layout (heading: string) =
                $"namespace DslIsolation\n\nmodule Layout =\n    let heading () = \"{heading}\"\n"

            let options =
                [
                    $"--pathmap:{diskDir}=/src,{inProcessDir}=/src,{Directory.GetCurrentDirectory()}=/src"
                    if option <> "" then
                        option
                ]

            let startIn dir =
                startProject false checker dir assemblyName options [ "Markup.fs", markup ] (layout "original")

            use disk = startIn diskDir
            use inProcess = withInProcessCompile (fun () -> startIn inProcessDir)

            save disk (layout "updated")
            compileProject checker disk.Options
            let diskDelta = emitOrFail disk

            save inProcess (layout "updated")
            let inProcessDelta = withInProcessCompile (fun () -> emitOrFail inProcess)

            Assert.Equal<byte[] list>(outputBytes disk, outputBytes inProcess)
            Assert.True(diskDelta.IL.AsSpan().SequenceEqual(ReadOnlySpan inProcessDelta.IL), "The IL deltas differ")
            Assert.Equal<int list>(diskDelta.UpdatedMethods, inProcessDelta.UpdatedMethods)
            Assert.Single(inProcessDelta.UpdatedMethods) |> ignore)

    [<Fact>]
    let ``A capture that fails at another output path leaves the in-process compile at the tracked output`` () =
        withProjectDir "fcs-hotreload-inprocess-failed-capture" (fun projectDir ->
            let sourcePath = Path.Combine(projectDir, "Library.fs")
            let outputPath = Path.Combine(projectDir, "Library.dll")
            let missingPath = Path.Combine(projectDir, "Missing.dll")
            File.WriteAllText(sourcePath, librarySource 0)
            let checker = createChecker ()

            let options =
                { prepareProjectOptions OutputSwitch.Long [] checker sourcePath outputPath (librarySource 0) with
                    UseScriptResolutionRules = false
                }

            compileProject checker options
            let built = File.ReadAllBytes outputPath

            // The snapshot names no output, so each capture gives the session its output path.
            let withoutOutput =
                { options with
                    OtherOptions =
                        options.OtherOptions
                        |> Array.filter (fun option -> not (option.StartsWith("--out:", StringComparison.Ordinal)))
                }

            use session = withInProcessCompile (fun () -> createSession checker)

            match session.AddProject(snapshot withoutOutput, outputPath = outputPath) |> Async.RunSynchronouslyImmediate with
            | Ok() -> ()
            | Error error -> failwith $"AddProject failed: %A{error}"

            match session.AddProject(snapshot withoutOutput, outputPath = missingPath) |> Async.RunSynchronouslyImmediate with
            | Error(FSharpHotReloadError.DeltaEmissionFailed _) -> ()
            | other -> failwith $"Expected the capture of a missing output to fail, got %A{other}"

            File.WriteAllText(sourcePath, librarySource 1)
            checker.NotifyFileChanged(sourcePath, withoutOutput) |> Async.RunSynchronouslyImmediate

            match withInProcessCompile (fun () -> session.EmitDelta(snapshot withoutOutput) |> Async.RunSynchronouslyImmediate) with
            | Ok delta -> Assert.NotEmpty(delta.UpdatedMethods)
            | Error error -> failwith $"EmitDelta failed: %A{error}"

            Assert.False(File.Exists missingPath)
            Assert.False(built.AsSpan().SequenceEqual(ReadOnlySpan(File.ReadAllBytes outputPath)), "The compile did not write the tracked output"))

    [<Fact>]
    let ``Two in-process emits of one edit at the same time stage one update`` () =
        withProjectDir "fcs-hotreload-inprocess-overlap" (fun projectDir ->
            use project =
                withInProcessCompile (fun () -> start (createChecker ()) projectDir "InProcessOverlap" [] (librarySource 0))

            save project (librarySource 1)
            let edit = snapshot project.Options

            let results =
                withInProcessCompile (fun () ->
                    [ project.Session.EmitDelta(edit); project.Session.EmitDelta(edit) ]
                    |> Async.Parallel
                    |> Async.RunSynchronouslyImmediate)

            Assert.Single(results |> Array.filter Result.isOk) |> ignore

            match results |> Array.filter Result.isError with
            | [| Error(FSharpHotReloadError.UnsupportedEdit diagnostics) |] ->
                Assert.Contains(diagnostics, fun diagnostic -> diagnostic.Message.Contains("already pending"))
            | other -> failwith $"Expected one emit to find the other's pending update, got %A{other}"

            project.Session.Discard()
            save project (librarySource 2)
            let delta = withInProcessCompile (fun () -> emitOrFail project)
            Assert.NotEmpty(delta.UpdatedMethods))
