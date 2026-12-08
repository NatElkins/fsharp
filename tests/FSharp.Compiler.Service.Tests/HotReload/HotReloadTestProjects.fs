#nowarn "57"

namespace FSharp.Compiler.Service.Tests.HotReload

open Xunit

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeAnalysis.ProjectSnapshot
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.Text
open FSharp.Test

open FSharp.Compiler.Service.Tests.Common

/// How a test project passes its output path. The project identity keeps the switch, so the
/// session must treat both alike.
[<RequireQualifiedAccess>]
type OutputSwitch =
    /// `-o:`
    | Short
    /// `--out:`
    | Long

/// Library projects that the hot reload tests build with the command-line compiler.
module internal HotReloadTestProjects =

    let createChecker () =
        FSharpChecker.Create(
            keepAssemblyContents = true,
            keepAllBackgroundResolutions = false,
            keepAllBackgroundSymbolUses = false,
            enableBackgroundItemKeyStoreAndSemanticClassification = false,
            enablePartialTypeChecking = false,
            captureIdentifiersWhenParsing = false,
            useTransparentCompiler = CompilerAssertHelpers.UseTransparentCompiler
        )

    let prepareProjectOptions
        (output: OutputSwitch)
        (extraOptions: string list)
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

        let outputOption =
            match output with
            | OutputSwitch.Short -> $"-o:{dllPath}"
            | OutputSwitch.Long -> $"--out:{dllPath}"

        { projectOptions with
            SourceFiles = [| fsPath |]
            OtherOptions =
                [|
                    yield! [| "--target:library"; "--langversion:preview"; "--optimize-"; "--debug:portable"; "--deterministic"; outputOption |]
                    yield! extraOptions
                    yield! projectOptions.OtherOptions
                |]
        }

    let compileProject (checker: FSharpChecker) (projectOptions: FSharpProjectOptions) =
        let argv =
            Array.concat [ [| "fsc.exe" |]; projectOptions.OtherOptions; projectOptions.SourceFiles ]

        let diagnostics, exOpt = checker.Compile(argv) |> Async.RunSynchronouslyImmediate

        let errors =
            diagnostics
            |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)

        match errors, exOpt with
        | [||], None -> ()
        | errs, _ -> failwithf "Compilation failed: %A" (errs |> Array.map _.Message)

    /// A snapshot of the project as the disk holds it now. Snapshots are immutable, so each edit
    /// needs a new one.
    let createProjectSnapshot (projectOptions: FSharpProjectOptions) =
        FSharpProjectSnapshot.FromOptions(projectOptions, DocumentSource.FileSystem)
        |> Async.RunSynchronouslyImmediate
