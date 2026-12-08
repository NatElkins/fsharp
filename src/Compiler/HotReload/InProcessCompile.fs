// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Writes the output of a hot reload project from the results of its check, in place of an external build.
module internal FSharp.Compiler.HotReload.InProcessCompile

open System
open System.Collections.Generic
open System.IO

open Internal.Utilities.Library
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CompilerGeneratedNameMapState
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.Driver
open FSharp.Compiler.Text
open FSharp.Compiler.Text.Range
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps.ExprFolding

/// A true value ("1" or "true") makes a hot reload session compile the output in process.
[<Literal>]
let EnvironmentVariable = "FSHARP_HOTRELOAD_INPROCESS_COMPILE"

let isEnabled () =
    match Environment.GetEnvironmentVariable EnvironmentVariable with
    | null -> false
    | value ->
        String.Equals(value, "1", StringComparison.Ordinal)
        || String.Equals(value, "true", StringComparison.OrdinalIgnoreCase)

[<RequireQualifiedAccess>]
type InProcessCompileResult =
    /// The compile wrote the output that fsc writes for the same options.
    | Written
    /// The compile reported errors, the ones that fsc reports for the same input.
    | Failed of FSharpDiagnostic[]
    /// The compile stopped without errors before it changed the output, so a build can still supply it.
    | NotWritten of reason: string
    /// The compile stopped without errors after it changed the output.
    | PartlyWritten of reason: string

/// The last write time and length of a file, to tell whether a compile changed it.
let private stamp (path: string) =
    let file = FileInfo path

    if file.Exists then
        ValueSome struct (file.LastWriteTimeUtc, file.Length)
    else
        ValueNone

let private capturingLogger flatErrors =
    let diagnostics = ResizeArray<FSharpDiagnostic>()

    let logger =
        { new DiagnosticsLogger("HotReloadInProcessCompile") with
            member _.DiagnosticSink(diagnostic) =
                diagnostics.Add(FSharpDiagnostic.CreateFromException(diagnostic, true, flatErrors, None))

            member _.ErrorCount =
                diagnostics
                |> Seq.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)
                |> Seq.length
        }

    diagnostics, logger

/// The fields of a checked value that the optimizer and code generation set, as the check left them.
[<Struct; NoEquality; NoComparison>]
type private CheckedValue =
    {
        Value: Val
        Flags: ValFlags
        LogicalName: string
        ReprInfo: ValReprInfo option
    }

let rec private signatureValues (signature: ModuleOrNamespaceType) =
    seq {
        yield! signature.AllValsAndMembers

        for entity in signature.ModuleAndNamespaceDefinitions do
            yield! signatureValues entity.ModuleOrNamespaceType
    }

let private captureCheckedValues (data: CheckedProjectCompilation) =
    let values = HashSet<Val>(HashIdentity.Reference)

    for value in signatureValues data.Signature do
        values.Add value |> ignore

    let folder =
        { ExprFolder0 with
            valBindingSiteIntercept = fun () (_, value) -> values.Add value |> ignore
        }

    for file in data.ImplementationFiles do
        FoldImplFile folder () file

    [|
        for value in values ->
            {
                Value = value
                Flags = value.val_flags
                LogicalName = value.val_logical_name
                ReprInfo = value.ValReprInfo
            }
    |]

/// Runs action, which may optimize the checked tree of the project, then gives the checked values back
/// the state that the check left. The optimizer records what it finds on the values
/// (Val.SetMakesNoCriticalTailcalls, SetInlineInfo, SetLogicalName, SetValReprInfo), and fsc pickles the
/// signature before it optimizes. The checker reuses the tree of each unchanged file, so without this a
/// later compile starts from the values that an earlier one changed.
let withCheckedValues (data: CheckedProjectCompilation) (action: unit -> 'T) =
    // Each compile of the project uses the same values and the same TcGlobals.
    lock data.TcGlobals.CompilerGlobalState.Value (fun () ->
        let checkedValues = captureCheckedValues data

        try
            action ()
        finally
            for checkedValue in checkedValues do
                let value = checkedValue.Value
                value.val_flags <- checkedValue.Flags
                value.val_logical_name <- checkedValue.LogicalName

                if not (obj.ReferenceEquals(value.ValReprInfo, checkedValue.ReprInfo)) then
                    value.SetValReprInfo checkedValue.ReprInfo)

/// Compiles the checked project to outputPath through the phases that fsc runs after type checking.
/// sourceFiles are the project's source files in compile order, as fsc receives them.
let compile (results: FSharpCheckProjectResults) (sourceFiles: string list) (outputPath: string) =
    match results.CompilationData with
    | ValueNone -> InProcessCompileResult.NotWritten "The check has no assembly attributes."
    // Script rules check with the INTERACTIVE define and script code generation, which fsc never uses.
    | ValueSome data when data.TcConfig.isInteractive -> InProcessCompileResult.NotWritten "The project was checked with script rules."
    | ValueSome data ->
        let pdbPath = Path.ChangeExtension(outputPath, ".pdb")
        let before = struct (stamp outputPath, stamp pdbPath)
        let diagnostics, logger = capturingLogger data.TcConfig.flatErrors

        // fsc adds the assembly attributes to the contents of the CCU, so the compile takes a copy.
        let generatedCcu =
            Construct.NewCcuContents ILScopeRef.Local range0 data.ThisCcu.AssemblyName data.Signature
            |> data.ThisCcu.CloneWithFinalizedContents

        let compilerGlobalState = data.TcGlobals.CompilerGlobalState.Value

        let stopped =
            withCheckedValues data (fun () ->
                // Code generation keeps its naming state in the TcGlobals of the check, which each compile of
                // the project shares. fsc creates them for each compile.
                compilerGlobalState.ResetCompilerGeneratedNameState()
                use _ = UseBuildPhase BuildPhase.CodeGen
                use _ = UseDiagnosticsLogger logger

                try
                    try
                        CompileFromCheckedProject(
                            CompilationThreadToken(),
                            data.TcConfig,
                            data.TcGlobals,
                            data.TcImports,
                            generatedCcu,
                            data.ImplementationFiles,
                            data.TopAttributes,
                            sourceFiles,
                            outputPath,
                            logger,
                            StopProcessingExiter()
                        )

                        ValueNone
                    with RecoverableException e ->
                        ValueSome e
                finally
                    // A hot reload compile installs names that later checks with these TcGlobals must not take.
                    clearCompilerGeneratedNameMap (compilerGlobalState :> obj))

        let errors =
            diagnostics
            |> Seq.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)
            |> Seq.toArray

        if errors.Length > 0 then
            InProcessCompileResult.Failed errors
        else
            match stopped, struct (stamp outputPath, stamp pdbPath) = before with
            | ValueNone, _ -> InProcessCompileResult.Written
            | ValueSome e, true -> InProcessCompileResult.NotWritten e.Message
            | ValueSome e, false -> InProcessCompileResult.PartlyWritten e.Message
