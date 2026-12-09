// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Writes the output of a hot reload project from the results of its check, in place of an external build.
module internal FSharp.Compiler.HotReload.InProcessCompile

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography

open Internal.Utilities.Library
open FSharp.Compiler
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CompilerConfig
open FSharp.Compiler.CompilerGeneratedNameMapState
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.Driver
open FSharp.Compiler.IO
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

[<RequireQualifiedAccess; NoEquality; NoComparison>]
type InProcessCompileResult =
    /// The compile wrote the output that fsc writes for the same options. The bytes are the ones that the
    /// compile wrote to the files, whatever writes the files later.
    | Written of WrittenBinary
    /// The compile reported errors, the ones that fsc reports for the same input.
    | Failed of FSharpDiagnostic[]
    /// The compile stopped without errors, or did not start, and every output file has the content it had
    /// before, so a build can still supply the output.
    | NotWritten of reason: string
    /// The compile stopped without errors and an output file has other content than before.
    | PartlyWritten of reason: string

/// The content of a file that a compile can write.
[<RequireQualifiedAccess; NoEquality; NoComparison>]
type OutputContent =
    | Missing
    | Hash of sha256: byte[]
    | Unreadable

/// Reads the content of an output file through the file system of the compile. A time and length cannot show
/// that a file kept its content: a coarse file system gives two writes in one tick the same time, and an edit
/// can keep the length. Only a missing file or folder shows that the file is absent: File.Exists also gives
/// false for a file that it cannot read.
let outputContent (path: string) =
    try
        use stream = FileSystem.OpenFileForReadShim path
        use sha256 = SHA256.Create()
        OutputContent.Hash(sha256.ComputeHash stream)
    with
    | :? FileNotFoundException
    | :? DirectoryNotFoundException -> OutputContent.Missing
    | :? IOException
    | :? UnauthorizedAccessException -> OutputContent.Unreadable

/// True when the two reads show the same content. A file that could not be read has no known content.
let sameContent (before: OutputContent) (after: OutputContent) =
    match before, after with
    | OutputContent.Missing, OutputContent.Missing -> true
    | OutputContent.Hash before, OutputContent.Hash after -> before.AsSpan().SequenceEqual(ReadOnlySpan after)
    | _ -> false

/// The files that the phases after type checking write.
let private outputFiles (outputs: CheckedProjectOutputs) =
    [
        outputs.Binary
        yield! Option.toList outputs.Pdb
        yield! Option.toList outputs.ReferenceAssembly
        yield! Option.toList outputs.XmlDoc
    ]
    |> List.distinct

/// The reason that the in-process compile leaves the output to the build, before it writes anything.
let private unsupportedOutput (outputs: CheckedProjectOutputs) =
    let tcConfig = outputs.TcConfig

    match outputs.Pdb with
    // fsc reports an error for a PDB with the name of the binary. Only its file writer compares the names.
    | Some pdb when
        tcConfig.portablePDB
        && not tcConfig.embeddedPDB
        && String.Compare(FileInfo(pdb).FullName, FileInfo(outputs.Binary).FullName, StringComparison.InvariantCulture) = 0
        ->
        ValueSome "The PDB file is the output assembly."
    | _ ->
        if tcConfig.emitMetadataAssembly = MetadataAssemblyGeneration.ReferenceOnly then
            ValueSome "The project writes only a reference assembly."
        elif tcConfig.printSignature || tcConfig.printAllSignatureFiles then
            ValueSome "The project writes signature files."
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
        let diagnostics, logger = capturingLogger data.TcConfig.flatErrors

        let errors () =
            diagnostics
            |> Seq.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)
            |> Seq.toArray

        let outputs =
            use _ = UseBuildPhase BuildPhase.Parameter
            use _ = UseDiagnosticsLogger logger
            DecideCheckedProjectOutputs(data.TcConfig, sourceFiles, outputPath)

        match unsupportedOutput outputs with
        | ValueSome reason -> InProcessCompileResult.NotWritten reason
        | ValueNone when (errors ()).Length > 0 -> InProcessCompileResult.Failed(errors ())
        | ValueNone ->
            let files = outputFiles outputs

            // fsc adds the assembly attributes to the contents of the CCU, so the compile takes a copy.
            let generatedCcu =
                Construct.NewCcuContents ILScopeRef.Local range0 data.ThisCcu.AssemblyName data.Signature
                |> data.ThisCcu.CloneWithFinalizedContents

            let owner = data.TcGlobals.CompilerGlobalState.Value :> obj

            let struct (before, compiled) =
                withCheckedValues data (fun () ->
                    let before = files |> List.map outputContent

                    // The checks of these TcGlobals share its naming state, so the compile's flow takes fresh state,
                    // as a compile in fsc does, while the checks keep theirs.
                    let scope = installCompilerGeneratedNameScope owner

                    let compiled =
                        try
                            use _ = scope.EnterCompileFlow()
                            use _ = UseBuildPhase BuildPhase.CodeGen
                            use _ = UseDiagnosticsLogger logger

                            try
                                Ok(
                                    CompileFromCheckedProject(
                                        CompilationThreadToken(),
                                        outputs,
                                        data.TcGlobals,
                                        data.TcImports,
                                        generatedCcu,
                                        data.ImplementationFiles,
                                        data.TopAttributes,
                                        sourceFiles,
                                        logger,
                                        StopProcessingExiter()
                                    )
                                )
                            with RecoverableException e ->
                                Result.Error e.Message
                        finally
                            removeCompilerGeneratedNameScope owner scope
                            // A hot reload compile installs closure names that a later compile must not take.
                            ClosureNameAllocationState.removeClosureNameState owner

                    struct (before, compiled))

            let errors = errors ()

            let unwritten reason =
                if List.forall2 sameContent before (files |> List.map outputContent) then
                    InProcessCompileResult.NotWritten reason
                else
                    InProcessCompileResult.PartlyWritten reason

            match compiled with
            | _ when errors.Length > 0 -> InProcessCompileResult.Failed errors
            | Ok(ValueSome binary) -> InProcessCompileResult.Written binary
            | Ok ValueNone -> unwritten "The compile wrote no binary."
            | Result.Error reason -> unwritten reason
