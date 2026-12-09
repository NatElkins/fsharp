// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

module internal FSharp.Compiler.Driver

open Internal.Utilities.Library
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.AbstractIL.ILBinaryReader
open FSharp.Compiler.CompilerConfig
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.CompilerImports
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.TcGlobals

/// DiagnosticLoggers can be sensitive to the TcConfig flags. During the checking
/// of the flags themselves we have to create temporary loggers, until the full configuration is
/// available.
type IDiagnosticsLoggerProvider =
    abstract CreateLogger: tcConfigB: TcConfigBuilder * exiter: Exiter -> DiagnosticsLogger

/// The default DiagnosticsLoggerProvider implementation, reporting messages to the Console up to the maxerrors maximum
type ConsoleLoggerProvider =
    new: unit -> ConsoleLoggerProvider
    interface IDiagnosticsLoggerProvider

/// An diagnostic logger that reports errors up to some maximum, notifying the exiter when that maximum is reached
///
/// Used only in LegacyHostedCompilerForTesting
[<AbstractClass>]
type DiagnosticsLoggerUpToMaxErrors =
    inherit DiagnosticsLogger
    new: tcConfigB: TcConfigBuilder * exiter: Exiter * nameForDebugging: string -> DiagnosticsLoggerUpToMaxErrors

    /// Called when a diagnostic occurs
    abstract HandleIssue: tcConfig: TcConfig * diagnostic: PhasedDiagnostic * severity: FSharpDiagnosticSeverity -> unit

    /// Called when 'too many errors' has occurred
    abstract HandleTooManyErrors: text: string -> unit

    override ErrorCount: int

    override DiagnosticSink: diagnostic: PhasedDiagnostic -> unit

/// The main (non-incremental) compilation entry point used by fsc.exe
val CompileFromCommandLineArguments:
    ctok: CompilationThreadToken *
    argv: string[] *
    legacyReferenceResolver: LegacyReferenceResolver *
    bannerAlreadyPrinted: bool *
    reduceMemoryUsage: ReduceMemoryFlag *
    defaultCopyFSharpCore: CopyFSharpCoreFlag *
    exiter: Exiter *
    loggerProvider: IDiagnosticsLoggerProvider *
    tcImportsCapture: (TcImports -> unit) option *
    dynamicAssemblyCreator: (TcConfig * TcGlobals * string * ILModuleDef -> unit) option ->
        unit

/// The image and the separate PDB that a compile wrote to their files.
[<NoEquality; NoComparison>]
type WrittenBinary =
    {
        Image: byte[]
        /// ValueNone when the compile wrote no separate PDB file.
        Pdb: byte[] voption
    }

/// The configuration and the output names of a compile of a project that FCS has already checked.
[<NoEquality; NoComparison>]
type CheckedProjectOutputs =
    {
        TcConfig: TcConfig
        /// The binary as fsc names it, which can be relative to the project folder.
        OutFile: string
        /// The PDB as fsc names it, which is a file of its own unless the binary embeds it.
        PdbFile: string option
    }

    /// The binary, as main6 makes its name absolute.
    member Binary: string

    /// The PDB, as main6 makes its name absolute.
    member Pdb: string option

    /// The reference assembly, with a relative name taken in the project folder.
    member ReferenceAssembly: string option

    /// The XML documentation file, as main2 makes its name absolute.
    member XmlDoc: string option

/// Decides the outputs that fsc writes for outfile, as it decides them for the options of the check.
val DecideCheckedProjectOutputs:
    tcConfig: TcConfig * sourceFiles: string list * outfile: string -> CheckedProjectOutputs

/// Writes the outputs of a project that FCS has already checked, through the phases that fsc runs after
/// type checking, and returns the bytes of the binary and its PDB, or ValueNone when the options write only a
/// reference assembly. main2 adds the assembly attributes to the contents of generatedCcu, so the caller passes a
/// CCU of its own.
val CompileFromCheckedProject:
    ctok: CompilationThreadToken *
    outputs: CheckedProjectOutputs *
    tcGlobals: TcGlobals *
    tcImports: TcImports *
    generatedCcu: FSharp.Compiler.TypedTree.CcuThunk *
    typedImplFiles: FSharp.Compiler.TypedTree.CheckedImplFile list *
    topAttrs: FSharp.Compiler.CheckDeclarations.TopAttribs *
    sourceFiles: string list *
    diagnosticsLogger: DiagnosticsLogger *
    exiter: Exiter ->
        WrittenBinary voption

/// Read the parallelReferenceResolution flag from environment variables
val internal getParallelReferenceResolutionFromEnvironment: unit -> ParallelReferenceResolution option
