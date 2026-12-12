// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

namespace FSharp.Compiler.CodeAnalysis

open System
open System.Collections.Generic
open System.IO
open System.Security.Cryptography
open System.Threading

open Internal.Utilities.Library
open FSharp.Compiler.Diagnostics
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.HotReload
open FSharp.Compiler.HotReload.SessionDelta
open FSharp.Compiler.HotReloadBaseline
open FSharp.Compiler.HotReloadState
open FSharp.Compiler.TypedTree

/// A single structured rude-edit diagnostic surfaced when an edit cannot be applied.
/// The Id is the F#-owned FSHRDL* code.
[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpHotReloadRudeEdit =
    {
        Id: string
        Severity: FSharpDiagnosticSeverity
        Message: string
        SymbolName: string option
    }

[<RequireQualifiedAccess>]
[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpHotReloadError =
    | NoActiveSession
    | NoChanges
    | MissingOutputPath
    | UnsupportedEdit of FSharpHotReloadRudeEdit list
    | CompilationFailed of FSharpDiagnostic[]
    | DeltaEmissionFailed of string

/// File-system operations whose failure behavior is part of the hot reload session contract.
module internal FSharpHotReloadFileSystem =

    [<Literal>]
    let private StableFileMaxTotalWaitMs = 5000

    [<Literal>]
    let private StableFileInitialDelayMs = 25

    [<Literal>]
    let private StableFileMaxBackoffMs = 200

    [<Literal>]
    let private StableFileRequiredStableReads = 2

    /// Waits until an output file has the same timestamp and size on consecutive reads.
    let waitForStableFile path =
        async {
            let mutable totalWaited = 0
            let mutable sleepMillis = StableFileInitialDelayMs
            let mutable stableCount = 0
            let mutable lastWrite = DateTime.MinValue
            let mutable lastSize = -1L

            while totalWaited < StableFileMaxTotalWaitMs
                  && stableCount < StableFileRequiredStableReads do
                let exists = File.Exists path

                let currentWrite =
                    if exists then
                        File.GetLastWriteTimeUtc path
                    else
                        DateTime.MinValue

                let currentSize = if exists then FileInfo(path).Length else -1L

                // A missing path uses the sentinel timestamp and size too, so a file that has not
                // been written yet must not count as stable.
                if exists && currentWrite = lastWrite && currentSize = lastSize then
                    stableCount <- stableCount + 1
                else
                    stableCount <- 0
                    lastWrite <- currentWrite
                    lastSize <- currentSize

                if stableCount < StableFileRequiredStableReads then
                    do! Async.Sleep sleepMillis
                    totalWaited <- totalWaited + sleepMillis
                    sleepMillis <- min StableFileMaxBackoffMs (sleepMillis * 2)
        }

    /// Reads optional debug data, returning None for an ordinary unreadable-file failure.
    let tryReadAllBytes (readAllBytes: string -> byte[]) path =
        try
            Some(readAllBytes path)
        with
        | :? IOException
        | :? UnauthorizedAccessException
        | :? System.Security.SecurityException
        | :? NotSupportedException -> None

    /// A rebuild can replace the DLL before the sibling PDB. Use debug data only from the matching build.
    let tryReadMatchingPdb assemblyBytes (outputPath: string) =
        tryReadAllBytes File.ReadAllBytes (Path.ChangeExtension(outputPath, ".pdb"))
        |> Option.filter (pdbMatchesImage assemblyBytes)

[<System.Flags>]
[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpHotReloadCapability =
    | None = 0
    | Il = 1
    | Metadata = 2
    | PortablePdb = 4
    | MultipleGenerations = 8
    | RuntimeApply = 16

[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpHotReloadCapabilities internal (flags: FSharpHotReloadCapability) =
    member _.Flags = flags
    member _.SupportsIl = flags.HasFlag(FSharpHotReloadCapability.Il)
    member _.SupportsMetadata = flags.HasFlag(FSharpHotReloadCapability.Metadata)
    member _.SupportsPortablePdb = flags.HasFlag(FSharpHotReloadCapability.PortablePdb)

    member _.SupportsMultipleGenerations =
        flags.HasFlag(FSharpHotReloadCapability.MultipleGenerations)

    member _.SupportsRuntimeApply = flags.HasFlag(FSharpHotReloadCapability.RuntimeApply)

    static member internal FromInternalFlags(flags: HotReloadCapabilityFlags) =
        FSharpHotReloadCapabilities(enum<FSharpHotReloadCapability> (int flags))

[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpAddedOrChangedMethodInfo =
    {
        MethodToken: int
        LocalSignatureToken: int
        CodeOffset: int
        CodeLength: int
    }

[<Experimental("This FCS API is experimental and subject to change.")>]
type FSharpHotReloadDelta =
    {
        Metadata: byte[]
        IL: byte[]
        Pdb: byte[] option
        UpdatedTypes: int list
        UpdatedMethods: int list
        /// Runtime capabilities the host must verify before applying this delta.
        RequiredCapabilities: string list
        AddedOrChangedMethods: FSharpAddedOrChangedMethodInfo list
        UserStringUpdates: struct (int * int * string) list
        GenerationId: Guid
        BaseGenerationId: Guid
        SequencePointUpdates: FSharpSequencePointUpdates list
        ActiveStatementUpdates: FSharpActiveStatementRemapResult list
    }

module internal FSharpHotReloadPublicMapping =

    let rudeEdit (diagnostic: RudeEditDiagnostic) : FSharpHotReloadRudeEdit =
        {
            Id = diagnostic.Id
            Severity = diagnostic.Severity
            Message = diagnostic.Message
            SymbolName = diagnostic.SymbolName
        }

    let delta (update: SessionUpdate) : FSharpHotReloadDelta =
        let methods =
            update.AddedOrChangedMethods
            |> List.map (fun info ->
                {
                    MethodToken = info.MethodToken
                    LocalSignatureToken = info.LocalSignatureToken
                    CodeOffset = info.CodeOffset
                    CodeLength = info.CodeLength
                })

        match update.Delta with
        | ValueSome delta ->
            {
                Metadata = Array.copy delta.Metadata
                IL = Array.copy delta.IL
                Pdb = delta.Pdb |> Option.map Array.copy
                UpdatedTypes = delta.UpdatedTypeTokens
                UpdatedMethods = delta.UpdatedMethodTokens
                RequiredCapabilities = delta.RequiredCapabilities |> List.map _.Name
                AddedOrChangedMethods = methods
                UserStringUpdates =
                    delta.UserStringUpdates
                    |> List.map (fun (fresh, token, literal) -> struct (fresh, token, literal))
                GenerationId = delta.GenerationId
                BaseGenerationId = delta.BaseGenerationId
                SequencePointUpdates = update.SequencePointUpdates
                ActiveStatementUpdates = update.ActiveStatementUpdates
            }
        | ValueNone ->
            {
                Metadata = [||]
                IL = [||]
                Pdb = None
                UpdatedTypes = []
                UpdatedMethods = []
                RequiredCapabilities = []
                AddedOrChangedMethods = methods
                UserStringUpdates = []
                GenerationId = Guid.Empty
                BaseGenerationId = Guid.Empty
                SequencePointUpdates = update.SequencePointUpdates
                ActiveStatementUpdates = update.ActiveStatementUpdates
            }

/// <summary>
/// A hot reload (Edit and Continue) session, the F# analogue of Roslyn's <c>DebuggingSession</c>.
/// One instance per host session (a <c>dotnet watch</c> run, a debug session), created with
/// <c>FSharpChecker.CreateHotReloadSession</c>. The session holds the committed state of each
/// project, keyed by <c>FSharpProjectIdentifier</c>, plus session-wide runtime capabilities and
/// active statements. Sessions are independent: disposing one ends only that session.
/// </summary>
[<Experimental("This FCS API is experimental and subject to change.")>]
[<Sealed; AutoSerializable(false)>]
type FSharpHotReloadSession
    internal
    (
        parseAndCheckSnapshot: FSharpProjectSnapshot -> string -> Async<FSharpCheckProjectResults>,
        tryGetOutputPath: FSharpProjectSnapshot -> string option,
        capabilities: EditAndContinueCapabilities
    ) =

    let store = HotReloadSessionStore()
    do store.SetCapabilities capabilities

    // Read once: the checked values of a project that the session added with the opt-in off can already
    // carry an optimization that nothing recorded, which an in-process compile must not start from.
    let compilesInProcess = InProcessCompile.isEnabled ()

    let mutable disposed = 0
    let lifecycleGate = obj ()

    // Output paths given to AddProject, used before the path from the snapshot's options.
    let outputPathOverrides = Dictionary<HotReloadProjectKey, string>()

    let projectKeyOfSnapshot (projectSnapshot: FSharpProjectSnapshot) =
        let identifier = projectSnapshot.Identifier

        // Snapshot identifiers omit long output options. Keep distinct outputs in separate baselines.
        let outputFileName =
            if String.IsNullOrEmpty identifier.OutputFileName then
                tryGetOutputPath projectSnapshot
                |> Option.defaultValue identifier.OutputFileName
            else
                identifier.OutputFileName

        HotReloadProjectKey.Project(identifier.ProjectFileName, outputFileName)

    let resolveOutputPath key projectSnapshot =
        match lock lifecycleGate (fun () -> outputPathOverrides.TryGetValue key) with
        | true, path -> Some path
        | false, _ -> tryGetOutputPath projectSnapshot

    let ensureNotDisposed () =
        if Volatile.Read(&disposed) = 1 then
            raise (ObjectDisposedException(nameof FSharpHotReloadSession))

    let computeTrackedInputs (projectSnapshot: FSharpProjectSnapshot) =
        TrackedInputs.compute projectSnapshot.ProjectFileName projectSnapshot.ProjectConfig.OtherOptions

    let errorDiagnostics (projectResults: FSharpCheckProjectResults) =
        projectResults.Diagnostics
        |> Array.filter (fun diagnostic -> diagnostic.Severity = FSharpDiagnosticSeverity.Error)

    // The unoptimized typed trees keep the identities of user-written members.
    let implementationFiles (projectResults: FSharpCheckProjectResults) =
        let g, _, _, files = projectResults.TypedImplementationFiles

        let files =
            files
            |> List.map (fun file ->
                {
                    ImplFile = file
                    OptimizeDuringCodeGen = fun _ expr -> expr
                })

        g, CheckedAssemblyAfterOptimization files

    // A hot reload compile names closures from the optimized trees, so their identities come from those trees.
    let closureOccurrences (projectSnapshot: FSharpProjectSnapshot) (projectResults: FSharpCheckProjectResults) =
        if
            projectSnapshot.ProjectConfig.OtherOptions
            |> List.contains "--test:HotReloadDeltas"
        then
            let collect () =
                let g, _, _, _, files = projectResults.OptimizedImplementationFiles
                ClosureIdentity.collect g files

            match projectResults.CompilationData with
            // The in-process compile optimized from the checked values, so these trees must too. The values
            // get their state back after the identities are read, for the next compile of an unchanged file.
            | ValueSome data when compilesInProcess ->
                ValueSome(CheckedValues.fromCheckedState data.Signature data.ImplementationFiles collect)
            | _ -> ValueSome(collect ())
        else
            ValueNone

    let observe (image: byte[]) trackedInputs =
        use sha = SHA256.Create()

        {
            ImageHash = sha.ComputeHash image
            TrackedInputs = trackedInputs
        }

    /// Writes the output of a tracked project in process when FSHARP_HOTRELOAD_INPROCESS_COMPILE was set as the
    /// session started. Ok(ValueSome binary): the bytes that the compile wrote. Ok ValueNone: the build supplies
    /// the output.
    let compileInProcess key (projectSnapshot: FSharpProjectSnapshot) projectResults outputPath =
        if not compilesInProcess then
            Ok ValueNone
        elif (store.TryGetSession key).IsNone then
            // An untracked project gets NoActiveSession with its output untouched.
            Error FSharpHotReloadError.NoActiveSession
        else
            let sourceFiles = [ for file in projectSnapshot.SourceFiles -> file.FileName ]
            use _ = Activity.startNoTags "FSharpHotReloadSession.CompileInProcess"

            match InProcessCompile.compile projectResults sourceFiles outputPath with
            | InProcessCompile.InProcessCompileResult.Written binary -> Ok(ValueSome binary)
            | InProcessCompile.InProcessCompileResult.NotWritten _ -> Ok ValueNone
            | InProcessCompile.InProcessCompileResult.Failed errors -> Error(FSharpHotReloadError.CompilationFailed errors)
            | InProcessCompile.InProcessCompileResult.PartlyWritten reason ->
                Error(FSharpHotReloadError.DeltaEmissionFailed $"The output changed during an in-process compile that failed: {reason}")

    /// The external build writes the output.
    let fromBuild (_: FSharpCheckProjectResults) (_: string) : Result<FSharp.Compiler.Driver.WrittenBinary voption, FSharpHotReloadError> =
        Ok ValueNone

    /// Checks the project, lets writeOutput write its output, then reads the output that the check must match.
    let readBuild (projectSnapshot: FSharpProjectSnapshot) opName (outputPath: string option) action writeOutput =
        async {
            match outputPath with
            | None -> return Error FSharpHotReloadError.MissingOutputPath
            | Some outputPath ->
                let! projectResults = parseAndCheckSnapshot projectSnapshot opName
                let errors = errorDiagnostics projectResults

                let written =
                    if projectResults.HasCriticalErrors || errors.Length > 0 then
                        Error(FSharpHotReloadError.CompilationFailed errors)
                    else
                        writeOutput projectResults outputPath

                let read image pdb =
                    let g, files = implementationFiles projectResults

                    let closures =
                        use _ = Activity.startNoTags "FSharpHotReloadSession.ClosureIdentities"
                        closureOccurrences projectSnapshot projectResults

                    Ok(outputPath, g, files, closures, image, pdb)

                match written with
                | Error error -> return Error error
                // The bytes that the in-process compile wrote, which another writer of the files cannot change.
                | Ok(ValueSome(binary: FSharp.Compiler.Driver.WrittenBinary)) -> return read binary.Image (ValueOption.toOption binary.Pdb)
                | Ok ValueNone when not (File.Exists outputPath) ->
                    return Error(FSharpHotReloadError.DeltaEmissionFailed $"Output assembly '{outputPath}' was not found. {action}")
                | Ok ValueNone ->
                    // An external build can still be writing the output.
                    do! FSharpHotReloadFileSystem.waitForStableFile outputPath

                    match FSharpHotReloadFileSystem.tryReadAllBytes File.ReadAllBytes outputPath with
                    | None -> return Error(FSharpHotReloadError.DeltaEmissionFailed $"Failed to read the output assembly '{outputPath}'.")
                    | Some image -> return read image (FSharpHotReloadFileSystem.tryReadMatchingPdb image outputPath)
        }

    /// <summary>
    /// Captures the baseline of one more project (Roslyn: the <c>EmitBaseline</c> of a module of the
    /// debugged process). Build the project before adding it. Adding a project the session already
    /// tracks captures its baseline again. Other projects and the session-wide state do not change.
    /// </summary>
    /// <param name="projectSnapshot">The snapshot describing the project to track.</param>
    /// <param name="outputPath">Overrides the output-assembly path derived from the snapshot's
    /// command-line options; required when the snapshot carries no output option.</param>
    /// <param name="userOpName">An optional string used for tracing compiler operations associated with this request.</param>
    member _.AddProject(projectSnapshot: FSharpProjectSnapshot, ?outputPath: string, ?userOpName: string) =
        async {
            ensureNotDisposed ()
            let opName = defaultArg userOpName "Unknown"

            use _ =
                Activity.start
                    "FSharpHotReloadSession.AddProject"
                    [|
                        Activity.Tags.userOpName, opName
                        Activity.Tags.project, projectSnapshot.ProjectFileName
                    |]

            let key = projectKeyOfSnapshot projectSnapshot

            let resolvedOutputPath =
                outputPath
                |> Option.orElseWith (fun () -> resolveOutputPath key projectSnapshot)

            // An input edited during the capture must count as changed at the next emit.
            let trackedInputs = computeTrackedInputs projectSnapshot

            match!
                readBuild projectSnapshot opName resolvedOutputPath "Build the project before starting a hot reload session." fromBuild
            with
            | Error error -> return Error error
            | Ok(path, _, files, closures, image, pdb) ->
                match tryReadFromAssemblyAndPdbBytes image pdb with
                | None ->
                    return
                        Error(
                            FSharpHotReloadError.DeltaEmissionFailed
                                $"Failed to create hot reload baseline: '{path}' has no readable CLI metadata."
                        )
                | Some baseline ->
                    let generation =
                        {
                            Baseline = baseline
                            SequencePoints = baseline.PortablePdb |> Option.bind (fun _ -> pdb) |> readSequencePoints
                            ImplementationFiles = files
                            Closures = closures
                            Output = observe image trackedInputs
                        }

                    // AddProject completes asynchronously. Dispose must not race the registration.
                    lock lifecycleGate (fun () ->
                        ensureNotDisposed ()

                        if outputPath.IsSome then
                            outputPathOverrides[key] <- path

                        store.AddProject(key, generation))

                    return Ok()
        }

    /// <summary>
    /// Emits a metadata, IL and PDB delta for the project from its rebuilt output, compared with the
    /// project's COMMITTED state. The update stays pending. After the host applies it
    /// (<c>MetadataUpdater.ApplyUpdate</c>), call
    /// <see cref="M:FSharp.Compiler.CodeAnalysis.FSharpHotReloadSession.Commit"/>, otherwise call
    /// <see cref="M:FSharp.Compiler.CodeAnalysis.FSharpHotReloadSession.Discard"/> (Roslyn's
    /// EmitSolutionUpdate, CommitSolutionUpdate and DiscardSolutionUpdate).
    /// Returns <c>NoActiveSession</c> for projects the session does not track.
    /// </summary>
    /// <param name="projectSnapshot">The snapshot describing the edited project.</param>
    /// <param name="userOpName">An optional string used for tracing compiler operations associated with this request.</param>
    member _.EmitDelta(projectSnapshot: FSharpProjectSnapshot, ?userOpName: string) =
        async {
            ensureNotDisposed ()
            let opName = defaultArg userOpName "Unknown"

            use _ =
                Activity.start
                    "FSharpHotReloadSession.EmitDelta"
                    [|
                        Activity.Tags.userOpName, opName
                        Activity.Tags.project, projectSnapshot.ProjectFileName
                    |]

            let key = projectKeyOfSnapshot projectSnapshot
            let trackedInputs = computeTrackedInputs projectSnapshot

            match!
                readBuild
                    projectSnapshot
                    opName
                    (resolveOutputPath key projectSnapshot)
                    "Build the project before emitting a hot reload delta."
                    (compileInProcess key projectSnapshot)
            with
            | Error error -> return Error error
            | Ok(path, g, files, closures, image, pdb) ->
                match store.TryGetSession key with
                | ValueNone -> return Error FSharpHotReloadError.NoActiveSession
                | ValueSome session ->
                    let observed = observe image trackedInputs

                    let result =
                        use _ = Activity.startNoTags "FSharpHotReloadSession.BuildUpdate"

                        try
                            Ok(emit g session files closures image pdb observed (provedClosures closures))
                        with RecoverableException ex ->
                            Error ex.Message

                    match result with
                    | Ok(Ok update) when store.TryStage(key, session.Project.Committed, update.Pending) ->
                        return Ok(FSharpHotReloadPublicMapping.delta update)
                    | Ok(Ok _) ->
                        return
                            Error(
                                FSharpHotReloadError.UnsupportedEdit
                                    [
                                        FSharpHotReloadPublicMapping.rudeEdit (RudeEditDiagnostics.unsupported PendingUpdateMessage)
                                    ]
                            )
                    | Ok(Error HotReloadError.NoChanges) ->
                        // A later edit needs a build newer than this one.
                        store.Absorb(key, session.Project.Committed, observed)
                        return Error FSharpHotReloadError.NoChanges
                    | Ok(Error HotReloadError.StaleOutput) ->
                        return
                            Error(
                                FSharpHotReloadError.DeltaEmissionFailed
                                    $"Output assembly '{path}' did not change after compilation; refusing to emit a delta from stale build output."
                            )
                    | Ok(Error(HotReloadError.UnsupportedEdit diagnostics)) ->
                        return Error(FSharpHotReloadError.UnsupportedEdit(diagnostics |> List.map FSharpHotReloadPublicMapping.rudeEdit))
                    | Error message ->
                        return Error(FSharpHotReloadError.DeltaEmissionFailed $"Failed to emit a hot reload delta: {message}")
        }

    /// <summary>
    /// Commits ALL pending project updates (Roslyn's <c>CommitSolutionUpdate</c>): the runtime
    /// applied them. Does nothing when no update is pending.
    /// </summary>
    member _.Commit() =
        ensureNotDisposed ()
        store.CommitAll()

    /// <summary>
    /// Discards ALL pending project updates (Roslyn's <c>DiscardSolutionUpdate</c>): the host did
    /// not apply them, so the next emit compares with the unchanged committed state.
    /// </summary>
    member _.Discard() =
        ensureNotDisposed ()
        store.DiscardAll()

    /// <summary>
    /// Replaces the session-wide runtime capabilities, for example after the target process
    /// reported its Edit and Continue capabilities. Emitted deltas do not change.
    /// </summary>
    /// <param name="capabilities">Runtime capability names (for example <c>GenericUpdateMethod</c>); unknown names are ignored.</param>
    member _.UpdateCapabilities(capabilities: string seq) =
        ensureNotDisposed ()
        store.SetCapabilities(EditAndContinueCapabilities.Parse capabilities)

    /// <summary>
    /// Replaces the session-wide active statements that the next emit remaps. Pass an empty
    /// sequence to clear them. The host reports the break state before it emits.
    /// </summary>
    member _.SetActiveStatements(activeStatements: FSharpManagedActiveStatementDebugInfo seq) =
        ensureNotDisposed ()
        store.SetActiveStatements(List.ofSeq activeStatements)

    /// <summary>Identifiers of the projects the session tracks.</summary>
    member _.ProjectIdentifiers =
        ensureNotDisposed ()

        store.ProjectKeys
        |> List.map (fun (HotReloadProjectKey.Project(projectFileName, outputFileName)) ->
            ProjectSnapshot.FSharpProjectIdentifier(projectFileName, outputFileName))

    /// The state of a project joined with the session-wide capabilities and active statements.
    member internal _.TryGetProjectView(projectSnapshot: FSharpProjectSnapshot) =
        store.TryGetSession(projectKeyOfSnapshot projectSnapshot)

    /// <summary>Ends the session. Later member calls raise
    /// <see cref="T:System.ObjectDisposedException"/>. Other sessions are unaffected.</summary>
    interface IDisposable with
        member _.Dispose() =
            if Interlocked.Exchange(&disposed, 1) = 0 then
                lock lifecycleGate (fun () ->
                    outputPathOverrides.Clear()
                    store.Clear())
