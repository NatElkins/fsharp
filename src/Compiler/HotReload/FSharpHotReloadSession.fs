// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

namespace FSharp.Compiler.CodeAnalysis

open System
open System.Collections.Generic
open System.Security.Cryptography
open System.Threading
open System.Threading.Tasks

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

        let delta = update.Delta

        {
            Metadata = Array.copy delta.Metadata
            IL = Array.copy delta.IL
            Pdb = delta.Pdb |> Option.map Array.copy
            UpdatedTypes = delta.UpdatedTypeTokens
            UpdatedMethods = delta.UpdatedMethodTokens
            RequiredCapabilities = delta.RequiredCapabilities |> List.map string
            AddedOrChangedMethods = methods
            UserStringUpdates =
                delta.UserStringUpdates
                |> List.map (fun (fresh, token, literal) -> struct (fresh, token, literal))
            GenerationId = delta.GenerationId
            BaseGenerationId = delta.BaseGenerationId
        }

/// <summary>
/// A hot reload (Edit and Continue) session, the F# analogue of Roslyn's <c>DebuggingSession</c>.
/// One instance per host session (a <c>dotnet watch</c> run, a debug session), created with
/// <c>FSharpChecker.CreateHotReloadSession</c>. The session holds the committed state of each
/// project, keyed by <c>FSharpProjectIdentifier</c>, plus session-wide runtime capabilities.
/// Mutating operations on a session run one at a time.
/// Sessions are independent: disposing one ends only that session.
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

    let mutable disposed = 0
    let operationGate = new SemaphoreSlim(1, 1)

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
        match outputPathOverrides.TryGetValue key with
        | true, path -> Some path
        | false, _ -> tryGetOutputPath projectSnapshot

    let ensureNotDisposed () =
        if Volatile.Read(&disposed) = 1 then
            raise (ObjectDisposedException(nameof FSharpHotReloadSession))

    // Store mutations are atomic, but a session operation also reads the build and computes a delta.
    // Serialize those operations so commit or discard cannot finish before an earlier emit stages its update.
    let runSerializedAsync (operation: Async<'T>) =
        async {
            ensureNotDisposed ()
            let! cancellationToken = Async.CancellationToken
            let mutable acquisition = ValueNone

            try
                let pending = operationGate.WaitAsync(cancellationToken)
                acquisition <- ValueSome pending
                do! Async.AwaitTask pending
                ensureNotDisposed ()
                let! result = operation
                ensureNotDisposed ()
                return result
            finally
                match acquisition with
                | ValueNone -> ()
                | ValueSome acquisition ->
                    // Cancellation can interrupt Async.AwaitTask even after the semaphore grants the permit.
                    // Release a successful acquisition, including one that completes during cancellation.
                    match acquisition.Status with
                    | TaskStatus.RanToCompletion -> operationGate.Release() |> ignore
                    | TaskStatus.Canceled
                    | TaskStatus.Faulted -> ()
                    | _ ->
                        acquisition.ContinueWith(
                            Action<Task>(fun _ -> operationGate.Release() |> ignore),
                            CancellationToken.None,
                            TaskContinuationOptions.OnlyOnRanToCompletion
                            ||| TaskContinuationOptions.ExecuteSynchronously,
                            TaskScheduler.Default
                        )
                        |> ignore
        }

    let runSerialized (operation: unit -> 'T) =
        ensureNotDisposed ()
        operationGate.Wait()

        try
            ensureNotDisposed ()
            operation ()
        finally
            operationGate.Release() |> ignore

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

    let observe (image: byte[]) trackedInputs =
        use sha = SHA256.Create()

        {
            ImageHash = sha.ComputeHash image
            TrackedInputs = trackedInputs
        }

    /// Compiles the project, then reads the build output that the compile must match.
    let readBuild (projectSnapshot: FSharpProjectSnapshot) opName (outputPath: string option) action =
        async {
            match outputPath with
            | None -> return Error FSharpHotReloadError.MissingOutputPath
            | Some outputPath ->
                let! projectResults = parseAndCheckSnapshot projectSnapshot opName
                let errors = errorDiagnostics projectResults

                if projectResults.HasCriticalErrors || errors.Length > 0 then
                    return Error(FSharpHotReloadError.CompilationFailed errors)
                else
                    match! BuildOutput.read outputPath with
                    | Error BuildOutput.ReadError.Missing ->
                        return Error(FSharpHotReloadError.DeltaEmissionFailed $"Output assembly '{outputPath}' was not found. {action}")
                    | Error BuildOutput.ReadError.Unstable ->
                        return
                            Error(
                                FSharpHotReloadError.DeltaEmissionFailed
                                    $"Output assembly '{outputPath}' kept changing. Let the build finish, then try again."
                            )
                    | Error BuildOutput.ReadError.Unreadable ->
                        return Error(FSharpHotReloadError.DeltaEmissionFailed $"Failed to read the output assembly '{outputPath}'.")
                    | Ok output ->
                        let g, files = implementationFiles projectResults
                        return Ok(outputPath, g, files, output.Image, output.Pdb)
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

            match! readBuild projectSnapshot opName resolvedOutputPath "Build the project before starting a hot reload session." with
            | Error error -> return Error error
            | Ok(path, _, files, image, pdb) ->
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
                            Output = observe image trackedInputs
                        }

                    ensureNotDisposed ()

                    if outputPath.IsSome then
                        outputPathOverrides[key] <- path

                    store.AddProject(key, generation)
                    return Ok()
        }
        |> runSerializedAsync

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
            with
            | Error error -> return Error error
            | Ok(path, g, files, image, pdb) ->
                match store.TryGetSession key with
                | ValueNone -> return Error FSharpHotReloadError.NoActiveSession
                | ValueSome session ->
                    let observed = observe image trackedInputs

                    let result =
                        try
                            Ok(emit g session files image pdb observed)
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
        |> runSerializedAsync

    /// <summary>
    /// Commits ALL pending project updates (Roslyn's <c>CommitSolutionUpdate</c>): the runtime
    /// applied them. Does nothing when no update is pending.
    /// </summary>
    member _.Commit() = runSerialized store.CommitAll

    /// <summary>
    /// Discards ALL pending project updates (Roslyn's <c>DiscardSolutionUpdate</c>): the host did
    /// not apply them, so the next emit compares with the unchanged committed state.
    /// </summary>
    member _.Discard() = runSerialized store.DiscardAll

    /// <summary>
    /// Replaces the session-wide runtime capabilities, for example after the target process
    /// reported its Edit and Continue capabilities. Emitted deltas do not change.
    /// </summary>
    /// <param name="capabilities">Runtime capability names (for example <c>GenericUpdateMethod</c>); unknown names are ignored.</param>
    member _.UpdateCapabilities(capabilities: string seq) =
        runSerialized (fun () -> store.SetCapabilities(EditAndContinueCapabilities.Parse capabilities))

    /// <summary>Identifiers of the projects the session tracks.</summary>
    member _.ProjectIdentifiers =
        ensureNotDisposed ()

        store.ProjectKeys
        |> List.map (fun (HotReloadProjectKey.Project(projectFileName, outputFileName)) ->
            ProjectSnapshot.FSharpProjectIdentifier(projectFileName, outputFileName))

    /// The state of a project joined with the session-wide capabilities.
    member internal _.TryGetProjectView(projectSnapshot: FSharpProjectSnapshot) =
        store.TryGetSession(projectKeyOfSnapshot projectSnapshot)

    /// <summary>Ends the session. Later member calls raise
    /// <see cref="T:System.ObjectDisposedException"/>. Other sessions are unaffected.</summary>
    interface IDisposable with
        member _.Dispose() =
            if Interlocked.Exchange(&disposed, 1) = 0 then
                operationGate.Wait()

                try
                    outputPathOverrides.Clear()
                    store.Clear()
                finally
                    // Queued requests must still acquire the gate and observe disposal.
                    operationGate.Release() |> ignore
