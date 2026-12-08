module internal FSharp.Compiler.HotReloadState

open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.HotReload
open FSharp.Compiler.HotReload.SequencePoints
open FSharp.Compiler.HotReload.TrackedInputs
open FSharp.Compiler.HotReloadBaseline
open FSharp.Compiler.TypedTree

/// <summary>
/// Identity of a project in a hot reload session. It mirrors <c>FSharpProjectIdentifier</c>,
/// which FSharpProjectSnapshot.fs defines later in the compilation order.
/// </summary>
[<RequireQualifiedAccess>]
type HotReloadProjectKey = Project of projectFileName: string * outputFileName: string

/// The build output an emit read: the hash of the output image and the non-source inputs of the
/// compilation. An edit with an unchanged hash came from a stale build.
type ObservedOutput =
    {
        ImageHash: byte[]
        TrackedInputs: TrackedInput list
    }

/// <summary>
/// What a project's next edit is compared with: the running module's baseline, the sequence points
/// the debugger holds for it, the typed implementation files of its source, and the build output
/// that produced them.
/// </summary>
type HotReloadProjectGeneration =
    {
        Baseline: FSharpEmitBaseline
        /// Sequence points of the running module, by MethodDef token.
        SequencePoints: Map<int, MethodSequencePoints>
        ImplementationFiles: CheckedAssemblyAfterOptimization
        /// The closures of a project built with --test:HotReloadDeltas, ValueNone otherwise.
        Closures: ClosureIdentity.ClosureOccurrences voption
        Output: ObservedOutput
    }

/// <summary>
/// One project of a session, the F# analogue of a Roslyn project baseline. A pending generation
/// is an update the host has not yet applied or rejected. A debugger line update keeps the
/// committed baseline, so it consumes no generation.
/// </summary>
type HotReloadProjectState =
    {
        Committed: HotReloadProjectGeneration
        Pending: HotReloadProjectGeneration option
    }

/// A project's state joined with the session-wide runtime capabilities and active statements.
type HotReloadSession =
    {
        Project: HotReloadProjectState
        Capabilities: EditAndContinueCapabilities
        /// The debugger's active statements in this project's module.
        ActiveStatements: FSharpManagedActiveStatementDebugInfo list
    }

/// <summary>
/// Per-session storage: the state of each project plus the session-wide runtime capabilities and
/// active statements. Commit and discard act on every pending project update together, like
/// Roslyn's solution-wide <c>CommitSolutionUpdate</c>.
/// </summary>
type internal HotReloadSessionStore() =

    let gate = obj ()
    let mutable projects: Map<HotReloadProjectKey, HotReloadProjectState> = Map.empty
    let mutable capabilities = EditAndContinueCapabilities.BaselineOnly
    let mutable activeStatements: FSharpManagedActiveStatementDebugInfo list = []

    /// Adds a project, or recaptures one the session already holds. Other projects keep their state.
    member _.AddProject(key, generation: HotReloadProjectGeneration) =
        lock gate (fun () ->
            projects <-
                Map.add
                    key
                    {
                        Committed = generation
                        Pending = None
                    }
                    projects)

    member _.Clear() =
        lock gate (fun () -> projects <- Map.empty)

    member _.ProjectKeys = lock gate (fun () -> projects.Keys |> Seq.toList)

    member _.TryGetSession key =
        lock gate (fun () ->
            match Map.tryFind key projects with
            | Some project ->
                let moduleId = project.Committed.Baseline.ModuleId

                ValueSome
                    {
                        Project = project
                        Capabilities = capabilities
                        ActiveStatements =
                            activeStatements
                            |> List.filter (fun statement -> statement.ActiveInstruction.Method.ModuleId = moduleId)
                    }
            | None -> ValueNone)

    member _.SetCapabilities value =
        lock gate (fun () -> capabilities <- value)

    member _.SetActiveStatements value =
        lock gate (fun () -> activeStatements <- value)

    /// Stages an update computed from the committed generation basedOn. Fails when the project
    /// already holds a pending update, or its committed generation changed since.
    member _.TryStage(key, basedOn: HotReloadProjectGeneration, generation: HotReloadProjectGeneration) =
        lock gate (fun () ->
            match Map.tryFind key projects with
            | Some {
                       Committed = committed
                       Pending = None
                   } when obj.ReferenceEquals(committed, basedOn) ->
                projects <-
                    Map.add
                        key
                        {
                            Committed = committed
                            Pending = Some generation
                        }
                        projects

                true
            | _ -> false)

    /// Records build output that left the running code unchanged, so a later edit compares with it.
    member _.Absorb(key, basedOn: HotReloadProjectGeneration, output: ObservedOutput) =
        lock gate (fun () ->
            match Map.tryFind key projects with
            | Some state when obj.ReferenceEquals(state.Committed, basedOn) ->
                projects <-
                    Map.add
                        key
                        { state with
                            Committed = { basedOn with Output = output }
                        }
                        projects
            | _ -> ())

    /// Commits every pending project update: the host applied them all.
    member _.CommitAll() =
        lock gate (fun () ->
            projects <-
                projects
                |> Map.map (fun _ state ->
                    match state.Pending with
                    | Some pending -> { Committed = pending; Pending = None }
                    | None -> state))

    /// Discards every pending project update: the host applied none of them.
    member _.DiscardAll() =
        lock gate (fun () -> projects <- projects |> Map.map (fun _ state -> { state with Pending = None }))
