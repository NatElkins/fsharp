module internal FSharp.Compiler.CompilerGeneratedNameMapState

open System
open System.Collections.Concurrent
open System.Runtime.CompilerServices
open System.Threading

/// Minimal abstraction for compiler-generated name replay/state.
/// Implementations can be hot-reload aware without coupling core compiler paths
/// to a concrete synthesized-name map type.
type ICompilerGeneratedNameMap =
    /// Resets allocation cursors so the next serialized code-generation pass replays the snapshot from its first slot.
    abstract BeginSession: unit -> unit

    /// Returns the next name in deterministic encounter order for this basic name.
    /// Consumers must serialize code generation while a map is installed: synchronization prevents data races,
    /// but concurrent callers cannot make encounter order independent of thread scheduling.
    abstract GetOrAddName: basicName: string -> string

    /// Captures the names in allocation order, grouped by normalized basic name.
    abstract Snapshot: seq<struct (string * string[])>

    /// Replaces the current replay state with a previously captured allocation-order snapshot.
    abstract LoadSnapshot: snapshot: seq<struct (string * string[])> -> unit

/// The occurrence counters of a name generator, by basic name and file index.
type NameCounters = ConcurrentDictionary<struct (string * int), int ref>

/// The names of a stable name generator, by basic name and value stamp.
type StableNames = ConcurrentDictionary<string * int64, Lazy<string>>

/// The name state of one compile that runs in a process that checks with the same CompilerGlobalState.
/// The compile's flow gets its own occurrence counters, stable names and map, so it gives the names that a
/// fresh compile gives. Every other flow, such as a check that runs at the same time, keeps the shared state
/// and the map that was installed before, so it neither changes the compile's names nor sees them.
[<Sealed>]
type CompilerGeneratedNameScope(sharedMap: ICompilerGeneratedNameMap option) =
    let onCompileFlow = AsyncLocal<bool>()
    let counters = ConditionalWeakTable<NameCounters, NameCounters>()
    let stableNames = ConditionalWeakTable<StableNames, StableNames>()

    [<VolatileField>]
    let mutable sharedMap = sharedMap

    [<VolatileField>]
    let mutable compileMap = None

    /// The map that the calling flow sees.
    member _.Map = if onCompileFlow.Value then compileMap else sharedMap

    member _.SetMap(map: ICompilerGeneratedNameMap option) =
        if onCompileFlow.Value then
            compileMap <- map
        else
            sharedMap <- map

    /// The map that flows other than the compile's see.
    member _.SharedMap = sharedMap

    /// The counters that the calling flow uses in place of a generator's shared counters.
    member _.Counters(shared: NameCounters) =
        if onCompileFlow.Value then
            counters.GetValue(shared, fun _ -> NameCounters(max Environment.ProcessorCount 1, 127))
        else
            shared

    /// The stable names that the calling flow uses in place of a generator's shared names. Another caller can ask
    /// for the name of one of the compile's values while it runs, so the compile keeps its names apart.
    member _.StableNames(shared: StableNames) =
        if onCompileFlow.Value then
            stableNames.GetValue(shared, fun _ -> StableNames(max Environment.ProcessorCount 1, 127))
        else
            shared

    /// Makes the calling flow, and the tasks it starts, the compile's flow until the result is disposed.
    member _.EnterCompileFlow() =
        onCompileFlow.Value <- true

        { new IDisposable with
            member _.Dispose() = onCompileFlow.Value <- false
        }

    // A name generator asks the scope for the map of the calling flow first. Code that takes the map
    // directly gets the map of its flow through tryGetCompilerGeneratedNameMap.
    interface ICompilerGeneratedNameMap with
        member this.BeginSession() = this.Map.Value.BeginSession()
        member this.GetOrAddName(basicName) = this.Map.Value.GetOrAddName basicName
        member this.Snapshot = this.Map.Value.Snapshot
        member this.LoadSnapshot(snapshot) = this.Map.Value.LoadSnapshot snapshot

// Keep optional name-map state external to CompilerGlobalState so core signatures can remain stable.
type private NameMapHolder() =
    // Reads vastly outnumber writes. Installs happen at most a handful of times per
    // compile, so the slot is a single volatile field rather than a lock-guarded one.
    // Reference reads and writes are atomic, and the volatile semantics preserve the
    // visibility ordering the lock provided.
    [<VolatileField>]
    let mutable current: ICompilerGeneratedNameMap option = None

    member _.TryGet() = current
    member _.Set(value: ICompilerGeneratedNameMap option) = current <- value

let private holders = ConditionalWeakTable<obj, NameMapHolder>()

let private getOrCreateHolder (owner: obj) =
    holders.GetValue(owner, fun _ -> NameMapHolder())

/// Pure read: never inserts, so a compile that never installs a map pays a single
/// failed weak-table lookup.
let private tryGetHolder (owner: obj) =
    match holders.TryGetValue owner with
    | true, holder -> Some holder
    | _ -> None

let tryGetCompilerGeneratedNameMap (owner: obj) =
    match tryGetHolder owner with
    | Some holder ->
        match holder.TryGet() with
        | Some(:? CompilerGeneratedNameScope as scope) -> scope.Map
        | map -> map
    | None -> None

/// A reader for the owner's name-map slot. The holder is resolved exactly once here
/// and captured by the returned closure, so each generated name costs a single
/// volatile field read rather than a ConditionalWeakTable probe and lock.
///
/// The holder is created eagerly on purpose: the emit hook can install the map later
/// in the compile, after CompilerGlobalState and therefore this accessor have been
/// constructed, and it installs through the same owner. Pre-creating the holder means
/// that later install mutates the object this closure captured, so the map is observed.
let getCompilerGeneratedNameMapAccessor (owner: obj) : unit -> ICompilerGeneratedNameMap option =
    let holder = getOrCreateHolder owner
    fun () -> holder.TryGet()

/// Sets the owner's map, or the map of the calling flow while a scope is installed.
let setCompilerGeneratedNameMapOpt (owner: obj) (map: ICompilerGeneratedNameMap option) =
    let holder = getOrCreateHolder owner

    match holder.TryGet() with
    | Some(:? CompilerGeneratedNameScope as scope) -> scope.SetMap map
    | _ -> holder.Set(map)

let setCompilerGeneratedNameMap (owner: obj) (map: ICompilerGeneratedNameMap) =
    setCompilerGeneratedNameMapOpt owner (Some map)

let clearCompilerGeneratedNameMap (owner: obj) =
    setCompilerGeneratedNameMapOpt owner None

/// Installs a name scope for one compile on the owner. The caller runs one compile at a time on the owner
/// and removes the scope with removeCompilerGeneratedNameScope.
let installCompilerGeneratedNameScope (owner: obj) =
    let holder = getOrCreateHolder owner
    let scope = CompilerGeneratedNameScope(holder.TryGet())
    holder.Set(Some(scope :> ICompilerGeneratedNameMap))
    scope

/// Removes the scope, and gives the owner back the map that the other flows saw.
let removeCompilerGeneratedNameScope (owner: obj) (scope: CompilerGeneratedNameScope) =
    (getOrCreateHolder owner).Set(scope.SharedMap)
