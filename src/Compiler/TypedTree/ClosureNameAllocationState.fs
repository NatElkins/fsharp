// Copyright (c) Microsoft Corporation. All Rights Reserved.

/// Closure naming state of a hot reload compile. A CompilerGlobalState owns its state through a
/// weak table. A compile without hot reload never creates any, and IlxGen looks it up once per
/// code generation run.
module internal FSharp.Compiler.ClosureNameAllocationState

open System.Collections.Generic
open System.Runtime.CompilerServices

/// The closure names that hot reload assigns by lambda stamp, and the names IlxGen emitted.
/// IlxGen is sequential under hot reload, but the lock keeps the state safe for any caller.
[<Sealed>]
type ClosureNameStateHolder(assignedNamesByStamp: Map<int64, string>) =
    let syncRoot = obj ()
    let emittedNamesByStamp = Dictionary<int64, string>()

    member _.TryGetAssignedName(stamp: int64) =
        match assignedNamesByStamp.TryGetValue stamp with
        | true, name -> ValueSome name
        | _ -> ValueNone

    member _.RecordEmittedName(stamp: int64, name: string) =
        lock syncRoot (fun () -> emittedNamesByStamp[stamp] <- name)

    member _.EmittedNames() =
        lock syncRoot (fun () ->
            emittedNamesByStamp
            |> Seq.map (fun (KeyValue(stamp, name)) -> stamp, name)
            |> Map.ofSeq)

let private holders = ConditionalWeakTable<obj, ClosureNameStateHolder>()

/// A pure read, so a compile without hot reload pays one failed lookup per code generation run.
let tryGetClosureNameState (owner: obj) =
    match holders.TryGetValue owner with
    | true, holder -> ValueSome holder
    | _ -> ValueNone

/// Installs the assigned names for the owner's next code generation run.
let installClosureNameState (owner: obj) (assignedNamesByStamp: Map<int64, string>) =
    let holder = ClosureNameStateHolder(assignedNamesByStamp)
    // netstandard2.0 has no ConditionalWeakTable.AddOrUpdate.
    holders.Remove owner |> ignore
    holders.Add(owner, holder)
    holder
