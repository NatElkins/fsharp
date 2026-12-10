// Copyright (c) Microsoft Corporation. All Rights Reserved.

/// Closure naming state of a hot reload compile. A CompilerGlobalState owns its state through a
/// weak table. A compile without hot reload never creates any, and IlxGen looks it up once per
/// code generation run.
module internal FSharp.Compiler.ClosureNameAllocationState

open System
open System.Collections.Generic
open System.Runtime.CompilerServices

open FSharp.Compiler.AbstractIL.IL

/// The closure names that hot reload assigns by lambda stamp, the names IlxGen emitted, and the
/// state machines it lowered. IlxGen is sequential under hot reload, but the lock keeps the state
/// safe for any caller. declaredTypeNames holds the qualified IL names of the types that the source
/// declares.
[<Sealed>]
type ClosureNameStateHolder(assignedNamesByStamp: Map<int64, string>, declaredTypeNames: HashSet<string>) =
    let syncRoot = obj ()
    let emittedNamesByStamp = Dictionary<int64, string>()
    let stateMachinesByMethodName = Dictionary<string, int list>(StringComparer.Ordinal)

    member _.TryGetAssignedName(stamp: int64) =
        match assignedNamesByStamp.TryGetValue stamp with
        | true, name -> ValueSome name
        | _ -> ValueNone

    /// Whether the source declares a type with this reference. A closure cannot take its name.
    member _.IsDeclaredType(typeRef: ILTypeRef) =
        declaredTypeNames.Contains typeRef.BasicQualifiedName

    member _.RecordEmittedName(stamp: int64, name: string) =
        lock syncRoot (fun () -> emittedNamesByStamp[stamp] <- name)

    member _.EmittedNames() =
        lock syncRoot (fun () ->
            emittedNamesByStamp
            |> Seq.map (fun (KeyValue(stamp, name)) -> stamp, name)
            |> Map.ofSeq)

    /// Records a state machine that the IL method of the given name starts.
    member _.RecordStateMachine(methodName: string, resumePointCount: int) =
        lock syncRoot (fun () ->
            stateMachinesByMethodName[methodName] <-
                match stateMachinesByMethodName.TryGetValue methodName with
                | true, counts -> resumePointCount :: counts
                | _ -> [ resumePointCount ])

    /// The resume point count of each state machine, by the name of the IL method that starts it.
    member _.StateMachines() =
        lock syncRoot (fun () ->
            stateMachinesByMethodName
            |> Seq.map (fun (KeyValue(methodName, counts)) -> methodName, counts)
            |> Map.ofSeq)

let private holders = ConditionalWeakTable<obj, ClosureNameStateHolder>()

/// A pure read, so a compile without hot reload pays one failed lookup per code generation run.
let tryGetClosureNameState (owner: obj) =
    match holders.TryGetValue owner with
    | true, holder -> ValueSome holder
    | _ -> ValueNone

/// Installs the assigned names for the owner's next code generation run.
let installClosureNameState (owner: obj) (assignedNamesByStamp: Map<int64, string>) (declaredTypeNames: HashSet<string>) =
    let holder = ClosureNameStateHolder(assignedNamesByStamp, declaredTypeNames)
    // netstandard2.0 has no ConditionalWeakTable.AddOrUpdate.
    holders.Remove owner |> ignore
    holders.Add(owner, holder)
    holder
