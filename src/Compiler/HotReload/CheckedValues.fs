// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// The state that the optimizer and code generation write on the values of a checked project, kept for
/// compiles that run in process on trees that the checker reuses.
module internal FSharp.Compiler.HotReload.CheckedValues

open System
open System.Collections.Generic
open System.Runtime.CompilerServices

open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps.ExprFolding

/// A true value ("1" or "true") makes a hot reload session compile the output in process.
[<Literal>]
let EnvironmentVariable = "FSHARP_HOTRELOAD_INPROCESS_COMPILE"

let inProcessCompileEnabled () =
    match Environment.GetEnvironmentVariable EnvironmentVariable with
    | null -> false
    | value ->
        String.Equals(value, "1", StringComparison.Ordinal)
        || String.Equals(value, "true", StringComparison.OrdinalIgnoreCase)

/// The fields of a value that the optimizer and code generation set (Val.SetMakesNoCriticalTailcalls,
/// SetInlineInfo, SetIsCompilerGenerated, SetLogicalName, SetValReprInfo).
[<NoEquality; NoComparison>]
type private ValueState =
    {
        Flags: ValFlags
        LogicalName: string
        ReprInfo: ValReprInfo option
    }

let private read (value: Val) =
    {
        Flags = value.val_flags
        LogicalName = value.val_logical_name
        ReprInfo = value.ValReprInfo
    }

let private write (value: Val) (state: ValueState) =
    // A check of a later file marks the value referenced. The mark belongs to the checks, so it stays.
    value.val_flags <-
        if value.val_flags.HasBeenReferenced then
            state.Flags.WithHasBeenReferenced
        else
            state.Flags

    value.val_logical_name <- state.LogicalName

    // SetValReprInfo None allocates the optional data of a value that has none.
    if not (obj.ReferenceEquals(value.ValReprInfo, state.ReprInfo)) then
        value.SetValReprInfo state.ReprInfo

/// The state of each value as the check left it, read the first time an optimization or compile met it.
let private checkedStates = ConditionalWeakTable<Val, ValueState>()

let private readChecked =
    ConditionalWeakTable<Val, ValueState>.CreateValueCallback read

/// One in-process compile or optimization of checked trees at a time in the process: they write the same
/// values, and code generation uses the naming state of the TcGlobals that the checker shares.
let private gate = obj ()

let rec private signatureValues (signature: ModuleOrNamespaceType) =
    seq {
        yield! signature.AllValsAndMembers

        for entity in signature.ModuleAndNamespaceDefinitions do
            yield! signatureValues entity.ModuleOrNamespaceType
    }

/// The values that the project defines: those of its signature and those of each binding in its files.
let private projectValues (signature: ModuleOrNamespaceType) (files: CheckedImplFile list) =
    let values = HashSet<Val>(HashIdentity.Reference)

    for value in signatureValues signature do
        values.Add value |> ignore

    let folder =
        { ExprFolder0 with
            valBindingSiteIntercept = fun () (_, value) -> values.Add value |> ignore
        }

    for file in files do
        FoldImplFile folder () file

    Seq.toArray values

/// Runs action on the values of a checked project, one action at a time in the process. Each value starts from
/// the state that the check left, as in fsc, which pickles the signature before it optimizes. Each value ends
/// with the state it had before, so a caller that kept optimized trees of the project still sees its own state.
let fromCheckedState (signature: ModuleOrNamespaceType) (files: CheckedImplFile list) (action: unit -> 'T) =
    lock gate (fun () ->
        let values = projectValues signature files
        let entryStates = values |> Array.map read

        for value in values do
            write value (checkedStates.GetValue(value, readChecked))

        try
            action ()
        finally
            for index in 0 .. values.Length - 1 do
                write values[index] entryStates[index])

/// Runs an optimization of checked trees whose optimized state the caller keeps, after it records the checked
/// state of each value for later compiles of the same trees.
let optimizeChecked (signature: ModuleOrNamespaceType) (files: CheckedImplFile list) (optimize: unit -> 'T) =
    lock gate (fun () ->
        for value in projectValues signature files do
            checkedStates.GetValue(value, readChecked) |> ignore

        optimize ())
