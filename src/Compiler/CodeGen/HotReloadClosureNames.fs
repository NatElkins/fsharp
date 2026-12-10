// Copyright (c) Microsoft Corporation. All Rights Reserved.

/// Names the closures of a hot reload compile by lambda occurrence, and writes the EnC lambda maps
/// from which a session started from disk reads the names back, and the EnC state machine state maps.
module internal FSharp.Compiler.HotReloadClosureNames

open System
open System.Collections.Generic

open FSharp.Compiler.AbstractIL.EncMethodDebugInformation
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.AbstractIL.ILPdbWriter
open FSharp.Compiler.LambdaOccurrences

/// A member whose closures take occurrence names, with the lambda map key of each occurrence.
type NamedMember =
    {
        /// The IL full name of the type in which IlxGen nests the member's closure classes.
        EnclosingType: string
        CompiledName: string
        Occurrences: struct (LambdaOccurrence * int) list
    }

/// A closure that IlxGen emitted under its occurrence name.
type EmittedClosure =
    {
        Key: int
        Chain: int list
        Name: string
    }

let private tryNameMember enclosingType compiledName extraction =
    match extraction with
    | LambdaOccurrenceExtraction.Extracted(_ :: _ as occurrences) ->
        let keyed =
            occurrences
            |> List.map (fun occurrence -> struct (occurrence, tryEncodeOccurrenceKey (occurrenceChain occurrence)))

        // A member keeps replay names unless the lambda map can describe every one of its closures.
        if keyed |> List.forall (fun struct (_, key) -> key.IsSome) then
            Some
                {
                    EnclosingType = enclosingType
                    CompiledName = compiledName
                    Occurrences =
                        keyed
                        |> List.map (fun struct (occurrence, key) -> struct (occurrence, key.Value))
                }
        else
            None
    | LambdaOccurrenceExtraction.Extracted []
    | LambdaOccurrenceExtraction.Unsupported _ -> None

/// Whether the source declares a type in the type of the member's closures that has the form of
/// one of their occurrence names. Then an occurrence name could be the name of that type.
let private isShadowedBySource (nameBase: string) (item: MemberLambdaOccurrences) =
    let prefix = nameBase + GeneratedNames.HotReloadGenerationSuffixedNameInfix

    item.SourceTypeNames
    |> Set.exists (fun name -> name.StartsWith(prefix, StringComparison.Ordinal))

/// The members whose closures take occurrence names. A member qualifies only when no other member
/// binding whose closures nest in the same type has its compiled name or its closure name base, and
/// no type of the source there has the form of its occurrence names. A member that does not
/// qualify keeps replay names.
let namedMembers (members: MemberLambdaOccurrences list) =
    members
    |> List.choose (fun item ->
        item.EnclosingType
        |> ValueOption.map (fun enclosingType -> enclosingType, item)
        |> ValueOption.toOption)
    |> List.groupBy fst
    |> List.collect (fun (enclosingType, items) ->
        let items = items |> List.map snd

        items
        |> List.groupBy (_.CompiledName >> HotReloadBaseline.cleanUpGeneratedTypeName)
        |> List.choose (fun (nameBase, sameBase) ->
            match sameBase with
            | [ item ] when not (isShadowedBySource nameBase item) -> tryNameMember enclosingType item.CompiledName item.Extraction
            | _ -> None))

let private closureName (namedMember: NamedMember) (occurrence: LambdaOccurrence) =
    HotReloadBaseline.occurrenceClosureName namedMember.CompiledName (occurrenceChain occurrence)

/// The closure type name of each occurrence of the members, by the stamp of its outermost lambda.
let assignedClosureNames (members: NamedMember list) =
    members
    |> Seq.collect (fun namedMember ->
        namedMember.Occurrences
        |> Seq.map (fun struct (occurrence, _) -> occurrence.RootExprStamp, closureName namedMember occurrence))
    |> Map.ofSeq

/// The method names that identify exactly one IL method of the module. The PDB writer attaches
/// debug information to no other name.
let uniqueMethodNames (ilModule: ILModuleDef) =
    let counts = Dictionary<string, int>(StringComparer.Ordinal)

    let rec countTypeDef (typeDef: ILTypeDef) =
        for methodDef in typeDef.Methods.AsList() do
            counts[methodDef.Name] <-
                match counts.TryGetValue methodDef.Name with
                | true, count -> count + 1
                | _ -> 1

        typeDef.NestedTypes.AsList() |> List.iter countTypeDef

    ilModule.TypeDefs.AsList() |> List.iter countTypeDef

    fun name ->
        match counts.TryGetValue name with
        | true, 1 -> true
        | _ -> false

/// The closures that IlxGen emitted under occurrence names, by the compiled name of their member.
/// A lambda that IlxGen did not lower to a closure, such as one in resumable code, has no entry.
let emittedClosures (members: NamedMember list) (emittedNamesByStamp: Map<int64, string>) isUniqueMethodName =
    members
    |> List.choose (fun namedMember ->
        let closures =
            namedMember.Occurrences
            |> List.choose (fun struct (occurrence, key) ->
                let name = closureName namedMember occurrence

                match emittedNamesByStamp.TryFind occurrence.RootExprStamp with
                | Some emitted when String.Equals(emitted, name, StringComparison.Ordinal) ->
                    Some
                        {
                            Key = key
                            Chain = occurrenceChain occurrence
                            Name = name
                        }
                | _ -> None)

        match closures with
        | [] -> None
        | _ when not (isUniqueMethodName namedMember.CompiledName) -> None
        | _ -> Some(namedMember.CompiledName, closures))
    |> Map.ofList

/// The EnC lambda map of each method. Every closure holds one lambda, its own occurrence.
let lambdaMapRows (emitted: Map<string, EmittedClosure list>) =
    emitted
    |> Map.map (fun _ closures ->
        let info =
            { EncMethodDebugInformation.Empty with
                Closures = closures |> List.map (fun closure -> { SyntaxOffset = closure.Key })
                Lambdas =
                    closures
                    |> List.mapi (fun closureOrdinal closure ->
                        {
                            SyntaxOffset = closure.Key
                            ClosureOrdinal = closureOrdinal
                        })
            }

        let row: PdbMethodCustomDebugInfo =
            {
                KindGuid = PortableCustomDebugInfoKinds.encLambdaAndClosureMap
                Blob = serializeLambdaMap info
            }

        [ row ])

/// The EnC state machine state map of each method that starts one state machine with resume points.
/// The lowering numbers the resume points in order, so the ordinal of a state is its key.
let stateMapRows (resumePointCountsByMethodName: Map<string, int list>) isUniqueMethodName =
    resumePointCountsByMethodName
    |> Map.toSeq
    |> Seq.choose (fun (methodName, counts) ->
        match counts with
        | [ count ] when count > 0 && isUniqueMethodName methodName ->
            let info =
                { EncMethodDebugInformation.Empty with
                    StateMachineStates =
                        [
                            for ordinal in 0 .. count - 1 ->
                                {
                                    StateNumber = ordinal + 1
                                    SyntaxOffset = ordinal
                                }
                        ]
                }

            let row: PdbMethodCustomDebugInfo =
                {
                    KindGuid = PortableCustomDebugInfoKinds.encStateMachineStateMap
                    Blob = serializeStateMachineStates info
                }

            Some(methodName, row)
        | _ -> None)
    |> Map.ofSeq
