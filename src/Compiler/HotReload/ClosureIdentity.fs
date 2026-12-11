/// Proves that each closure and state machine of a fresh hot reload compile continues the one of the
/// same name in the running module. The runtime keeps the instances that exist, so an update that
/// gives a name to different code would change what those instances run.
module internal FSharp.Compiler.HotReload.ClosureIdentity

open System
open System.Reflection.Metadata

open FSharp.Compiler
open FSharp.Compiler.AbstractIL.EncMethodDebugInformation
open FSharp.Compiler.HotReloadClosureNames
open FSharp.Compiler.HotReloadMetadataIdentity
open FSharp.Compiler.LambdaOccurrences
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree

/// A member binding: the IL full name of the type that holds its closure classes, and its compiled
/// name.
type MemberKey = string * string

/// The closures of one hot reload generation, from the optimized trees that name them.
type ClosureOccurrences =
    {
        /// The lambda occurrences of each member whose closures take occurrence names.
        Named: Map<MemberKey, LambdaOccurrence[]>
        /// The members whose closures take replay names.
        ReplayNamed: Set<MemberKey>
        /// For each occurrence-named closure class of an earlier generation that no lambda of this
        /// one names, the lambda that the class held last. The running module keeps the class and
        /// its instances.
        Dropped: Map<MemberKey, LambdaOccurrence list>
    }

let collect (g: TcGlobals) (placement: ClosurePlacement) (implFiles: CheckedImplFile list) =
    let members =
        implFiles |> List.collect (collectMemberLambdaOccurrences g placement true)

    let named =
        namedMembers members
        |> List.map (fun namedMember ->
            (namedMember.EnclosingType, namedMember.CompiledName),
            namedMember.Occurrences
            |> List.map (fun struct (occurrence, _) -> occurrence)
            |> List.toArray)
        |> Map.ofList

    {
        Named = named
        ReplayNamed =
            members
            |> List.choose (fun item ->
                let key = ValueOption.defaultValue "" item.EnclosingType, item.CompiledName

                let hasClosures =
                    match item.Extraction with
                    | LambdaOccurrenceExtraction.Extracted occurrences -> not occurrences.IsEmpty
                    | LambdaOccurrenceExtraction.Unsupported _ -> true

                if hasClosures && not (named.ContainsKey key) then
                    Some key
                else
                    None)
            |> Set.ofList
        Dropped = Map.empty
    }

let private restart (reason: string) =
    $"{reason} Restart the application to apply this edit."

let private schemeChanges (committed: ClosureOccurrences) (fresh: ClosureOccurrences) =
    let changed (named: Map<MemberKey, _>) (replayNamed: Set<MemberKey>) =
        named.Keys |> Seq.filter replayNamed.Contains

    [
        yield! changed committed.Named fresh.ReplayNamed
        yield! changed fresh.Named committed.ReplayNamed
    ]
    |> List.distinct
    |> List.map (fun (_, memberName) -> restart $"The closures of '{memberName}' change between occurrence names and replay names.")

/// The IL full names of the classes of an image that code generation made under occurrence names.
/// The source can declare a type with such a name, so a class counts only when the source does
/// not declare it.
let generatedOccurrenceClasses (reader: MetadataReader) =
    reader.TypeDefinitions
    |> Seq.filter (fun handle ->
        HotReloadBaseline.isOccurrenceClosureName (reader.GetString(reader.GetTypeDefinition(handle).Name))
        && not (isDeclaredBySource reader handle))
    |> Seq.map (typeDefinitionName reader)
    |> Set.ofSeq

/// The IL full name of the closure class of an occurrence.
let private closureName ((enclosingType, memberName): MemberKey) (occurrence: LambdaOccurrence) =
    enclosingType
    + "."
    + HotReloadBaseline.occurrenceClosureName memberName (occurrenceChain occurrence)

/// The closures of a generation that an update commits, with the dropped classes of the generation
/// that the update replaces. A class keeps the name of its occurrence, so a class that a lambda of
/// the fresh generation names is no longer dropped.
let withDropped (committed: ClosureOccurrences) (fresh: ClosureOccurrences) =
    let freshNames =
        fresh.Named
        |> Seq.collect (fun (KeyValue(key, occurrences)) -> occurrences |> Seq.map (closureName key))
        |> Set.ofSeq

    let dropped =
        [
            for KeyValue(key, occurrences) in committed.Dropped do
                for occurrence in occurrences do
                    yield closureName key occurrence, (key, occurrence)

            for KeyValue(key, occurrences) in committed.Named do
                for occurrence in occurrences do
                    yield closureName key occurrence, (key, occurrence)
        ]
        // The committed generation names a class after it was dropped, so its lambda is the later one.
        |> Map.ofList
        |> Seq.choose (fun (KeyValue(name, item)) -> if freshNames.Contains name then None else Some item)
        |> Seq.groupBy fst
        |> Seq.map (fun (key, items) -> key, items |> Seq.map snd |> List.ofSeq)
        |> Map.ofSeq

    { fresh with Dropped = dropped }

// The same lambda in the same place, received by the same receiver.
let private unchangedInPlace (committed: LambdaOccurrence) (fresh: LambdaOccurrence) =
    committed.Id = fresh.Id
    && committed.Site = fresh.Site
    && sameCode committed fresh

/// What one member's closures prove. A closure keeps the class name of its occurrence position,
/// so the update gives each existing class the code of the fresh occurrence at that position.
/// That is right when the occurrence is the same lambda: its receiver anchors it, or it has no
/// same-shaped neighbor that could have traded places with it. Only a receiver anchor proves a
/// class.
let private compareMember
    (key: MemberKey)
    (committed: LambdaOccurrence[])
    (dropped: LambdaOccurrence list)
    (isLive: string -> bool)
    (fresh: LambdaOccurrence[])
    (isEmitted: string -> bool)
    =
    let closureName = closureName key
    let memberName = snd key

    // A site that receives exactly one lambda in each generation identifies that lambda.
    let uniqueSites (occurrences: LambdaOccurrence[]) =
        occurrences
        |> Array.indexed
        |> Array.choose (fun (index, occurrence) ->
            occurrence.Site
            |> ValueOption.map (fun site -> site, index)
            |> ValueOption.toOption)
        |> Array.groupBy fst
        |> Array.choose (fun (site, items) ->
            match items with
            | [| _, index |] -> Some(site, index)
            | _ -> None)
        |> Map.ofArray

    let freshSites = uniqueSites fresh

    let anchors =
        [
            for KeyValue(site, i) in uniqueSites committed do
                match freshSites.TryFind site with
                | Some j -> i, j
                | None -> ()
        ]

    // A fresh lambda takes back a dropped class when it has the name of the class and the receiver of
    // the lambda that the class held last, and no other committed, fresh or dropped lambda has that
    // receiver.
    let retaken =
        let committedSites =
            committed |> Array.choose (_.Site >> ValueOption.toOption) |> Set.ofArray

        [
            for site, occurrences in dropped |> List.groupBy _.Site do
                match site, occurrences with
                | ValueSome site, [ occurrence ] when not (committedSites.Contains site) ->
                    let name = closureName occurrence

                    match freshSites.TryFind site with
                    | Some j when closureName fresh[j] = name && isLive name && isEmitted name -> yield name
                    | _ -> ()
                | _ -> ()
        ]
        |> Set.ofList

    // Every anchored class that keeps its name, changed or not: the emitter keeps a class
    // whose creating method changes without proof on its current code until a restart.
    let proven =
        [
            for i, j in anchors do
                let name = closureName committed[i]

                if closureName fresh[j] = name && isLive name && isEmitted name then
                    yield name

            yield! retaken
        ]

    if
        committed.Length = fresh.Length
        && Array.forall2 unchangedInPlace committed fresh
    then
        // No class gets other code, so an edit elsewhere needs no alignment here.
        struct ([], proven)
    else
        let indexByName (occurrences: LambdaOccurrence[]) =
            occurrences
            |> Array.mapi (fun index occurrence -> closureName occurrence, index)
            |> Map.ofArray

        let committedByName = indexByName committed
        let freshByName = indexByName fresh
        let pairs = alignOccurrences committed fresh |> Set.ofList
        let anchored = anchors |> List.map fst |> Set.ofList

        let hasSameShapedNeighbor (occurrences: LambdaOccurrence[]) (occurrence: LambdaOccurrence) =
            occurrences |> Array.filter (sameShape occurrence) |> Array.length > 1

        let refusals =
            [
                // Existing instances of an anchored lambda must run the code that its receiver now gets.
                for i, j in anchors do
                    let name = closureName committed[i]

                    let classCode =
                        match freshByName.TryFind name with
                        | Some k -> fresh[k]
                        | None -> committed[i]

                    if isLive name && not (closureName fresh[j] = name || sameCode classCode fresh[j]) then
                        yield
                            restart
                                $"Existing closures of the lambda at line {fresh[j].Range.StartLine} of '{memberName}' would run the code of another lambda."

                for j in 0 .. fresh.Length - 1 do
                    let name = closureName fresh[j]

                    if isLive name && isEmitted name then
                        match committedByName.TryFind name with
                        | None when retaken.Contains name -> ()
                        | None ->
                            yield
                                restart
                                    $"The lambda at line {fresh[j].Range.StartLine} of '{memberName}' takes the closure class of a lambda that the running application had."
                        | Some i when anchored.Contains i || sameCode committed[i] fresh[j] -> ()
                        | Some i when
                            pairs.Contains(i, j)
                            && not (hasSameShapedNeighbor committed committed[i])
                            && not (hasSameShapedNeighbor fresh fresh[j])
                            ->
                            ()
                        | Some _ ->
                            yield
                                restart
                                    $"The lambda at line {fresh[j].Range.StartLine} of '{memberName}' could be an edit of more than one closure of the running application."

                // A lambda that moves to another class leaves its existing instances on the old code.
                for i, j in pairs do
                    let name = closureName committed[i]

                    if
                        not (anchored.Contains i)
                        && isLive name
                        && not (freshByName.ContainsKey name)
                        && closureName fresh[j] <> name
                        && not (sameCode committed[i] fresh[j])
                    then
                        yield
                            restart
                                $"The lambda at line {fresh[j].Range.StartLine} of '{memberName}' moves to a new closure class, so its existing closures would keep its old code."
            ]

        struct (refusals, proven)

/// What comparing the closures of two generations proves about the classes of the fresh image.
type ClosureProof =
    {
        /// Why existing closures could run code that is not theirs. The update must not apply
        /// unless this is empty.
        Refusals: string list
        /// For each existing closure class that a receiver proves to be the same lambda, from the
        /// TypeDef token of its fresh definition to the TypeDef token of the running class: the
        /// direction of MethodBodyDeltaRequest.ProvenClosureClasses.
        ProvenClosureClasses: Map<int, int>
    }

/// Compares the closures of the running module with those of a fresh build, given the TypeDef
/// tokens of each image by IL full name, and the full names of the classes that the build generated
/// under occurrence names. A class is proven only under the full name that nests it in the type of
/// its member, so one TypeDef of each image, and only when the build generated it.
let compare
    (committed: ClosureOccurrences)
    (committedTypes: Map<string, int>)
    (fresh: ClosureOccurrences)
    (freshTypes: Map<string, int>)
    (freshOccurrenceClasses: Set<string>)
    =
    let freshNamed =
        fresh.Named
        |> Seq.collect (fun (KeyValue(key, items)) -> items |> Seq.map (closureName key))
        |> Set.ofSeq

    let compared =
        [
            for KeyValue(key, freshOccurrences) in fresh.Named do
                let committedOccurrences = committed.Named.TryFind key |> Option.defaultValue [||]
                let dropped = committed.Dropped.TryFind key |> Option.defaultValue []

                compareMember key committedOccurrences dropped committedTypes.ContainsKey freshOccurrences freshOccurrenceClasses.Contains
        ]

    // The build names classes from its own optimized trees. A class that it generated under a name
    // that the session's trees do not give, or nest elsewhere, belongs to no lambda the session knows.
    let unnamedClasses =
        [
            for fullName in freshOccurrenceClasses do
                if not (freshNamed.Contains fullName) then
                    yield restart $"The session cannot match the closure class '{fullName}' of the build to a lambda of the source."
        ]

    {
        Refusals =
            [
                yield! unnamedClasses
                yield! schemeChanges committed fresh
                for struct (refusals, _) in compared do
                    yield! refusals
            ]
            |> List.distinct
        ProvenClosureClasses =
            [
                for struct (_, proven) in compared do
                    for fullName in proven do
                        freshTypes[fullName], committedTypes[fullName]
            ]
            |> Map.ofList
    }

/// The reasons that a fresh state machine cannot resume one that the running application suspended:
/// a state machine of a method changes its resume points. The maps are keyed by running-module
/// method token; the method names are for the messages.
let changedResumePoints
    (committed: Map<int, EncMethodDebugInformation>)
    (fresh: Map<int, EncMethodDebugInformation>)
    (methodNames: Map<int, string>)
    =
    let statesOf (infos: Map<int, EncMethodDebugInformation>) token =
        infos.TryFind token |> Option.map _.StateMachineStates |> Option.defaultValue []

    [
        for token in Set.union (Set.ofSeq committed.Keys) (Set.ofSeq fresh.Keys) do
            if statesOf committed token <> statesOf fresh token then
                let name = methodNames.TryFind token |> Option.defaultValue $"0x{token:X8}"
                yield restart $"The edit changes the resume points of the state machine that '{name}' starts."
    ]
