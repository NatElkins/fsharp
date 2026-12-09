/// Proves that each closure and state machine of a fresh hot reload compile continues the one of the
/// same name in the running module. The runtime keeps the instances that exist, so an update that
/// gives a name to different code would change what those instances run.
module internal FSharp.Compiler.HotReload.ClosureIdentity

open System

open FSharp.Compiler
open FSharp.Compiler.AbstractIL.EncMethodDebugInformation
open FSharp.Compiler.HotReloadClosureNames
open FSharp.Compiler.LambdaOccurrences
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree

/// A member binding: the IL full name of the type that holds its method and closure classes, and
/// its compiled name.
type MemberKey = string * string

/// The closures of one hot reload generation, from the optimized trees that name them.
type ClosureOccurrences =
    {
        /// The lambda occurrences of each member whose closures take occurrence names.
        Named: Map<MemberKey, LambdaOccurrence[]>
        /// The members whose closures take replay names.
        ReplayNamed: Set<MemberKey>
    }

let collect (g: TcGlobals) (implFiles: CheckedImplFile list) =
    let members = implFiles |> List.collect (collectMemberLambdaOccurrences g true)

    let named =
        namedMembers members
        |> List.map (fun namedMember ->
            (namedMember.DeclaringType, namedMember.CompiledName),
            namedMember.Occurrences
            |> List.map (fun struct (occurrence, _) -> occurrence)
            |> List.toArray)
        |> Map.ofList

    {
        Named = named
        ReplayNamed =
            members
            |> List.choose (fun item ->
                let key = ValueOption.defaultValue "" item.DeclaringType, item.CompiledName

                let hasClosures =
                    match item.Extraction with
                    | LambdaOccurrenceExtraction.Extracted occurrences -> not occurrences.IsEmpty
                    | LambdaOccurrenceExtraction.Unsupported _ -> true

                if hasClosures && not (named.ContainsKey key) then
                    Some key
                else
                    None)
            |> Set.ofList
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

/// The IL full name of the closure class of an occurrence, which nests in the type of its member.
let private closureName ((declaringType, memberName): MemberKey) (occurrence: LambdaOccurrence) =
    declaringType
    + "."
    + HotReloadBaseline.occurrenceClosureName memberName (occurrenceChain occurrence)

let private isOccurrenceNamed (simpleName: string) =
    simpleName.IndexOf("@hotreload#g", StringComparison.Ordinal) >= 0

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

    // Every anchored class that keeps its name, changed or not: the emitter keeps a class
    // whose creating method changes without proof on its current code until a restart.
    let proven =
        [
            for i, j in anchors do
                let name = closureName committed[i]

                if closureName fresh[j] = name && isLive name && isEmitted name then
                    yield name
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
        /// The full names of fresh closure classes that continue no class of the running module.
        NewClasses: string list
    }

/// Compares the closures of the running module with those of a fresh build, given the TypeDef
/// tokens of each image by IL full name. A class is proven only under the full name that nests it
/// in the type of its member, so one TypeDef of each image.
let compare (committed: ClosureOccurrences) (committedTypes: Map<string, int>) (fresh: ClosureOccurrences) (freshTypes: Map<string, int>) =
    let freshNamed =
        fresh.Named
        |> Seq.collect (fun (KeyValue(key, items)) -> items |> Seq.map (closureName key))
        |> Set.ofSeq

    let compared =
        [
            for KeyValue(key, freshOccurrences) in fresh.Named do
                let committedOccurrences = committed.Named.TryFind key |> Option.defaultValue [||]

                compareMember key committedOccurrences committedTypes.ContainsKey freshOccurrences freshTypes.ContainsKey
        ]

    // The build names classes from its own optimized trees. A class that the session's trees do
    // not name, or nest elsewhere, belongs to no lambda the session knows.
    let unnamedClasses =
        [
            for fullName in freshTypes.Keys do
                if isOccurrenceNamed fullName && not (freshNamed.Contains fullName) then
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
        NewClasses =
            [
                for fullName in freshNamed do
                    if freshTypes.ContainsKey fullName && not (committedTypes.ContainsKey fullName) then
                        yield fullName
            ]
    }

/// What the resume points of a fresh build allow.
type ResumePointChanges =
    {
        /// Why a run that the running application suspended could resume at another continuation.
        Refusals: string list
        /// The fresh state map of each method whose state machine gets its first resume points, by
        /// running MethodDef token. No run of it waits: the running module holds no state map for
        /// the method, and TypedTreeDiff proved that its resumable code could not suspend. The fresh
        /// build writes the state map of its one state machine.
        FirstResumePoints: Map<int, EncStateMachineStateInfo list>
    }

/// The reasons that a fresh state machine cannot resume one that the running application suspended:
/// a state machine of a method changes its resume points. A method of cannotSuspend can get its
/// first resume points. The maps and the set are keyed by running-module method token; the method
/// names are for the messages.
let changedResumePoints
    (committed: Map<int, EncMethodDebugInformation>)
    (fresh: Map<int, EncMethodDebugInformation>)
    (methodNames: Map<int, string>)
    (cannotSuspend: Set<int>)
    =
    let statesOf (infos: Map<int, EncMethodDebugInformation>) token =
        infos.TryFind token |> Option.map _.StateMachineStates |> Option.defaultValue []

    let firstResumePoints =
        Map.ofList
            [
                for token in cannotSuspend do
                    match statesOf fresh token with
                    | [] -> ()
                    | states when (statesOf committed token).IsEmpty -> token, states
                    | _ -> ()
            ]

    {
        Refusals =
            [
                for token in Set.union (Set.ofSeq committed.Keys) (Set.ofSeq fresh.Keys) do
                    if
                        statesOf committed token <> statesOf fresh token
                        && not (firstResumePoints.ContainsKey token)
                    then
                        let name = methodNames.TryFind token |> Option.defaultValue $"0x{token:X8}"
                        yield restart $"The edit changes the resume points of the state machine that '{name}' starts."
            ]
        FirstResumePoints = firstResumePoints
    }
