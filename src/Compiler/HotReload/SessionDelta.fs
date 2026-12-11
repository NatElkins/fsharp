/// Builds the update for one project of a hot reload session from a fresh on-disk compile.
module internal FSharp.Compiler.HotReload.SessionDelta

open System
open System.Buffers.Binary
open System.Collections.Immutable
open System.Reflection.Metadata
open System.Reflection.PortableExecutable

open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.AbstractIL.EncMethodDebugInformation
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.AbstractIL.ILBinaryReader
open FSharp.Compiler.HotReload.DeltaBuilder
open FSharp.Compiler.HotReload.MemberSignatures
open FSharp.Compiler.HotReload.SequencePoints
open FSharp.Compiler.HotReloadMetadataIdentity
open FSharp.Compiler.HotReloadState
open FSharp.Compiler.IlxDeltaEmitter
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree

[<RequireQualifiedAccess>]
type HotReloadError =
    | NoChanges
    /// The edit changes code, but the build output is the one the session already holds.
    | StaleOutput
    | UnsupportedEdit of RudeEditDiagnostic list

type AddedOrChangedMethod =
    {
        MethodToken: int
        LocalSignatureToken: int
        /// The offset of the method body header in the delta's IL.
        CodeOffset: int
        CodeLength: int
    }

/// An update for the host to apply, and the generation the session stages until the host commits
/// or discards it.
type SessionUpdate =
    {
        Delta: IlxDelta
        AddedOrChangedMethods: AddedOrChangedMethod list
        Pending: HotReloadProjectGeneration
    }

[<Literal>]
let PendingUpdateMessage =
    "A hot reload update is already pending. Commit or discard it before emitting another update."

/// The sequence points of a module's methods, by MethodDef token.
let readSequencePoints (pdb: byte[] option) =
    pdb |> Option.map decodeMethodSequencePoints |> Option.defaultValue Map.empty

// The typed tree diff does not see assembly and module attributes, and a delta cannot carry them.
let private moduleLevelAttributes (image: byte[]) =
    let options: ILReaderOptions =
        {
            pdbDirPath = None
            reduceMemoryUsage = ReduceMemoryFlag.Yes
            metadataOnly = MetadataOnlyFlag.Yes
            tryGetMetadataSnapshot = fun _ -> None
        }

    use reader = OpenILModuleReaderFromBytes "hot-reload-image" image options
    let ilModule = reader.ILModuleDef

    let assemblyAttributes =
        match ilModule.Manifest with
        | Some manifest -> manifest.CustomAttrs.AsList()
        | None -> []

    struct (ilModule.CustomAttrs.AsList(), assemblyAttributes)

/// The definitions of an image, and the full names of the classes that code generation made under
/// occurrence names.
let private readImageDefinitions (image: byte[]) =
    use pe = new PEReader(ImmutableArray.Create<byte>(image))
    let reader = pe.GetMetadataReader()

    struct (readDefinitionTokens reader, ClosureIdentity.generatedOccurrenceClasses reader)

/// A build without hot reload names puts the source line of a closure or state machine class after
/// the '@' of its name: `f@12`, `f@12-1`, or `Pipe #1 stage #2 at line 7@7` for a pipeline stage.
/// Splits such a name into the family of definitions it belongs to and its line part.
let private tryLineNamedType (fullName: string) =
    let marker = fullName.LastIndexOf '@'

    let isLinePart (part: string) =
        part.Length > 0
        && Char.IsDigit part[0]
        && part |> Seq.forall (fun c -> Char.IsDigit c || c = '-')

    if marker > 0 && isLinePart (fullName.Substring(marker + 1)) then
        let basicName = fullName.Substring(0, marker)

        let family =
            match basicName.LastIndexOf(" at line ", StringComparison.Ordinal) with
            | -1 -> basicName
            | pipeLine -> basicName.Substring(0, pipeLine)

        Some(family, fullName.Substring family.Length)
    else
        None

let private lineNamedFamilies (typeNames: seq<string>) =
    typeNames
    |> Seq.choose tryLineNamedType
    |> Seq.groupBy fst
    |> Seq.map (fun (family, names) -> family, names |> Seq.map snd |> Set.ofSeq)
    |> Map.ofSeq

/// The first family of line-named types that the edit moves or removes in part. Their names show
/// only source lines, so the fresh image cannot show which running type each definition is.
let private tryMovedFamily (running: DefinitionTokens) (fresh: DefinitionTokens) =
    let freshFamilies = lineNamedFamilies fresh.Types.Keys

    lineNamedFamilies running.Types.Keys
    |> Map.tryPick (fun family lines ->
        match freshFamilies.TryFind family with
        | Some freshLines when not (Set.isSubset lines freshLines) -> Some family
        | _ -> None)

let private movedFamilyMessage (family: string) =
    let separator = family.LastIndexOf '.'

    $"The baseline was compiled without hot reload names, and the edit moves or removes the compiler-generated types '{family.Substring(separator + 1)}' in '{family.Substring(0, max separator 0)}'. Their identity cannot be proved. Please rebuild."

/// Pairs the MethodDef token of each method of the fresh image with the running module's token.
let private methodTokenPairs (committed: HotReloadProjectGeneration) (fresh: DefinitionTokens) =
    [
        for KeyValue(key, freshToken) in fresh.Methods do
            match committed.Baseline.Definitions.Methods.TryFind key with
            | Some token -> freshToken, token
            | None -> ()
    ]

/// Proves the compiler-generated classes of a fresh image (its definitions and portable PDB), given
/// the closures of its compile. Returns the fresh TypeDef token of each class proved to be a class
/// that the running module holds, to the running TypeDef token, or the reasons the edit needs a
/// restart. A build without hot reload names proves no class, and its closure names carry source
/// lines, so it refuses an edit that moves them. A build with --test:HotReloadDeltas names its
/// closures by lambda occurrence. Its classes are proved by full name from the trees of the two
/// generations, and each paired method keeps its resume points. Turning the flag on or off needs
/// a restart.
let private proveClosures
    (committed: HotReloadProjectGeneration)
    (freshClosures: ClosureIdentity.ClosureOccurrences voption)
    (fresh: DefinitionTokens)
    freshOccurrenceClasses
    pairs
    (pdb: byte[] option)
    =
    match tryMovedFamily committed.Baseline.Definitions fresh with
    | Some family -> Error [ movedFamilyMessage family ]
    | None ->
        match committed.Closures, freshClosures with
        | ValueNone, ValueNone -> Ok Map.empty
        | ValueSome committedClosures, ValueSome freshClosures ->
            let freshDebugInfos =
                match pdb with
                | Some pdb ->
                    let infos = readEncMethodDebugInfoFromPortablePdb pdb

                    pairs
                    |> List.choose (fun (freshToken, token) -> infos.TryFind freshToken |> Option.map (fun info -> token, info))
                    |> Map.ofList
                | None -> Map.empty

            let pairedTokens = pairs |> List.map snd |> Set.ofList

            let methodNames =
                committed.Baseline.Definitions.Methods
                |> Seq.map (fun (KeyValue(key, token)) -> token, key.Name)
                |> Map.ofSeq

            let proof =
                ClosureIdentity.compare
                    committedClosures
                    committed.Baseline.Definitions.Types
                    freshClosures
                    fresh.Types
                    freshOccurrenceClasses

            let reasons =
                [
                    yield! proof.Refusals
                    yield!
                        ClosureIdentity.changedResumePoints
                            (committed.Baseline.EncMethodDebugInfos
                             |> Map.filter (fun token _ -> pairedTokens.Contains token))
                            freshDebugInfos
                            methodNames
                ]

            match List.distinct reasons with
            | [] -> Ok proof.ProvenClosureClasses
            | reasons -> Error reasons
        | _ ->
            Error
                [
                    "Turning --test:HotReloadDeltas on or off requires restarting the application."
                ]

type private LineAnalysis =
    {
        /// Running-module tokens of the methods the edit does not update but whose sequence points
        /// changed. The delta recompiles them, so the debugger takes their new lines from its PDB.
        Recompile: int list
        /// The fresh sequence points by running-module token, or None without a usable fresh PDB.
        Fresh: Map<int, MethodSequencePoints> option
    }

/// Compares the sequence points of every method the edit does not update with the ones the
/// debugger holds.
let private analyzeLines (committed: Map<int, MethodSequencePoints>) (freshPdb: byte[] option) pairs (updatedTokens: Set<int>) =
    match freshPdb with
    | Some pdb when not committed.IsEmpty ->
        let freshPoints = decodeMethodSequencePoints pdb

        let recompile =
            pairs
            |> List.filter (fun (freshToken, token) ->
                not (updatedTokens.Contains token)
                && Map.tryFind token committed <> Map.tryFind freshToken freshPoints)
            |> List.map snd

        {
            Recompile = recompile |> List.distinct |> List.sort
            Fresh =
                pairs
                |> List.choose (fun (freshToken, token) -> Map.tryFind freshToken freshPoints |> Option.map (fun points -> token, points))
                |> Map.ofList
                |> Some
        }
    | _ -> { Recompile = []; Fresh = None }

/// The method bodies a delta carries, read back from its MethodDef rows and body headers.
let private methodBodies (delta: IlxDelta) =
    use provider =
        MetadataReaderProvider.FromMetadataImage(ImmutableArray.Create<byte>(delta.Metadata))

    let reader = provider.GetMetadataReader()

    // The rows of a delta table are in the order of the table's EncMap entries.
    let methodTokens =
        delta.EncMap
        |> Array.choose (fun (table, row) ->
            if table = TableNames.Method then
                Some(0x06000000 ||| row)
            else
                None)

    let readInt32 offset =
        BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(delta.IL, offset, 4))

    reader.MethodDefinitions
    |> Seq.mapi (fun row handle -> methodTokens[row], reader.GetMethodDefinition(handle).RelativeVirtualAddress)
    |> Seq.filter (fun (_, offset) -> offset > 0)
    |> Seq.map (fun (token, offset) ->
        let isFat = delta.IL[offset] &&& 3uy = 3uy

        {
            MethodToken = token
            LocalSignatureToken = if isFat then readInt32 (offset + 8) else 0
            CodeOffset = offset
            CodeLength =
                if isFat then
                    readInt32 (offset + 4)
                else
                    int (delta.IL[offset] >>> 2)
        })
    |> Seq.toList

let private refuse diagnostics =
    Error(HotReloadError.UnsupportedEdit diagnostics)

let private emitBodies (session: HotReloadSession) methods provenClosureClasses image pdb =
    match methods with
    | [] -> Ok ValueNone
    | methods ->
        let request =
            {
                Baseline = session.Project.Committed.Baseline
                UpdatedMethods = methods
                Image = image
                Pdb = pdb
                ProvenClosureClasses = provenClosureClasses
            }

        match emitMethodBodyDelta request with
        | Error refusal -> refuse [ RudeEditDiagnostics.unsupported refusal.Message ]
        | Ok ValueNone -> Ok ValueNone
        | Ok(ValueSome delta) ->
            match delta.RequiredCapabilities |> List.filter (session.Capabilities.Supports >> not) with
            | [] -> Ok(ValueSome delta)
            | missing -> refuse [ RudeEditDiagnostics.notSupportedByRuntime missing ]

let private finish (session: HotReloadSession) fresh freshClosures (lines: LineAnalysis) (delta: IlxDelta voption) observed =
    let committed = session.Project.Committed

    match delta with
    | ValueNone -> Error HotReloadError.NoChanges
    | ValueSome delta ->
        Ok
            {
                Delta = delta
                AddedOrChangedMethods = methodBodies delta
                Pending =
                    {
                        Baseline = delta.NextBaseline
                        SequencePoints = lines.Fresh |> Option.defaultValue committed.SequencePoints
                        ImplementationFiles = fresh
                        Closures =
                            match committed.Closures, freshClosures with
                            | ValueSome committedClosures, ValueSome freshClosures ->
                                ValueSome(ClosureIdentity.withDropped committedClosures freshClosures)
                            | _ -> freshClosures
                        Output = observed
                    }
            }

/// <summary>
/// Builds the update for a project from a fresh compile: its checked implementation files, and the
/// image and portable PDB that the build wrote. Nothing is staged. The caller stages
/// <c>SessionUpdate.Pending</c>.
/// </summary>
let emit
    (g: TcGlobals)
    (session: HotReloadSession)
    (fresh: CheckedAssemblyAfterOptimization)
    (freshClosures: ClosureIdentity.ClosureOccurrences voption)
    (image: byte[])
    (pdb: byte[] option)
    (observed: ObservedOutput)
    =
    let committed = session.Project.Committed

    let valsByStamp =
        Map.foldBack Map.add (valsByStamp committed.ImplementationFiles) (valsByStamp fresh)

    let signatureOf stamp =
        match valsByStamp.TryFind stamp with
        | Some var -> tryMemberSignature g var
        | None -> ValueNone

    let diff = diffImplementations g committed.ImplementationFiles fresh

    match session.Project.Pending, diff.RudeEdits with
    | Some _, _ -> refuse [ RudeEditDiagnostics.unsupported PendingUpdateMessage ]
    | None, _ :: _ -> refuse (RudeEditDiagnostics.ofRudeEdits diff.RudeEdits)
    | None, [] ->
        match resolveUpdatedMethods committed.Baseline.Definitions signatureOf diff.SemanticEdits with
        | Error messages -> refuse (messages |> List.map RudeEditDiagnostics.unsupported)
        | Ok updatedMethods when
            (not updatedMethods.IsEmpty
             || observed.TrackedInputs <> committed.Output.TrackedInputs)
            && observed.ImageHash = committed.Output.ImageHash
            ->
            Error HotReloadError.StaleOutput
        | Ok _ when moduleLevelAttributes committed.Baseline.Image <> moduleLevelAttributes image ->
            refuse
                [
                    RudeEditDiagnostics.unsupported "Adding, removing or changing an assembly or module attribute requires a rebuild."
                ]
        | Ok updatedMethods ->
            let struct (freshDefinitions, freshOccurrenceClasses) = readImageDefinitions image
            let pairs = methodTokenPairs committed freshDefinitions

            match proveClosures committed freshClosures freshDefinitions freshOccurrenceClasses pairs pdb with
            | Error reasons -> refuse (reasons |> List.map RudeEditDiagnostics.unsupported)
            | Ok provenClosureClasses ->
                let updatedTokens =
                    updatedMethods
                    |> List.choose committed.Baseline.Definitions.Methods.TryFind
                    |> Set.ofList

                let lines = analyzeLines committed.SequencePoints pdb pairs updatedTokens

                let keyOfToken =
                    committed.Baseline.Definitions.Methods
                    |> Seq.map (fun (KeyValue(key, token)) -> token, key)
                    |> Map.ofSeq

                let methods =
                    [
                        yield! updatedMethods
                        yield! lines.Recompile |> List.choose keyOfToken.TryFind
                    ]
                    |> List.distinct

                emitBodies session methods provenClosureClasses image pdb
                |> Result.bind (fun delta -> finish session fresh freshClosures lines delta observed)
