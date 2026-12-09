/// Builds the update for one project of a hot reload session from a fresh on-disk compile.
module internal FSharp.Compiler.HotReload.SessionDelta

open System
open System.Buffers.Binary
open System.Collections.Immutable
open System.Reflection
open System.Reflection.Emit
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable

open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.AbstractIL.EncMethodDebugInformation
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.AbstractIL.ILBinaryReader
open FSharp.Compiler.CodeAnalysis
open FSharp.Compiler.CodeGen
open FSharp.Compiler.HotReload.ActiveStatementAnalysis
open FSharp.Compiler.HotReload.DeltaBuilder
open FSharp.Compiler.HotReload.MemberSignatures
open FSharp.Compiler.HotReload.SequencePoints
open FSharp.Compiler.HotReloadMetadataIdentity
open FSharp.Compiler.HotReloadState
open FSharp.Compiler.IlxDeltaAddedDefinitions
open FSharp.Compiler.IlxDeltaEmitter
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps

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
        /// The metadata delta, or ValueNone when only debugger lines moved.
        Delta: IlxDelta voption
        AddedOrChangedMethods: AddedOrChangedMethod list
        SequencePointUpdates: FSharpSequencePointUpdates list
        ActiveStatementUpdates: FSharpActiveStatementRemapResult list
        Pending: HotReloadProjectGeneration
    }

[<Literal>]
let PendingUpdateMessage =
    "A hot reload update is already pending. Commit or discard it before emitting another update."

/// True when the portable PDB was written with the image, so its debug data describes it.
let pdbMatchesImage (image: byte[]) (pdb: byte[]) =
    match ILBaselineReader.readCodeViewContentIdFromBytes image, ILBaselineReader.readPortablePdbMetadata pdb with
    | Some contentId, Some metadata -> metadata.ContentId.AsSpan().SequenceEqual(ReadOnlySpan contentId)
    | _ -> false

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

let private readImageDefinitions (image: byte[]) =
    use pe = new PEReader(ImmutableArray.Create<byte>(image))
    readDefinitionTokens (pe.GetMetadataReader())

/// The static field that a getter returns when its body only loads that field: `ldsfld`, then
/// `ret`, with any `nop` around them. ValueNone for any other body, such as a constant.
let private staticFieldReadBy (image: byte[]) (fresh: DefinitionTokens) getter =
    match fresh.Methods.TryFind getter with
    | None -> ValueNone
    | Some token ->
        use pe = new PEReader(ImmutableArray.Create<byte>(image))
        let reader = pe.GetMetadataReader()

        let methodDef =
            reader.GetMethodDefinition(MetadataTokens.MethodDefinitionHandle(token &&& 0x00FFFFFF))

        match
            if methodDef.RelativeVirtualAddress = 0 then
                null
            else
                pe.GetMethodBody(methodDef.RelativeVirtualAddress).GetILBytes()
        with
        | null -> ValueNone
        | il ->
            let rec skipNops index =
                if index < il.Length && il[index] = byte ILOpCode.Nop then
                    skipNops (index + 1)
                else
                    index

            let load = skipNops 0

            if load + 5 > il.Length || il[load] <> byte ILOpCode.Ldsfld then
                ValueNone
            else
                let fieldToken =
                    BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(il, load + 1, 4))

                let ret = skipNops (load + 5)

                if ret = il.Length - 1 && il[ret] = byte ILOpCode.Ret && fieldToken >>> 24 = 0x04 then
                    ValueSome(fieldDefinitionKey reader (MetadataTokens.FieldDefinitionHandle(fieldToken &&& 0x00FFFFFF)))
                else
                    ValueNone

/// The operand type of each IL opcode, by opcode value.
let private operandTypes =
    lazy
        (typeof<OpCodes>.GetFields(BindingFlags.Public ||| BindingFlags.Static)
         |> Seq.map (fun field ->
             let opCode = field.GetValue(null) :?> OpCode
             int (uint16 opCode.Value), opCode.OperandType)
         |> dict)

/// The size of an IL operand that starts at an offset, or ValueNone for one that cannot be read.
let private operandSize (il: byte[]) offset operandType =
    match operandType with
    | OperandType.InlineNone -> ValueSome 0
    | OperandType.ShortInlineBrTarget
    | OperandType.ShortInlineI
    | OperandType.ShortInlineVar -> ValueSome 1
    | OperandType.InlineVar -> ValueSome 2
    | OperandType.InlineBrTarget
    | OperandType.InlineField
    | OperandType.InlineI
    | OperandType.InlineMethod
    | OperandType.InlineSig
    | OperandType.InlineString
    | OperandType.InlineTok
    | OperandType.InlineType
    | OperandType.ShortInlineR -> ValueSome 4
    | OperandType.InlineI8
    | OperandType.InlineR -> ValueSome 8
    | OperandType.InlineSwitch when offset + 4 <= il.Length ->
        ValueSome(4 + 4 * BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(il, offset, 4)))
    | _ -> ValueNone

/// True when a method of the fresh image stores a static field: its body has an `stsfld` of the
/// field. False for a body that cannot be read.
let private storesStaticField (image: byte[]) (fresh: DefinitionTokens) method field =
    match fresh.Methods.TryFind method, fresh.Fields.TryFind field with
    | Some methodToken, Some fieldToken ->
        use pe = new PEReader(ImmutableArray.Create<byte>(image))

        let methodDef =
            pe.GetMetadataReader().GetMethodDefinition(MetadataTokens.MethodDefinitionHandle(methodToken &&& 0x00FFFFFF))

        match
            if methodDef.RelativeVirtualAddress = 0 then
                null
            else
                pe.GetMethodBody(methodDef.RelativeVirtualAddress).GetILBytes()
        with
        | null -> false
        | il ->
            let rec scan offset =
                if offset >= il.Length then
                    false
                else
                    let opCode, operand =
                        if il[offset] = 0xFEuy && offset + 1 < il.Length then
                            0xFE00 ||| int il[offset + 1], offset + 2
                        else
                            int il[offset], offset + 1

                    match operandTypes.Value.TryGetValue opCode with
                    | false, _ -> false
                    | true, operandType ->
                        match operandSize il operand operandType with
                        | ValueSome size when operand + size <= il.Length ->
                            (opCode = int ILOpCode.Stsfld
                             && BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(il, operand, 4)) = fieldToken)
                            || scan (operand + size)
                        | _ -> false

            scan 0
    | _ -> false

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

/// What a proof of the compiler-generated classes of a fresh image found.
type ClosureEvidence =
    {
        /// The fresh TypeDef token of each class proved to be a class that the running module
        /// holds, to the running TypeDef token.
        ProvenClosureClasses: Map<int, int>
        /// The full names, by typeDefinitionName, of the classes proved new.
        GeneratedTypes: string list
        /// The fresh state map of each method whose state machine gets its first resume points, by
        /// running MethodDef token. No run of it waits, so its class can take new fields.
        FirstResumePoints: Map<int, EncStateMachineStateInfo list>
    }

    static member None =
        {
            ProvenClosureClasses = Map.empty
            GeneratedTypes = []
            FirstResumePoints = Map.empty
        }

/// Matches the compiler-generated classes of a fresh image (its definitions, image and portable PDB)
/// to those of the committed generation, or returns the reasons the edit needs a restart. The set
/// holds the running MethodDef tokens of the methods whose resumable code TypedTreeDiff proved
/// could not suspend.
type ClosureProof =
    HotReloadProjectGeneration -> Set<int> -> DefinitionTokens -> byte[] -> byte[] option -> Result<ClosureEvidence, string list>

/// The proof for a build without hot reload names. Its closure names carry source lines, so it
/// refuses an edit that moves them and proves no class.
let ordinaryClosures: ClosureProof =
    fun committed _ fresh _ _ ->
        match tryMovedFamily committed.Baseline.Definitions fresh with
        | Some family -> Error [ movedFamilyMessage family ]
        | None -> Ok ClosureEvidence.None

/// Pairs the MethodDef token of each method of the fresh image with the running module's token.
let private methodTokenPairs (committed: HotReloadProjectGeneration) (fresh: DefinitionTokens) =
    [
        for KeyValue(key, freshToken) in fresh.Methods do
            match committed.Baseline.Definitions.Methods.TryFind key with
            | Some token -> freshToken, token
            | None -> ()
    ]

type private LineAnalysis =
    {
        Segments: LineShiftSegment list
        /// Running-module tokens of methods whose sequence points changed by more than a line shift.
        Recompile: int list
        /// The fresh sequence points by running-module token, or None without a usable fresh PDB.
        Fresh: Map<int, MethodSequencePoints> option
    }

/// Compares the sequence points of every method the edit does not update with the ones the
/// debugger holds. A uniform shift becomes a line update. Any other difference recompiles the
/// method so its debug information stays accurate.
let private analyzeLines (committed: Map<int, MethodSequencePoints>) (freshPdb: byte[] option) pairs (updatedTokens: Set<int>) =
    match freshPdb with
    | Some pdb when not committed.IsEmpty ->
        let freshPoints = decodeMethodSequencePoints pdb

        let segments, recompile =
            (([], []), pairs)
            ||> List.fold (fun (segments, recompile) (freshToken, token) ->
                if updatedTokens.Contains token then
                    segments, recompile
                else
                    match Map.tryFind token committed, Map.tryFind freshToken freshPoints with
                    | Some committedPoints, Some points ->
                        match compareMethodSequencePoints committedPoints points with
                        | SequencePointComparison.Identical ->
                            // A zero shift still takes part in the overlap check.
                            match tryCreateLineShiftSegment token committedPoints 0 with
                            | Some segment -> segment :: segments, recompile
                            | None -> segments, recompile
                        | SequencePointComparison.UniformLineShift lineDelta ->
                            match tryCreateLineShiftSegment token committedPoints lineDelta with
                            | Some segment -> segment :: segments, recompile
                            | None -> segments, token :: recompile
                        | SequencePointComparison.Different -> segments, token :: recompile
                    | None, None -> segments, recompile
                    | _ -> segments, token :: recompile)

        let _, overlapping = mergeLineShiftSegments segments

        {
            Segments = segments
            Recompile = [ yield! recompile; yield! overlapping ] |> List.distinct |> List.sort
            Fresh =
                pairs
                |> List.choose (fun (freshToken, token) -> Map.tryFind freshToken freshPoints |> Option.map (fun points -> token, points))
                |> Map.ofList
                |> Some
        }
    | _ ->
        {
            Segments = []
            Recompile = []
            Fresh = None
        }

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

let private emitBodies (session: HotReloadSession) methods (additions: DefinitionAdditions) (evidence: ClosureEvidence) image pdb =
    if List.isEmpty methods && additions = DefinitionAdditions.None then
        Ok ValueNone
    else
        let request =
            {
                Baseline = session.Project.Committed.Baseline
                UpdatedMethods = methods
                Additions = additions
                Image = image
                Pdb = pdb
                ProvenClosureClasses = evidence.ProvenClosureClasses
                FirstResumePoints = Set.ofSeq evidence.FirstResumePoints.Keys
            }

        match emitMethodBodyDelta request with
        | Error refusal -> refuse [ RudeEditDiagnostics.unsupported refusal.Message ]
        | Ok ValueNone -> Ok ValueNone
        | Ok(ValueSome delta) ->
            match delta.RequiredCapabilities |> List.filter (session.Capabilities.Supports >> not) with
            | [] -> Ok(ValueSome delta)
            | missing -> refuse [ RudeEditDiagnostics.notSupportedByRuntime missing ]

let private finish
    (session: HotReloadSession)
    fresh
    freshClosures
    (lines: LineAnalysis)
    (evidence: ClosureEvidence)
    (delta: IlxDelta voption)
    observed
    =
    let committed = session.Project.Committed

    // The state maps of the running module, with those of the state machines that got their first
    // resume points in this delta.
    let baseline =
        let baseline =
            delta
            |> ValueOption.map _.NextBaseline
            |> ValueOption.defaultValue committed.Baseline

        { baseline with
            EncMethodDebugInfos =
                (baseline.EncMethodDebugInfos, evidence.FirstResumePoints)
                ||> Map.fold (fun infos token states ->
                    let info =
                        infos.TryFind token |> Option.defaultValue EncMethodDebugInformation.Empty

                    Map.add
                        token
                        { info with
                            StateMachineStates = states
                        }
                        infos)
        }

    let recompiled =
        delta
        |> ValueOption.map (fun delta -> Set.ofList delta.UpdatedMethodTokens)
        |> ValueOption.defaultValue Set.empty

    // The debugger takes the sequence points of a recompiled method from the delta's PDB.
    let lineUpdates, _ =
        lines.Segments
        |> List.filter (fun segment -> not (recompiled.Contains segment.MethodToken))
        |> mergeLineShiftSegments

    if delta.IsNone && lineUpdates.IsEmpty then
        Error HotReloadError.NoChanges
    else
        match remapActiveStatements committed.SequencePoints lines.Fresh recompiled session.ActiveStatements with
        | Error messages ->
            let details = String.concat Environment.NewLine messages

            refuse
                [
                    RudeEditDiagnostics.unsupported
                        $"Updating an active statement requires restarting the application.{Environment.NewLine}{details}"
                ]
        | Ok activeStatementUpdates ->
            Ok
                {
                    Delta = delta
                    AddedOrChangedMethods = delta |> ValueOption.map methodBodies |> ValueOption.defaultValue []
                    SequencePointUpdates = lineUpdates
                    ActiveStatementUpdates = activeStatementUpdates
                    Pending =
                        {
                            Baseline = baseline
                            SequencePoints = lines.Fresh |> Option.defaultValue committed.SequencePoints
                            ImplementationFiles = fresh
                            Closures = freshClosures
                            Output = observed
                        }
                }

/// The proof for a project, given the closures of its fresh compile. A build with
/// --test:HotReloadDeltas names its closures by lambda occurrence. Its classes are proved by full
/// name from the trees of the two generations, and each paired method keeps its resume points,
/// unless it gets its first ones. A build without the flag gets the proof of an ordinary build.
/// Turning the flag on or off needs a restart.
let provedClosures (freshClosures: ClosureIdentity.ClosureOccurrences voption) : ClosureProof =
    fun committed cannotSuspend fresh image pdb ->
        match committed.Closures, freshClosures with
        | ValueNone, ValueNone -> ordinaryClosures committed cannotSuspend fresh image pdb
        | ValueSome committedClosures, ValueSome freshClosures ->
            match ordinaryClosures committed cannotSuspend fresh image pdb with
            | Error reasons -> Error reasons
            | Ok _ ->
                let pairs = methodTokenPairs committed fresh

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
                    ClosureIdentity.compare committedClosures committed.Baseline.Definitions.Types freshClosures fresh.Types

                let resumePoints =
                    ClosureIdentity.changedResumePoints
                        (committed.Baseline.EncMethodDebugInfos
                         |> Map.filter (fun token _ -> pairedTokens.Contains token))
                        freshDebugInfos
                        methodNames
                        cannotSuspend

                match List.distinct [ yield! proof.Refusals; yield! resumePoints.Refusals ] with
                | [] ->
                    Ok
                        {
                            ProvenClosureClasses = proof.ProvenClosureClasses
                            GeneratedTypes = proof.NewClasses
                            FirstResumePoints = resumePoints.FirstResumePoints
                        }
                | reasons -> Error reasons
        | _ ->
            Error
                [
                    "Turning --test:HotReloadDeltas on or off requires restarting the application."
                ]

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
    (proveClosures: ClosureProof)
    =
    let committed = session.Project.Committed

    let valsByStamp =
        Map.foldBack Map.add (valsByStamp committed.ImplementationFiles) (valsByStamp fresh)

    let signatureOf stamp =
        match valsByStamp.TryFind stamp with
        | Some var -> tryMemberSignature g var
        | None -> ValueNone

    let containingTypeOf stamp =
        valsByStamp.TryFind stamp |> Option.bind tryContainingTypeName

    let freshEntities = entitiesByStamp fresh

    let typeNameOf stamp =
        freshEntities.TryFind stamp |> Option.bind tryEntityTypeName

    let fieldTypeOf stamp name =
        freshEntities.TryFind stamp
        |> Option.bind (fun entity -> tryFieldTypeIdentity g entity name)

    let shapeOf stamp =
        match valsByStamp.TryFind stamp with
        | Some var when IsCompiledAsStaticProperty g var -> AddedValueShape.ModuleValue var.IsMutable
        | _ -> AddedValueShape.Method

    let diff = diffImplementations g committed.ImplementationFiles fresh

    let added, rudeEdits =
        diff.RudeEdits
        |> List.partition (fun edit -> isAddedEntity edit || isAddedValue edit || isAddedField edit)

    let addedEntities, addedMembers = added |> List.partition isAddedEntity
    let addedFields, addedValues = addedMembers |> List.partition isAddedField

    // An added type comes with its members. A module value of an added module still resolves,
    // because its field and the initializer that sets it are on the startup class of its file.
    let addedEntityStamps =
        addedEntities
        |> List.choose (fun edit -> edit.Symbol |> Option.map _.Stamp)
        |> Set.ofList

    let addedValues =
        addedValues
        |> List.filter (fun edit ->
            edit.Symbol
            |> Option.forall (fun symbol ->
                (shapeOf symbol.Stamp).IsModuleValue
                || valsByStamp.TryFind symbol.Stamp
                   |> Option.bind declaringEntityStamp
                   |> Option.forall (addedEntityStamps.Contains >> not)))

    match session.Project.Pending, rudeEdits with
    | Some _, _ -> refuse [ RudeEditDiagnostics.unsupported PendingUpdateMessage ]
    | None, _ :: _ -> refuse (RudeEditDiagnostics.ofRudeEdits diff.RudeEdits)
    | None, [] ->
        match resolveUpdatedMethods committed.Baseline.Definitions signatureOf diff.SemanticEdits with
        | Error messages -> refuse (messages |> List.map RudeEditDiagnostics.unsupported)
        | Ok updatedMethods when
            (not updatedMethods.IsEmpty
             || not added.IsEmpty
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
            let freshDefinitions = readImageDefinitions image

            let running = committed.Baseline.Definitions

            let types = resolveAddedTypes running freshDefinitions typeNameOf addedEntities

            let values =
                resolveAddedValues
                    running
                    freshDefinitions
                    signatureOf
                    containingTypeOf
                    shapeOf
                    (staticFieldReadBy image freshDefinitions)
                    (storesStaticField image freshDefinitions)
                    addedValues

            let fields =
                resolveAddedFields running freshDefinitions typeNameOf fieldTypeOf addedFields

            match types, values, fields with
            | Ok addedTypes, Ok addedValues, Ok addedFields ->
                let cannotSuspend =
                    match
                        diff.SemanticEdits
                        |> List.filter _.BaselineCannotSuspend
                        |> resolveUpdatedMethods committed.Baseline.Definitions signatureOf
                    with
                    | Ok methods -> methods |> List.choose running.Methods.TryFind |> Set.ofList
                    | Error _ -> Set.empty

                match proveClosures committed cannotSuspend freshDefinitions image pdb with
                | Error reasons -> refuse (reasons |> List.map RudeEditDiagnostics.unsupported)
                | Ok evidence ->
                    let pairs = methodTokenPairs committed freshDefinitions

                    let updatedMethods =
                        [ yield! updatedMethods; yield! addedValues.UpdatedInitializers ]
                        |> List.distinct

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

                    let outsideAddedTypes (declaringType: string) =
                        addedTypes
                        |> List.forall (fun name ->
                            declaringType <> name
                            && not (declaringType.StartsWith(name + ".", StringComparison.Ordinal)))

                    let additions =
                        {
                            Types = addedTypes
                            GeneratedTypes = evidence.GeneratedTypes
                            Methods =
                                addedValues.Methods
                                |> List.filter (fun key -> outsideAddedTypes key.DeclaringType)
                            Fields =
                                [
                                    yield!
                                        addedValues.Fields
                                        |> List.filter (fun key -> outsideAddedTypes key.DeclaringType)
                                    yield! addedFields
                                ]
                        }

                    emitBodies session methods additions evidence image pdb
                    |> Result.bind (fun delta -> finish session fresh freshClosures lines evidence delta observed)
            | _ ->
                let refusedBy result =
                    match result with
                    | Error refused -> refused
                    | Ok _ -> []

                refuse (RudeEditDiagnostics.ofRudeEdits [ yield! refusedBy types; yield! refusedBy values; yield! refusedBy fields ])
