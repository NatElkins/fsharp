/// Builds the update for one project of a hot reload session from a fresh on-disk compile.
module internal FSharp.Compiler.HotReload.SessionDelta

open System
open System.Buffers.Binary
open System.Collections.Immutable
open System.Reflection.Metadata

open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.AbstractIL.ILBinaryReader
open FSharp.Compiler.HotReload.DeltaBuilder
open FSharp.Compiler.HotReload.MemberSignatures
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

let private emitBodies (session: HotReloadSession) methods image pdb =
    match methods with
    | [] -> Ok ValueNone
    | methods ->
        let request =
            {
                Baseline = session.Project.Committed.Baseline
                UpdatedMethods = methods
                Image = image
                Pdb = pdb
                ProvenClosureClasses = Map.empty
            }

        match emitMethodBodyDelta request with
        | Error refusal -> refuse [ RudeEditDiagnostics.unsupported refusal.Message ]
        | Ok ValueNone -> Ok ValueNone
        | Ok(ValueSome delta) ->
            match delta.RequiredCapabilities |> List.filter (session.Capabilities.Supports >> not) with
            | [] -> Ok(ValueSome delta)
            | missing -> refuse [ RudeEditDiagnostics.notSupportedByRuntime missing ]

let private finish fresh (delta: IlxDelta voption) observed =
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
                        ImplementationFiles = fresh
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
            emitBodies session updatedMethods image pdb
            |> Result.bind (fun delta -> finish fresh delta observed)
