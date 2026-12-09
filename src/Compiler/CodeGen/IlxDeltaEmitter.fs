module internal FSharp.Compiler.IlxDeltaEmitter

open System
open System.Collections.Generic
open System.Collections.Immutable
open System.Reflection
open System.Reflection.Emit
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open System.Runtime.InteropServices
open System.Security.Cryptography

open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.AbstractIL.DeltaMetadataTables
open FSharp.Compiler.AbstractIL.DeltaMetadataTypes
open FSharp.Compiler.AbstractIL.FSharpDeltaMetadataWriter
open FSharp.Compiler.AbstractIL.ILDeltaHandles
open FSharp.Compiler.AbstractIL.IlxDeltaStreams
open FSharp.Compiler.CodeGen
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.HotReloadMetadataIdentity
open FSharp.Compiler.IlxDeltaAddedDefinitions
open FSharp.Compiler.IlxDeltaMethodMetadata

[<RequireQualifiedAccess>]
type BodyEditRefusal =
    | MethodNotFound of method: string
    | MetadataChanged of definition: string * detail: string
    | UnsupportedAddition of definition: string * reason: string
    | NotAnAddition of definition: string
    | UnsupportedConstruct of detail: string
    | DebugInformationMismatch of detail: string
    | AmbiguousClosureIdentity of classes: string list

    member refusal.Message =
        match refusal with
        | MethodNotFound method -> $"The method '{method}' has no unique definition in both the running module and the edited compile."
        | MetadataChanged(definition, detail) -> $"'{definition}' changed {detail}, which a method body update cannot express."
        | UnsupportedAddition(definition, reason) -> $"The edit adds {reason} '{definition}', which a method body update cannot express."
        | NotAnAddition definition ->
            $"The edit declares '{definition}' as added, but the edited compile does not hold it as a new definition."
        | UnsupportedConstruct detail -> $"The edit uses {detail}, which a method body update cannot express."
        | DebugInformationMismatch detail -> $"The edited compile's portable PDB cannot be used: {detail}."
        | AmbiguousClosureIdentity classes ->
            let names = classes |> List.map (fun name -> $"'{name}'") |> String.concat ", "

            $"The edit changes the compiler-generated classes {names}, and the code that creates their instances changed in this edit or an earlier one. The running module cannot show that the instances it holds keep their lambdas."

type MethodBodyDeltaRequest =
    {
        Baseline: HotReloadBaseline.FSharpEmitBaseline
        UpdatedMethods: MethodDefinitionKey list
        Additions: DefinitionAdditions
        Image: byte[]
        Pdb: byte[] option
        ProvenClosureClasses: Map<int, int>
        FirstResumePoints: Set<int>
    }

type IlxDelta =
    {
        Metadata: byte[]
        IL: byte[]
        Pdb: byte[] option
        EncLog: (TableName * int * EditAndContinueOperation) array
        EncMap: (TableName * int) array
        UpdatedMethodTokens: int list
        UpdatedTypeTokens: int list
        UserStringUpdates: (int * int * string) list
        RequiredCapabilities: EditAndContinueCapability list
        GenerationId: Guid
        BaseGenerationId: Guid
        NextBaseline: HotReloadBaseline.FSharpEmitBaseline
    }

exception private Refused of BodyEditRefusal

let private refuse reason : 'T = raise (Refused reason)

let private rowOf token = token &&& 0x00FFFFFF

let private tableOf token = (token >>> 24) &&& 0xFF

let private tokenOf (table: TableName) row = (table.Index <<< 24) ||| row

let private entityToken (handle: EntityHandle) = MetadataTokens.GetToken handle

let private describeMethod (key: MethodDefinitionKey) = $"{key.DeclaringType}::{key.Name}"

let private describeField (key: FieldDefinitionKey) = $"{key.DeclaringType}::{key.Name}"

let private align4 value = (value + 3) &&& ~~~3

let private originalRowCount (baseline: HotReloadBaseline.FSharpEmitBaseline) (table: TableName) =
    baseline.Metadata.TableRowCounts[table.Index]

let private currentRowCount (baseline: HotReloadBaseline.FSharpEmitBaseline) (table: TableName) =
    originalRowCount baseline table + baseline.Chain.TableEntriesAdded[table.Index]

let private currentHeapOffsets (baseline: HotReloadBaseline.FSharpEmitBaseline) =
    let original = baseline.Metadata.HeapSizes
    let chain = baseline.Chain

    {
        StringHeapStart = original.StringHeapSize + chain.StringStreamLengthAdded
        BlobHeapStart = original.BlobHeapSize + chain.BlobStreamLengthAdded
        GuidHeapStart = original.GuidHeapSize + chain.GuidStreamLengthAdded
        UserStringHeapStart = original.UserStringHeapSize + chain.UserStringStreamLengthAdded
    }

/// Closures, object expressions and state machines. A name with '@' that starts with '<'
/// (startup code, private implementation details) is module infrastructure instead.
let private isClosureLikeName (name: string) =
    name.IndexOf('@') >= 0 && not (name.StartsWith("<", StringComparison.Ordinal))

let private opCodes =
    lazy
        (let table = Dictionary<int, OpCode>()

         for field in typeof<OpCodes>.GetFields(BindingFlags.Public ||| BindingFlags.Static) do
             let opCode = field.GetValue(null) :?> OpCode
             table[int (uint16 opCode.Value)] <- opCode

         table)

/// Rewrites the TypeDefOrRefOrSpec coded indexes in a signature blob (ECMA-335 II.23.2) and
/// fails closed on an element type it does not know.
let private remapSignatureBlob (isTypeSpecBlob: bool) (remapCodedIndex: int -> int) (signature: byte[]) : byte[] =
    if signature.Length = 0 then
        signature
    else
        let builder = BlobBuilder()
        let mutable pos = 0

        let fail (message: string) : 'T =
            refuse (BodyEditRefusal.UnsupportedConstruct $"a signature blob with {message} at offset %d{pos}")

        let peek () =
            if pos >= signature.Length then
                fail "an unexpected end"
            else
                int signature[pos]

        let readByte () =
            let value = peek ()
            pos <- pos + 1
            value

        let copyByte () = builder.WriteByte(byte (readByte ()))

        let compressedLength (first: int) =
            if first &&& 0x80 = 0 then
                1
            elif first &&& 0xC0 = 0x80 then
                2
            elif first &&& 0xE0 = 0xC0 then
                4
            else
                fail $"the invalid compressed integer lead byte 0x%02X{first}"

        let readCompressed () =
            let first = readByte ()

            match compressedLength first with
            | 1 -> first
            | 2 -> ((first &&& 0x3F) <<< 8) ||| readByte ()
            | _ ->
                let b2 = readByte ()
                let b3 = readByte ()
                let b4 = readByte ()
                ((first &&& 0x1F) <<< 24) ||| (b2 <<< 16) ||| (b3 <<< 8) ||| b4

        let copyCompressed () =
            for _ in 1 .. compressedLength (peek ()) do
                copyByte ()

        let remapCodedIndex () =
            builder.WriteCompressedInteger(remapCodedIndex (readCompressed ()))

        let rec copyModifiers () =
            if pos < signature.Length then
                match peek () with
                | 0x1F
                | 0x20 ->
                    copyByte ()
                    remapCodedIndex ()
                    copyModifiers ()
                | 0x45 ->
                    copyByte ()
                    copyModifiers ()
                | _ -> ()

        let rec copyType () =
            copyModifiers ()

            match readByte () with
            | 0x01
            | 0x02
            | 0x03
            | 0x04
            | 0x05
            | 0x06
            | 0x07
            | 0x08
            | 0x09
            | 0x0A
            | 0x0B
            | 0x0C
            | 0x0D
            | 0x0E
            | 0x16
            | 0x18
            | 0x19
            | 0x1C as code -> builder.WriteByte(byte code)
            | 0x0F
            | 0x10
            | 0x1D as code ->
                builder.WriteByte(byte code)
                copyType ()
            | 0x11
            | 0x12 as code ->
                builder.WriteByte(byte code)
                remapCodedIndex ()
            | 0x13
            | 0x1E as code ->
                builder.WriteByte(byte code)
                copyCompressed ()
            | 0x14 ->
                builder.WriteByte 0x14uy
                copyType ()
                copyCompressed ()
                let sizes = readCompressed ()
                builder.WriteCompressedInteger sizes

                for _ in 1..sizes do
                    copyCompressed ()

                let lowerBounds = readCompressed ()
                builder.WriteCompressedInteger lowerBounds

                for _ in 1..lowerBounds do
                    copyCompressed ()
            | 0x15 ->
                builder.WriteByte 0x15uy

                match readByte () with
                | 0x11
                | 0x12 as kind ->
                    builder.WriteByte(byte kind)
                    remapCodedIndex ()
                    let count = readCompressed ()
                    builder.WriteCompressedInteger count

                    for _ in 1..count do
                        copyType ()
                | kind -> fail $"the generic instantiation kind 0x%02X{kind}"
            | 0x1B ->
                builder.WriteByte 0x1Buy
                copyMethodSignature ()
            | code -> fail $"the element type 0x%02X{code}"

        and copyMethodSignature () =
            let callingConvention = readByte ()
            builder.WriteByte(byte callingConvention)

            if callingConvention &&& 0x10 <> 0 then
                copyCompressed ()

            let count = readCompressed ()
            builder.WriteCompressedInteger count
            copyType ()
            let mutable remaining = count

            while remaining > 0 do
                if peek () = 0x41 then
                    copyByte ()
                else
                    copyType ()
                    remaining <- remaining - 1

        let copyTypeList () =
            copyByte ()
            let count = readCompressed ()
            builder.WriteCompressedInteger count

            for _ in 1..count do
                copyType ()

        if isTypeSpecBlob then
            copyType ()
        else
            match peek () with
            | 0x06 ->
                copyByte ()
                copyType ()
            | 0x07
            | 0x0A -> copyTypeList ()
            | _ -> copyMethodSignature ()

        if pos <> signature.Length then
            fail "trailing bytes"

        builder.ToArray()

/// The reference rows that the running module already holds, by identity.
type private ReferenceIndex =
    {
        AssemblyRefs: Dictionary<FSharp.Compiler.AbstractIL.IL.ILAssemblyRef, int>
        TypeRefs: Dictionary<FSharp.Compiler.AbstractIL.IL.ILTypeRef, int>
        MemberRefs: Dictionary<HotReloadBaseline.MemberReferenceIdentity, int>
        TypeSpecs: Dictionary<byte[], int>
    }

let private addFirst (index: Dictionary<'Key, int>) key token =
    if not (index.ContainsKey key) then
        index[key] <- token

let private indexReferences (original: MetadataReader) (chain: HotReloadBaseline.DeltaChain) =
    let index =
        {
            AssemblyRefs = Dictionary()
            TypeRefs = Dictionary()
            MemberRefs = Dictionary(HashIdentity.Structural)
            TypeSpecs = Dictionary(HashIdentity.Structural)
        }

    for handle in original.AssemblyReferences do
        addFirst index.AssemblyRefs (assemblyReferenceIdentity original handle) (entityToken (AssemblyReferenceHandle.op_Implicit handle))

    for handle in original.TypeReferences do
        addFirst index.TypeRefs (typeReferenceIdentity original handle) (entityToken (TypeReferenceHandle.op_Implicit handle))

    for handle in original.MemberReferences do
        let row = original.GetMemberReference handle

        let identity: HotReloadBaseline.MemberReferenceIdentity =
            {
                Parent = entityToken row.Parent
                Name = original.GetString row.Name
                Signature = original.GetBlobBytes row.Signature
            }

        addFirst index.MemberRefs identity (entityToken (MemberReferenceHandle.op_Implicit handle))

    for row in 1 .. original.GetTableRowCount TableIndex.TypeSpec do
        let handle = MetadataTokens.TypeSpecificationHandle row

        let signature =
            original.GetBlobBytes(original.GetTypeSpecification(handle).Signature)

        addFirst index.TypeSpecs signature (entityToken (TypeSpecificationHandle.op_Implicit handle))

    for KeyValue(identity, token) in chain.AssemblyReferences do
        addFirst index.AssemblyRefs identity token

    for KeyValue(identity, token) in chain.TypeReferences do
        addFirst index.TypeRefs identity token

    for KeyValue(identity, token) in chain.MemberReferences do
        addFirst index.MemberRefs identity token

    for KeyValue(signature, token) in chain.TypeSpecifications do
        addFirst index.TypeSpecs signature token

    index

/// Maps the reference tokens of the fresh image into the running module's token space. A
/// reference whose identity the running module holds keeps that row; any other appends a row.
/// MethodSpec rows are always appended.
type private ReferenceRemapper
    (
        baseline: HotReloadBaseline.FSharpEmitBaseline,
        fresh: MetadataReader,
        references: ReferenceIndex,
        remapDefinition: (byte[] -> byte[]) -> int -> int
    ) =

    let mapped = Dictionary<int, int>()
    let lastRows = Dictionary<int, int>()

    let typeRefRows = ResizeArray<TypeReferenceRowInfo>()
    let memberRefRows = ResizeArray<MemberReferenceRowInfo>()
    let methodSpecRows = ResizeArray<MethodSpecificationRowInfo>()
    let typeSpecRows = ResizeArray<TypeSpecificationRowInfo>()
    let assemblyRefRows = ResizeArray<AssemblyReferenceRowInfo>()

    let addedAssemblyRefs =
        ResizeArray<FSharp.Compiler.AbstractIL.IL.ILAssemblyRef * int>()

    let addedTypeRefs = ResizeArray<FSharp.Compiler.AbstractIL.IL.ILTypeRef * int>()
    let addedMemberRefs = ResizeArray<HotReloadBaseline.MemberReferenceIdentity * int>()
    let addedTypeSpecs = ResizeArray<byte[] * int>()

    let allocate (table: TableName) =
        let row =
            match lastRows.TryGetValue table.Index with
            | true, last -> last + 1
            | _ -> currentRowCount baseline table + 1

        lastRows[table.Index] <- row
        row

    let memo freshToken (compute: unit -> int) =
        match mapped.TryGetValue freshToken with
        | true, token -> token
        | _ ->
            let token = compute ()
            mapped[freshToken] <- token
            token

    let reuseOrAppend (index: Dictionary<'Key, int>) (added: ResizeArray<'Key * int>) key (append: unit -> int) =
        match index.TryGetValue key with
        | true, token -> token
        | _ ->
            let token = append ()
            index[key] <- token
            added.Add((key, token))
            token

    let optionalString (handle: StringHandle) =
        match fresh.GetString handle with
        | "" -> None
        | value -> Some value

    let rec remapAssemblyRef (handle: AssemblyReferenceHandle) =
        memo (entityToken (AssemblyReferenceHandle.op_Implicit handle)) (fun () ->
            reuseOrAppend references.AssemblyRefs addedAssemblyRefs (assemblyReferenceIdentity fresh handle) (fun () ->
                let row = fresh.GetAssemblyReference handle
                let rowId = allocate TableNames.AssemblyRef

                assemblyRefRows.Add
                    {
                        RowId = rowId
                        Version = row.Version
                        Flags = row.Flags
                        PublicKeyOrToken = fresh.GetBlobBytes row.PublicKeyOrToken
                        PublicKeyOrTokenOffset = None
                        Name = fresh.GetString row.Name
                        NameOffset = None
                        Culture = optionalString row.Culture
                        CultureOffset = None
                        HashValue = fresh.GetBlobBytes row.HashValue
                        HashValueOffset = None
                    }

                tokenOf TableNames.AssemblyRef rowId))

    and remapTypeRef (handle: TypeReferenceHandle) =
        memo (entityToken (TypeReferenceHandle.op_Implicit handle)) (fun () ->
            let identity = typeReferenceIdentity fresh handle

            reuseOrAppend references.TypeRefs addedTypeRefs identity (fun () ->
                let row = fresh.GetTypeReference handle
                let scope = row.ResolutionScope

                let resolutionScope =
                    match scope.Kind with
                    | _ when scope.IsNil ->
                        refuse (BodyEditRefusal.UnsupportedConstruct $"the exported type reference '{identity.FullName}'")
                    | HandleKind.AssemblyReference ->
                        RS_AssemblyRef(AssemblyRefHandle(rowOf (remapAssemblyRef (AssemblyReferenceHandle.op_Explicit scope))))
                    | HandleKind.TypeReference -> RS_TypeRef(TypeRefHandle(rowOf (remapTypeRef (TypeReferenceHandle.op_Explicit scope))))
                    | HandleKind.ModuleDefinition -> RS_Module(ModuleHandle 1)
                    | _ ->
                        refuse (
                            BodyEditRefusal.UnsupportedConstruct
                                $"the type reference '{identity.FullName}', which resolves through a module reference"
                        )

                let rowId = allocate TableNames.TypeRef

                typeRefRows.Add
                    {
                        RowId = rowId
                        ResolutionScope = resolutionScope
                        Name = fresh.GetString row.Name
                        NameOffset = None
                        Namespace = fresh.GetString row.Namespace
                        NamespaceOffset = None
                    }

                tokenOf TableNames.TypeRef rowId))

    and remapTypeSpec (handle: TypeSpecificationHandle) =
        memo (entityToken (TypeSpecificationHandle.op_Implicit handle)) (fun () ->
            let signature =
                fresh.GetBlobBytes(fresh.GetTypeSpecification(handle).Signature)
                |> remapSignatureBlob true remapCodedIndex

            reuseOrAppend references.TypeSpecs addedTypeSpecs signature (fun () ->
                let rowId = allocate TableNames.TypeSpec

                typeSpecRows.Add
                    {
                        RowId = rowId
                        Signature = signature
                        SignatureOffset = None
                    }

                tokenOf TableNames.TypeSpec rowId))

    and remapMemberRef (handle: MemberReferenceHandle) =
        memo (entityToken (MemberReferenceHandle.op_Implicit handle)) (fun () ->
            let row = fresh.GetMemberReference handle
            let name = fresh.GetString row.Name

            let parent =
                match row.Parent.Kind with
                | HandleKind.TypeDefinition -> remapDefinitionToken (entityToken row.Parent)
                | HandleKind.TypeReference -> remapTypeRef (TypeReferenceHandle.op_Explicit row.Parent)
                | HandleKind.TypeSpecification -> remapTypeSpec (TypeSpecificationHandle.op_Explicit row.Parent)
                | kind -> refuse (BodyEditRefusal.UnsupportedConstruct $"the member reference '{name}' with a {kind} parent")

            let identity: HotReloadBaseline.MemberReferenceIdentity =
                {
                    Parent = parent
                    Name = name
                    Signature = fresh.GetBlobBytes row.Signature |> remapSignatureBlob false remapCodedIndex
                }

            reuseOrAppend references.MemberRefs addedMemberRefs identity (fun () ->
                let parentHandle =
                    match tableOf parent with
                    | 0x02 -> MRP_TypeDef(TypeDefHandle(rowOf parent))
                    | 0x01 -> MRP_TypeRef(TypeRefHandle(rowOf parent))
                    | _ -> MRP_TypeSpec(TypeSpecHandle(rowOf parent))

                let rowId = allocate TableNames.MemberRef

                memberRefRows.Add
                    {
                        RowId = rowId
                        Parent = parentHandle
                        Name = name
                        NameOffset = None
                        Signature = identity.Signature
                        SignatureOffset = None
                    }

                tokenOf TableNames.MemberRef rowId))

    and remapMethodSpec (handle: MethodSpecificationHandle) =
        memo (entityToken (MethodSpecificationHandle.op_Implicit handle)) (fun () ->
            let spec = fresh.GetMethodSpecification handle

            let method =
                match spec.Method.Kind with
                | HandleKind.MethodDefinition -> MDOR_MethodDef(MethodDefHandle(rowOf (remapDefinitionToken (entityToken spec.Method))))
                | _ -> MDOR_MemberRef(MemberRefHandle(rowOf (remapMemberRef (MemberReferenceHandle.op_Explicit spec.Method))))

            let rowId = allocate TableNames.MethodSpec

            methodSpecRows.Add
                {
                    RowId = rowId
                    Method = method
                    Signature = fresh.GetBlobBytes spec.Signature |> remapSignatureBlob false remapCodedIndex
                    SignatureOffset = None
                }

            tokenOf TableNames.MethodSpec rowId)

    and remapEntity (freshToken: int) =
        let row = rowOf freshToken

        match tableOf freshToken with
        | 0x02
        | 0x04
        | 0x06 -> remapDefinitionToken freshToken
        | 0x01 -> remapTypeRef (MetadataTokens.TypeReferenceHandle row)
        | 0x0A -> remapMemberRef (MetadataTokens.MemberReferenceHandle row)
        | 0x1B -> remapTypeSpec (MetadataTokens.TypeSpecificationHandle row)
        | 0x2B -> remapMethodSpec (MetadataTokens.MethodSpecificationHandle row)
        | table -> refuse (BodyEditRefusal.UnsupportedConstruct $"the IL token 0x%08X{freshToken} of table 0x%02X{table}")

    and remapDefinitionToken freshToken =
        remapDefinition (remapSignatureBlob false remapCodedIndex) freshToken

    and remapCodedIndex (coded: int) =
        let row = coded >>> 2

        if row = 0 then
            coded
        else
            let table =
                match coded &&& 0x3 with
                | 0 -> 0x02
                | 1 -> 0x01
                | 2 -> 0x1B
                | _ -> refuse (BodyEditRefusal.UnsupportedConstruct "a TypeDefOrRef coded index with an unknown tag")

            let token = remapEntity ((table <<< 24) ||| row)

            let tag =
                match tableOf token with
                | 0x02 -> 0
                | 0x01 -> 1
                | _ -> 2

            (rowOf token <<< 2) ||| tag

    member _.Entity freshToken = remapEntity freshToken

    member _.Signature(blob: byte[]) =
        remapSignatureBlob false remapCodedIndex blob

    member _.TypeRefRows = List.ofSeq typeRefRows
    member _.MemberRefRows = List.ofSeq memberRefRows
    member _.MethodSpecRows = List.ofSeq methodSpecRows
    member _.TypeSpecRows = List.ofSeq typeSpecRows
    member _.AssemblyRefRows = List.ofSeq assemblyRefRows

    member _.ExtendChain(chain: HotReloadBaseline.DeltaChain) =
        let extend map (added: ResizeArray<_>) =
            (map, added) ||> Seq.fold (fun map (key, token) -> Map.add key token map)

        { chain with
            AssemblyReferences = extend chain.AssemblyReferences addedAssemblyRefs
            TypeReferences = extend chain.TypeReferences addedTypeRefs
            MemberReferences = extend chain.MemberReferences addedMemberRefs
            TypeSpecifications = extend chain.TypeSpecifications addedTypeSpecs
        }

let private convertExceptionRegions (regions: ImmutableArray<ExceptionRegion>) : IlExceptionRegion[] =
    regions
    |> Seq.map (fun region ->
        ({
            Kind =
                match region.Kind with
                | ExceptionRegionKind.Filter -> IlExceptionRegionKind.Filter
                | ExceptionRegionKind.Finally -> IlExceptionRegionKind.Finally
                | ExceptionRegionKind.Fault -> IlExceptionRegionKind.Fault
                | _ -> IlExceptionRegionKind.Catch
            TryOffset = region.TryOffset
            TryLength = region.TryLength
            HandlerOffset = region.HandlerOffset
            HandlerLength = region.HandlerLength
            CatchTypeToken =
                if region.CatchType.IsNil then
                    0
                else
                    entityToken region.CatchType
            FilterOffset = region.FilterOffset
        }
        : IlExceptionRegion))
    |> Seq.toArray

/// The offset, operand type and opcode value of each token operand of a method body.
let private tokenOperands (methodName: string) (il: byte[]) =
    let operands = ResizeArray<struct (int * OperandType * int)>()
    let mutable offset = 0

    while offset < il.Length do
        let opCodeValue =
            if il[offset] = 0xFEuy then
                offset <- offset + 2
                0xFE00 ||| int il[offset - 1]
            else
                offset <- offset + 1
                int il[offset - 1]

        let operandType =
            match opCodes.Value.TryGetValue opCodeValue with
            | true, opCode -> opCode.OperandType
            | _ -> refuse (BodyEditRefusal.UnsupportedConstruct $"the unknown opcode 0x%04X{opCodeValue} in '{methodName}'")

        match operandType with
        | OperandType.InlineNone -> ()
        | OperandType.ShortInlineBrTarget
        | OperandType.ShortInlineI
        | OperandType.ShortInlineVar -> offset <- offset + 1
        | OperandType.InlineVar -> offset <- offset + 2
        | OperandType.InlineBrTarget
        | OperandType.InlineI
        | OperandType.ShortInlineR -> offset <- offset + 4
        | OperandType.InlineI8
        | OperandType.InlineR -> offset <- offset + 8
        | OperandType.InlineString
        | OperandType.InlineField
        | OperandType.InlineMethod
        | OperandType.InlineTok
        | OperandType.InlineType ->
            operands.Add(struct (offset, operandType, opCodeValue))
            offset <- offset + 4
        | OperandType.InlineSwitch -> offset <- offset + 4 + 4 * BitConverter.ToInt32(il, offset)
        | OperandType.InlineSig -> refuse (BodyEditRefusal.UnsupportedConstruct $"a calli instruction in '{methodName}'")
        | other -> refuse (BodyEditRefusal.UnsupportedConstruct $"the operand type {other} in '{methodName}'")

    operands

let private rewriteInstructions (methodName: string) (remapUserString: int -> int) (remapEntity: int -> int) (il: byte[]) =
    let rewritten = Array.copy il

    for struct (offset, operandType, _) in tokenOperands methodName il do
        let token = BitConverter.ToInt32(il, offset)

        let updated =
            if operandType = OperandType.InlineString then
                remapUserString token
            else
                remapEntity token

        Buffer.BlockCopy(BitConverter.GetBytes updated, 0, rewritten, offset, 4)

    rewritten

/// The type definition that a token names, declares the member it names, or instantiates.
let rec private definedType (reader: MetadataReader) (token: int) =
    let row = rowOf token

    match tableOf token with
    | 0x02 -> ValueSome(MetadataTokens.TypeDefinitionHandle row)
    | 0x04 -> ValueSome(reader.GetFieldDefinition(MetadataTokens.FieldDefinitionHandle row).GetDeclaringType())
    | 0x06 -> ValueSome(reader.GetMethodDefinition(MetadataTokens.MethodDefinitionHandle row).GetDeclaringType())
    | 0x0A -> definedType reader (entityToken (reader.GetMemberReference(MetadataTokens.MemberReferenceHandle row).Parent))
    | 0x1B ->
        let mutable signature =
            reader.GetBlobReader(reader.GetTypeSpecification(MetadataTokens.TypeSpecificationHandle row).Signature)

        if
            signature.ReadSignatureTypeCode() = SignatureTypeCode.GenericTypeInstance
            && signature.ReadSignatureTypeCode() = SignatureTypeCode.TypeHandle
        then
            definedType reader (entityToken (signature.ReadTypeHandle()))
        else
            ValueNone
    | 0x2B -> definedType reader (entityToken (reader.GetMethodSpecification(MetadataTokens.MethodSpecificationHandle row).Method))
    | _ -> ValueNone

/// The type definitions whose instances a method body creates: the declaring types of the constructors
/// that its newobj instructions call. An instruction that names a constructor in another way, such as
/// ldtoken or ldftn, creates no instance.
let private newObjectTypes (reader: MetadataReader) (methodName: string) (il: byte[]) =
    let newobj = int OpCodes.Newobj.Value

    [
        for struct (offset, _, opCode) in tokenOperands methodName il do
            if opCode = newobj then
                match definedType reader (BitConverter.ToInt32(il, offset)) with
                | ValueSome declaringType -> declaringType
                | ValueNone -> ()
    ]

/// A method body in a form that is equal for two compiles exactly when the bodies run the same code: tokens
/// as the running module numbers them, string literals by value and method instantiations by content.
let private methodCode
    (methodName: string)
    (reader: MetadataReader)
    (remapEntity: int -> int)
    (remapSignature: byte[] -> byte[])
    (body: MethodBodyBlock)
    (localSignature: byte[])
    =
    let il = nonNull (body.GetILBytes())
    let code = BlobBuilder()

    let writeBlob (blob: byte[]) =
        code.WriteCompressedInteger blob.Length
        code.WriteBytes blob

    let mutable last = 0

    for struct (offset, _, _) in tokenOperands methodName il do
        code.WriteBytes(il, last, offset - last)
        let token = BitConverter.ToInt32(il, offset)

        match tableOf token with
        | 0x70 ->
            let literal = reader.GetUserString(MetadataTokens.UserStringHandle(rowOf token))
            code.WriteInt32 0x70000000
            code.WriteCompressedInteger literal.Length
            code.WriteUTF16 literal
        | 0x2B ->
            // Each delta appends its method instantiations as new rows.
            let instantiation =
                reader.GetMethodSpecification(MetadataTokens.MethodSpecificationHandle(rowOf token))

            code.WriteInt32 0x2B000000
            code.WriteInt32(remapEntity (entityToken instantiation.Method))
            writeBlob (remapSignature (reader.GetBlobBytes instantiation.Signature))
        | _ -> code.WriteInt32(remapEntity token)

        last <- offset + 4

    code.WriteBytes(il, last, il.Length - last)
    code.WriteBoolean body.LocalVariablesInitialized
    writeBlob localSignature

    for region in body.ExceptionRegions do
        code.WriteInt32(int region.Kind)
        code.WriteInt32 region.TryOffset
        code.WriteInt32 region.TryLength
        code.WriteInt32 region.HandlerOffset
        code.WriteInt32 region.HandlerLength
        code.WriteInt32 region.FilterOffset

        code.WriteInt32(
            if region.CatchType.IsNil then
                0
            else
                remapEntity (entityToken region.CatchType)
        )

    code.ToArray()

let private primitiveDataSize (code: SignatureTypeCode) =
    match code with
    | SignatureTypeCode.Boolean
    | SignatureTypeCode.SByte
    | SignatureTypeCode.Byte -> ValueSome 1
    | SignatureTypeCode.Char
    | SignatureTypeCode.Int16
    | SignatureTypeCode.UInt16 -> ValueSome 2
    | SignatureTypeCode.Int32
    | SignatureTypeCode.UInt32
    | SignatureTypeCode.Single -> ValueSome 4
    | SignatureTypeCode.Int64
    | SignatureTypeCode.UInt64
    | SignatureTypeCode.Double -> ValueSome 8
    | _ -> ValueNone

/// The data of a field with a FieldRVA row, cut to the size of the field's type.
let private staticData (reader: MetadataReader) (image: PEReader) (handle: FieldDefinitionHandle) =
    let field = reader.GetFieldDefinition handle
    let mutable signature = reader.GetBlobReader field.Signature
    signature.ReadSignatureHeader() |> ignore

    let size =
        match signature.ReadSignatureTypeCode() with
        | SignatureTypeCode.TypeHandle ->
            match signature.ReadTypeHandle() with
            | typeHandle when typeHandle.Kind = HandleKind.TypeDefinition ->
                ValueSome(reader.GetTypeDefinition(TypeDefinitionHandle.op_Explicit typeHandle).GetLayout().Size)
            | _ -> ValueNone
        | code -> primitiveDataSize code

    let block = image.GetSectionData(field.GetRelativeVirtualAddress())

    match size with
    | ValueSome size when size > 0 && block.Length >= size -> ValueSome(Seq.toArray (block.GetContent(0, size)))
    | _ -> ValueNone

let private hasStaticData (field: FieldDefinition) =
    field.Attributes.HasFlag FieldAttributes.HasFieldRVA

type private EmittedMethod =
    {
        Key: MethodDefinitionKey
        Row: int
        FreshHandle: MethodDefinitionHandle
        Definition: MethodDefinitionRowInfo
        DeclaringTypeRow: int
        IsGenericContext: bool
        Body: MethodBodyUpdate
        /// The fresh body, as methodCode writes it.
        Code: byte[]
        /// The body differs from the code that the running module runs now.
        Changed: bool
        /// The fresh type definitions that the body refers to.
        Uses: HashSet<TypeDefinitionHandle>
    }

let private genericParameterShape (reader: MetadataReader) (methodDef: MethodDefinition) =
    methodDef.GetGenericParameters()
    |> Seq.map (fun handle ->
        let parameter = reader.GetGenericParameter handle
        parameter.Attributes, reader.GetString parameter.Name)
    |> Seq.toList

/// Converts the sequence points of a fresh method into a blob for the delta's portable PDB
/// (Portable PDB spec, MethodDebugInformation), pointing at the delta's local signature and
/// Document rows.
let private encodeSequencePoints
    (localSignatureRow: int)
    (singleDocument: bool)
    (documentRow: DocumentHandle -> int)
    (points: SequencePoint list)
    =
    let blob = BlobBuilder()
    blob.WriteCompressedInteger localSignatureRow
    let first = List.head points

    if not singleDocument then
        blob.WriteCompressedInteger(documentRow first.Document)

    let mutable previousOffset = ValueNone
    let mutable previousDocument = first.Document
    let mutable previousStart = ValueNone

    for point in points do
        if point.Document <> previousDocument then
            blob.WriteCompressedInteger 0
            blob.WriteCompressedInteger(documentRow point.Document)
            previousDocument <- point.Document

        match previousOffset with
        | ValueSome previous -> blob.WriteCompressedInteger(point.Offset - previous)
        | ValueNone -> blob.WriteCompressedInteger point.Offset

        previousOffset <- ValueSome point.Offset

        if point.IsHidden then
            blob.WriteCompressedInteger 0
            blob.WriteCompressedInteger 0
        else
            let lines = point.EndLine - point.StartLine
            let columns = point.EndColumn - point.StartColumn
            blob.WriteCompressedInteger lines

            if lines = 0 then
                blob.WriteCompressedInteger columns
            else
                blob.WriteCompressedSignedInteger columns

            match previousStart with
            | ValueSome(line, column) ->
                blob.WriteCompressedSignedInteger(point.StartLine - line)
                blob.WriteCompressedSignedInteger(point.StartColumn - column)
            | ValueNone ->
                blob.WriteCompressedInteger point.StartLine
                blob.WriteCompressedInteger point.StartColumn

            previousStart <- ValueSome(point.StartLine, point.StartColumn)

    blob.ToArray()

let private pdbContentIdProvider =
    Func<IEnumerable<Blob>, BlobContentId>(fun content ->
        use sha256 = SHA256.Create()
        let bytes = content |> Seq.collect _.GetBytes() |> Seq.toArray
        BlobContentId.FromHash(ImmutableArray.Create<byte>(sha256.ComputeHash bytes)))

/// A portable PDB delta with one MethodDebugInformation row per re-emitted method, in the row
/// order of the metadata delta's EncMap.
let private emitPdbDelta (freshPdb: MetadataReader) (methods: (EmittedMethod * int) list) =
    let metadata = MetadataBuilder()
    let documents = Dictionary<DocumentHandle, DocumentHandle>()

    let addDocument (handle: DocumentHandle) =
        match documents.TryGetValue handle with
        | true, added -> added
        | _ ->
            let document = freshPdb.GetDocument handle

            let added =
                metadata.AddDocument(
                    metadata.GetOrAddDocumentName(freshPdb.GetString document.Name),
                    metadata.GetOrAddGuid(freshPdb.GetGuid document.HashAlgorithm),
                    metadata.GetOrAddBlob(freshPdb.GetBlobBytes document.Hash),
                    metadata.GetOrAddGuid(freshPdb.GetGuid document.Language)
                )

            documents[handle] <- added
            added

    for emitted, localSignatureRow in methods do
        let points =
            if MetadataTokens.GetRowNumber emitted.FreshHandle > freshPdb.MethodDebugInformation.Count then
                []
            else
                let info = freshPdb.GetMethodDebugInformation emitted.FreshHandle

                if info.SequencePointsBlob.IsNil then
                    []
                else
                    List.ofSeq (info.GetSequencePoints())

        match points with
        | [] -> metadata.AddMethodDebugInformation(DocumentHandle(), BlobHandle()) |> ignore
        | first :: _ ->
            let singleDocument =
                points |> List.forall (fun point -> point.Document = first.Document)

            let documentRow handle =
                let document: EntityHandle = DocumentHandle.op_Implicit (addDocument handle)
                MetadataTokens.GetRowNumber document

            let blob = encodeSequencePoints localSignatureRow singleDocument documentRow points

            let document =
                if singleDocument then
                    addDocument first.Document
                else
                    DocumentHandle()

            metadata.AddMethodDebugInformation(document, metadata.GetOrAddBlob blob)
            |> ignore

        metadata.AddEncMapEntry(MetadataTokens.EntityHandle((0x31 <<< 24) ||| emitted.Row))

    let builder =
        PortablePdbBuilder(
            metadata,
            ImmutableArray.Create<int>(Array.zeroCreate MetadataTokens.TableCount),
            MethodDefinitionHandle(),
            pdbContentIdProvider
        )

    let blob = BlobBuilder()
    builder.Serialize blob |> ignore
    blob.ToArray()

let private validateFreshPdb (image: byte[]) (pdb: byte[] option) =
    match pdb, ILBaselineReader.readCodeViewContentIdFromBytes image with
    | None, _ -> refuse (BodyEditRefusal.DebugInformationMismatch "the baseline has a portable PDB, but the edit has none")
    | Some _, None -> refuse (BodyEditRefusal.DebugInformationMismatch "the edited image has no CodeView entry")
    | Some pdb, Some contentId ->
        match ILBaselineReader.readPortablePdbMetadata pdb with
        | Some metadata when metadata.ContentId.AsSpan().SequenceEqual(ReadOnlySpan contentId) -> pdb
        | _ -> refuse (BodyEditRefusal.DebugInformationMismatch "it was not written with the edited image")

type private Emission(request: MethodBodyDeltaRequest, original: PEReader, fresh: PEReader) =
    let baseline = request.Baseline
    let originalReader = original.GetMetadataReader()
    let freshReader = fresh.GetMetadataReader()
    let freshDefinitions = readDefinitionTokens freshReader

    // A state machine that gets its first resume points has new fields for the values and awaiters
    // that live across them. These are the new instance fields of the compiler-generated classes of
    // the running module, by the class that declares each. checkCreatedClasses admits them only on a
    // class that methods of request.FirstResumePoints alone construct.
    let stateMachineFields =
        if request.FirstResumePoints.IsEmpty then
            Map.empty
        else
            Map.ofList
                [
                    for KeyValue(key, token) in freshDefinitions.Fields do
                        let field =
                            freshReader.GetFieldDefinition(MetadataTokens.FieldDefinitionHandle(rowOf token))

                        let declaringType = field.GetDeclaringType()

                        if
                            not (field.Attributes.HasFlag FieldAttributes.Static)
                            && not (baseline.Definitions.Fields.ContainsKey key)
                            && baseline.Definitions.Types.ContainsKey(typeDefinitionName freshReader declaringType)
                            && isClosureLikeName (freshReader.GetString(freshReader.GetTypeDefinition(declaringType).Name))
                        then
                            key, declaringType
                ]

    let additions =
        AddedDefinitions(
            baseline,
            originalReader,
            freshReader,
            freshDefinitions,
            { request.Additions with
                Fields = [ yield! request.Additions.Fields; yield! stateMachineFields.Keys ]
            }
        )

    let builder =
        IlDeltaStreamBuilder((currentHeapOffsets baseline).UserStringHeapStart, currentRowCount baseline TableNames.StandAloneSig)

    let emitted = Dictionary<int, EmittedMethod * int>()
    let queuedMethods = HashSet<MethodDefinitionHandle>()
    let queue = Queue<MethodDefinitionHandle>()
    let checkedTypes = HashSet<TypeDefinitionHandle>()
    let userStrings = Dictionary<int, int * string>()
    let definitions = Dictionary<int, int>()
    let renamedParameterRows = ResizeArray<ParameterDefinitionRowInfo>()
    let attributeEdits = ResizeArray<int * AttributeEdit>()

    let originalRow (table: TableName) definition token =
        let row = rowOf token

        if row > originalRowCount baseline table then
            refuse (BodyEditRefusal.UnsupportedConstruct $"'{definition}' from an earlier delta")

        row

    let enqueueMethod handle =
        if queuedMethods.Add handle then
            queue.Enqueue handle

    let checkClosureType (handle: TypeDefinitionHandle) =
        if checkedTypes.Add handle then
            let name = typeDefinitionName freshReader handle

            let token =
                match baseline.Definitions.Types.TryFind name with
                | Some token -> token
                | None -> refuse (BodyEditRefusal.UnsupportedAddition(name, "the compiler-generated class"))

            let heldShape =
                match baseline.Chain.AddedTypes.TryFind(rowOf token) with
                | Some shape -> shape
                | None -> typeShape originalReader (MetadataTokens.TypeDefinitionHandle(originalRow TableNames.TypeDef name token))

            // The fields of a state machine that this delta or an earlier one adds to a class of the
            // running module are not in the shape that the module loaded.
            let isAddedField key =
                stateMachineFields.ContainsKey key
                || not (baseline.Chain.AddedTypes.ContainsKey(rowOf token))
                   && baseline.Definitions.Fields.TryFind key
                      |> Option.exists (fun field -> rowOf field > originalRowCount baseline TableNames.Field)

            let freshShape =
                let shape = typeShape freshReader handle

                { shape with
                    Fields = shape.Fields |> List.filter (fst >> isAddedField >> not)
                }

            if freshShape <> heldShape then
                refuse (BodyEditRefusal.MetadataChanged(name, "the shape of its compiler-generated class"))

            for method in freshReader.GetTypeDefinition(handle).GetMethods() do
                if freshReader.GetMethodDefinition(method).RelativeVirtualAddress <> 0 then
                    enqueueMethod method

    let isClosureLikeType (handle: TypeDefinitionHandle) =
        isClosureLikeName (freshReader.GetString(freshReader.GetTypeDefinition(handle).Name))

    let pairStaticData (handle: FieldDefinitionHandle) =
        let field = freshReader.GetFieldDefinition handle
        let key = fieldDefinitionKey freshReader handle

        let data =
            match staticData freshReader fresh handle with
            | ValueSome data -> data
            | ValueNone -> refuse (BodyEditRefusal.UnsupportedConstruct $"the static data field '{describeField key}' of unknown size")

        let candidates =
            match baseline.Definitions.Types.TryFind key.DeclaringType with
            | Some typeToken when rowOf typeToken <= originalRowCount baseline TableNames.TypeDef ->
                originalReader.GetTypeDefinition(MetadataTokens.TypeDefinitionHandle(rowOf typeToken)).GetFields()
                |> Seq.filter (fun candidate -> hasStaticData (originalReader.GetFieldDefinition candidate))
                |> Seq.toList
            | _ -> []

        let holdsSameData candidate =
            match staticData originalReader original candidate with
            | ValueSome existing -> existing.AsSpan().SequenceEqual(ReadOnlySpan data)
            | ValueNone -> false

        match candidates |> List.tryFind holdsSameData with
        | Some candidate when field.Attributes = originalReader.GetFieldDefinition(candidate).Attributes ->
            entityToken (FieldDefinitionHandle.op_Implicit candidate)
        | _ -> refuse (BodyEditRefusal.UnsupportedAddition(describeField key, "static data"))

    let checkSignature (remapSignature: byte[] -> byte[]) definition (held: byte[]) (fresh: BlobHandle) =
        let freshSignature = remapSignature (freshReader.GetBlobBytes fresh)

        if not (freshSignature.AsSpan().SequenceEqual(ReadOnlySpan held)) then
            refuse (BodyEditRefusal.MetadataChanged(definition, "its signature"))

    // The signature that the running module holds for a method or field: the one that an earlier
    // delta committed, or the original row's.
    let heldMethodSignature name token =
        match baseline.Chain.AddedMethods.TryFind(rowOf token) with
        | Some added -> added.Signature
        | None ->
            let original =
                originalReader.GetMethodDefinition(MetadataTokens.MethodDefinitionHandle(originalRow TableNames.Method name token))

            originalReader.GetBlobBytes original.Signature

    let heldFieldSignature name token =
        match baseline.Chain.AddedFields.TryFind(rowOf token) with
        | Some signature -> signature
        | None ->
            let original =
                originalReader.GetFieldDefinition(MetadataTokens.FieldDefinitionHandle(originalRow TableNames.Field name token))

            originalReader.GetBlobBytes original.Signature

    let lookupHeldDefinition remapSignature (freshToken: int) =
        let row = rowOf freshToken

        match tableOf freshToken with
        | 0x02 ->
            let handle = MetadataTokens.TypeDefinitionHandle row

            if isClosureLikeType handle then
                checkClosureType handle

            let name = typeDefinitionName freshReader handle

            match baseline.Definitions.Types.TryFind name with
            | Some token -> token
            | None -> refuse (BodyEditRefusal.UnsupportedAddition(name, "the type"))
        | 0x06 ->
            let handle = MetadataTokens.MethodDefinitionHandle row
            let method = freshReader.GetMethodDefinition handle
            let declaringType = method.GetDeclaringType()

            if isClosureLikeType declaringType then
                checkClosureType declaringType
            elif
                isClosureLikeName (freshReader.GetString method.Name)
                && method.RelativeVirtualAddress <> 0
            then
                enqueueMethod handle

            let key = methodDefinitionKey freshReader handle
            let name = describeMethod key

            match baseline.Definitions.Methods.TryFind key with
            | Some token ->
                checkSignature remapSignature name (heldMethodSignature name token) method.Signature
                token
            | None -> refuse (BodyEditRefusal.UnsupportedAddition(name, "the method"))
        | _ ->
            let handle = MetadataTokens.FieldDefinitionHandle row
            let field = freshReader.GetFieldDefinition handle

            if isClosureLikeType (field.GetDeclaringType()) then
                checkClosureType (field.GetDeclaringType())

            if hasStaticData field then
                pairStaticData handle
            else
                let key = fieldDefinitionKey freshReader handle
                let name = describeField key

                match baseline.Definitions.Fields.TryFind key with
                | Some token ->
                    checkSignature remapSignature name (heldFieldSignature name token) field.Signature
                    token
                | None -> refuse (BodyEditRefusal.UnsupportedAddition(name, "the field"))

    let lookupDefinition remapSignature freshToken =
        match additions.TryToken freshToken with
        | ValueSome token -> token
        | ValueNone -> lookupHeldDefinition remapSignature freshToken

    let remapDefinition remapSignature freshToken =
        match definitions.TryGetValue freshToken with
        | true, token -> token
        | _ ->
            let token = lookupDefinition remapSignature freshToken
            definitions[freshToken] <- token
            token

    let references =
        ReferenceRemapper(baseline, freshReader, indexReferences originalReader baseline.Chain, remapDefinition)

    let remapUserString freshToken =
        let literal =
            freshReader.GetUserString(MetadataTokens.UserStringHandle(rowOf freshToken))

        let token = builder.UserStringCalculator.GetOrAddUserString literal
        userStrings[token] <- (freshToken, literal)
        token

    let checkMetadata name (originalDef: MethodDefinition) (freshDef: MethodDefinition) =
        let changed detail =
            refuse (BodyEditRefusal.MetadataChanged(name, detail))

        if originalDef.Attributes <> freshDef.Attributes then
            changed "its method attributes"

        if originalDef.ImplAttributes <> freshDef.ImplAttributes then
            if (originalDef.ImplAttributes ^^^ freshDef.ImplAttributes).HasFlag(enum<MethodImplAttributes> 0x2000) then
                changed "its runtime-async implementation flag"
            else
                changed "its implementation flags"

        checkSignature references.Signature name (originalReader.GetBlobBytes originalDef.Signature) freshDef.Signature

        if
            genericParameterShape originalReader originalDef
            <> genericParameterShape freshReader freshDef
        then
            changed "its type parameters"

    // A held method keeps the attributes and default values of its parameters, and pairs its own
    // attributes with the rows that the running module holds.
    let editAttributes name row (originalDef: MethodDefinition voption) (freshDef: MethodDefinition) =
        if not (sameParameterAttributes originalReader originalDef freshReader freshDef references.Entity) then
            refuse (BodyEditRefusal.MetadataChanged(name, "the attributes of its parameters"))

        if not (sameParameterDefaults originalReader originalDef freshReader freshDef) then
            refuse (BodyEditRefusal.MetadataChanged(name, "the default values of its parameters"))

        match attributeEdit (heldAttributes baseline.Chain originalReader originalDef row) freshReader freshDef references.Entity row with
        | ValueSome edit -> attributeEdits.Add(row, edit)
        | ValueNone -> ()

    let emitMethod (freshHandle: MethodDefinitionHandle) =
        let key = methodDefinitionKey freshReader freshHandle
        let name = describeMethod key

        let freshDef = freshReader.GetMethodDefinition freshHandle

        // heldCode gives the code that the method ran with before any delta changed it, as methodCode
        // writes it. A method that this delta adds ran with no code.
        let row, definition, heldCode =
            match additions.TryMethod freshHandle with
            | Some addedMethod -> addedMethod.Row, additions.MethodRow(addedMethod, references.Signature), ValueNone
            | None ->
                let token =
                    match baseline.Definitions.Methods.TryFind key with
                    | Some token -> token
                    | None -> refuse (BodyEditRefusal.UnsupportedAddition(name, "the method"))

                match baseline.Chain.AddedMethods.TryFind(rowOf token) with
                | Some addedMethod ->
                    let row =
                        updatedAddedMethodRow freshReader freshHandle key (rowOf token) addedMethod references.Signature references.Entity

                    editAttributes name row.RowId ValueNone freshDef
                    row.RowId, row, ValueSome(fun () -> addedMethod.Code)
                | None ->
                    let row = originalRow TableNames.Method name token

                    let originalDef =
                        originalReader.GetMethodDefinition(MetadataTokens.MethodDefinitionHandle row)

                    checkMetadata name originalDef freshDef

                    match renamedParameters baseline.Chain.ParameterNames originalReader originalDef freshReader freshDef key with
                    | ValueSome rows -> renamedParameterRows.AddRange rows
                    | ValueNone -> refuse (BodyEditRefusal.MetadataChanged(name, "its parameters"))

                    editAttributes name row (ValueSome originalDef) freshDef

                    let originalCode () =
                        let originalBody = original.GetMethodBody originalDef.RelativeVirtualAddress

                        let originalLocalSignature =
                            if originalBody.LocalSignature.IsNil then
                                [||]
                            else
                                originalReader.GetBlobBytes(originalReader.GetStandaloneSignature(originalBody.LocalSignature).Signature)

                        methodCode name originalReader id id originalBody originalLocalSignature

                    row,
                    ({
                        Key = key
                        RowId = row
                        IsAdded = false
                        ParentTypeDefRowId = None
                        Attributes = originalDef.Attributes
                        ImplAttributes = originalDef.ImplAttributes
                        Name = originalReader.GetString originalDef.Name
                        NameOffset = Some(StringOffset(MetadataTokens.GetHeapOffset originalDef.Name))
                        Signature = originalReader.GetBlobBytes originalDef.Signature
                        SignatureOffset = Some(BlobOffset(MetadataTokens.GetHeapOffset originalDef.Signature))
                        FirstParameterRowId = None
                        CodeRva = None
                    }
                    : MethodDefinitionRowInfo),
                    ValueSome originalCode

        let uses = HashSet<TypeDefinitionHandle>()

        // AddedDefinitions admits an added method without a body only when it is abstract or the
        // runtime implements it. Its row has no code.
        let update, localSignature, code =
            if freshDef.RelativeVirtualAddress = 0 then
                if not definition.IsAdded then
                    refuse (BodyEditRefusal.MetadataChanged(name, "to a method without an IL body"))

                {
                    MethodToken = tokenOf TableNames.Method row
                    LocalSignatureToken = 0
                    CodeOffset = 0
                    CodeLength = 0
                },
                0,
                [||]
            else
                let body = fresh.GetMethodBody freshDef.RelativeVirtualAddress

                let remapEntity freshToken =
                    definedType freshReader freshToken |> ValueOption.iter (uses.Add >> ignore)
                    references.Entity freshToken

                let il =
                    rewriteInstructions name remapUserString remapEntity (nonNull (body.GetILBytes()))

                let localSignatureBlob =
                    if body.LocalSignature.IsNil then
                        [||]
                    else
                        freshReader.GetBlobBytes(freshReader.GetStandaloneSignature(body.LocalSignature).Signature)
                        |> references.Signature

                let localSignature =
                    if body.LocalSignature.IsNil then
                        0
                    else
                        builder.AddStandaloneSignature localSignatureBlob

                builder.AddMethodBody(
                    tokenOf TableNames.Method row,
                    localSignature,
                    il,
                    body.MaxStack,
                    body.LocalVariablesInitialized,
                    convertExceptionRegions body.ExceptionRegions,
                    references.Entity
                ),
                localSignature,
                methodCode name freshReader references.Entity references.Signature body localSignatureBlob

        let changed =
            match baseline.Chain.ChangedCode.TryFind(tokenOf TableNames.Method row), heldCode with
            | Some current, _ -> not (code.AsSpan().SequenceEqual(ReadOnlySpan current))
            | None, ValueSome heldCode -> not (code.AsSpan().SequenceEqual(ReadOnlySpan(heldCode ())))
            | None, ValueNone -> false

        let declaringType = freshDef.GetDeclaringType()

        // An added method needs the generic add capability instead, which AddedDefinitions reports.
        let isGenericContext =
            not definition.IsAdded
            && (freshDef.GetGenericParameters().Count > 0
                || freshReader.GetTypeDefinition(declaringType).GetGenericParameters().Count > 0)

        let declaringTypeRow =
            rowOf (references.Entity(entityToken (TypeDefinitionHandle.op_Implicit declaringType)))

        emitted[row] <-
            ({
                Key = key
                Row = row
                FreshHandle = freshHandle
                Definition = definition
                DeclaringTypeRow = declaringTypeRow
                IsGenericContext = isGenericContext
                Body = update
                Code = code
                Changed = changed
                Uses = uses
             },
             rowOf localSignature)

    // The compiler names a generated class after the position of its lambda, so reordered source can give
    // the class of one lambda the code of another, and an instance that exists keeps its class. When no
    // method that creates a class changes, every instance comes from a place that creates the same class in a
    // full build, so the class's new code is the code of its lambda. A creating method that changes keeps the
    // place of its classes only with the caller's proof. Without it a class may have moved, and its code
    // cannot change again before a restart. Returns the running classes that may move in this edit.
    let checkCreatedClasses () =
        let methods = emitted.Values |> Seq.map fst |> Seq.toList
        let unknown = ResizeArray<string>()
        let moved = ResizeArray<int>()
        let stateMachineTypes = HashSet<TypeDefinitionHandle>(stateMachineFields.Values)

        let declaringTypeOf (method: EmittedMethod) =
            freshReader.GetMethodDefinition(method.FreshHandle).GetDeclaringType()

        let refuseStateMachineFields handle =
            refuse (BodyEditRefusal.UnsupportedAddition(typeDefinitionName freshReader handle, "fields to the compiler-generated class"))

        // A state machine class takes new fields only when methods of request.FirstResumePoints alone
        // construct it. The class is sealed, so IL creates an instance only with a newobj of its constructor.
        // Another method that names the class, with any other instruction, holds an instance that a
        // constructor handed on, as backgroundTask hands its state machine to a closure that Task.Run
        // starts. That closure must be
        // one that the constructors alone create. It can start an instance after the update that a
        // constructor made before it. New fields that MoveNext sets before it reads them are safe for that
        // instance. A new captured value is not, because only a constructor sets it. The closure proof does
        // not prove a state machine whose captured values change, so the check of unknown classes below
        // refuses that edit.
        let admitsStateMachineFields handle (users: EmittedMethod list) =
            // Only the methods that name a class with new fields are read again, so other edits skip this.
            let constructs (user: EmittedMethod) =
                let methodDef = freshReader.GetMethodDefinition user.FreshHandle

                methodDef.RelativeVirtualAddress <> 0
                && newObjectTypes
                    freshReader
                    (describeMethod user.Key)
                    (nonNull (fresh.GetMethodBody(methodDef.RelativeVirtualAddress).GetILBytes()))
                   |> List.contains handle

            let constructors, holders = users |> List.partition constructs

            let isHandedOn (holder: EmittedMethod) =
                let closure = declaringTypeOf holder

                isClosureLikeType closure
                && not (stateMachineTypes.Contains closure)
                && methods
                   |> List.forall (fun method ->
                       declaringTypeOf method = closure
                       || not (method.Uses.Contains closure)
                       || constructors |> List.exists (fun constructor -> constructor.Row = method.Row))

            freshReader.GetTypeDefinition(handle).Attributes.HasFlag TypeAttributes.Sealed
            && not constructors.IsEmpty
            && constructors
               |> List.forall (fun constructor -> request.FirstResumePoints.Contains(tokenOf TableNames.Method constructor.Row))
            && List.forall isHandedOn holders

        for handle in stateMachineTypes do
            if not (checkedTypes.Contains handle) then
                refuseStateMachineFields handle

        for handle in checkedTypes do
            let own, others =
                methods
                |> List.partition (fun method -> freshReader.GetMethodDefinition(method.FreshHandle).GetDeclaringType() = handle)

            let creators = others |> List.filter _.Uses.Contains(handle)
            let name = typeDefinitionName freshReader handle
            let running = baseline.Definitions.Types[name]

            if
                stateMachineTypes.Contains handle
                && not (admitsStateMachineFields handle creators)
            then
                refuseStateMachineFields handle

            let keepsPlace =
                not (List.exists _.Changed creators)
                || request.ProvenClosureClasses.TryFind(entityToken (TypeDefinitionHandle.op_Implicit handle)) = Some running

            if not keepsPlace then
                moved.Add running

            if
                List.exists _.Changed own
                && (creators.IsEmpty
                    || not keepsPlace
                    || baseline.Chain.UnprovenClasses.Contains running)
            then
                unknown.Add name

        if unknown.Count > 0 then
            refuse (BodyEditRefusal.AmbiguousClosureIdentity(List.ofSeq unknown))

        moved

    member _.Run(updatedMethods: MethodDefinitionKey list) =
        for key in updatedMethods do
            match freshDefinitions.Methods.TryFind key, baseline.Definitions.Methods.TryFind key with
            | Some freshToken, Some _ -> enqueueMethod (MetadataTokens.MethodDefinitionHandle(rowOf freshToken))
            | _ -> refuse (BodyEditRefusal.MethodNotFound(describeMethod key))

        for addedMethod in additions.Methods do
            enqueueMethod addedMethod.FreshHandle

        while queue.Count > 0 do
            emitMethod (queue.Dequeue())

        let moved = checkCreatedClasses ()

        let methods =
            emitted.Values |> Seq.sortBy (fun (method, _) -> method.Row) |> Seq.toList

        let streams = builder.Build()

        // A method RVA of 0 means no body, so the IL stream starts with 4 padding bytes, as
        // Roslyn writes it.
        let ilPrefixLength = 4

        let bodies =
            streams.MethodBodies
            |> List.map (fun body ->
                { body with
                    CodeOffset = body.CodeOffset + ilPrefixLength
                })

        let bodiesByToken = bodies |> List.map (fun body -> body.MethodToken, body) |> dict

        let methodRows = methods |> List.map (fun (method, _) -> method.Definition)

        // The field signatures and attribute constructors can append reference rows, so these rows
        // are built before the writer reads the reference rows.
        let typeDefinitionRows = additions.TypeDefinitionRows references.Entity
        let interfaceImplRows = additions.InterfaceImplRows references.Entity
        let methodImplRows = additions.MethodImplRows references.Entity
        let fieldRows = additions.FieldRows references.Signature
        let propertyRows = additions.PropertyRows references.Signature
        let eventRows = additions.EventRows references.Entity
        let constraintRows = additions.GenericParamConstraintRows references.Entity

        let customAttributeRows =
            [
                for _, edit in attributeEdits do
                    yield! edit.Rows
                yield!
                    additions.CustomAttributeRows(
                        references.Entity,
                        [
                            for _, edit in attributeEdits do
                                yield! edit.Additions
                        ]
                    )
            ]

        let updates =
            methods
            |> List.map (fun (method, _) ->
                ({
                    MethodKey = method.Key
                    MethodToken = tokenOf TableNames.Method method.Row
                    MethodHandle = MethodDefHandle method.Row
                    Body =
                        match bodiesByToken.TryGetValue(tokenOf TableNames.Method method.Row) with
                        | true, body -> body
                        | _ -> method.Body
                }
                : MethodMetadataUpdate))

        let userStringUpdates =
            userStrings
            |> Seq.map (fun (KeyValue(token, (freshToken, literal))) -> freshToken, token, literal)
            |> Seq.sortBy (fun (_, token, _) -> token)
            |> Seq.toList

        let moduleDef = originalReader.GetModuleDefinition()
        let encId = Guid.NewGuid()
        let encBaseId = baseline.Chain.EncId

        let currentCounts =
            Array.init DeltaTokens.TableCount (fun index -> currentRowCount baseline (TableName.FromIndex index))

        let metadataDelta =
            emitWithTypeDefinitions
                (originalReader.GetString moduleDef.Name)
                (Some(StringOffset(MetadataTokens.GetHeapOffset moduleDef.Name)))
                (baseline.Chain.Ordinal + 1)
                encId
                encBaseId
                baseline.ModuleId
                typeDefinitionRows
                additions.NestedClassRows
                interfaceImplRows
                methodImplRows
                additions.ConstantRows
                methodRows
                [ yield! additions.ParameterRows; yield! renamedParameterRows ]
                fieldRows
                references.TypeRefRows
                references.MemberRefRows
                references.MethodSpecRows
                references.TypeSpecRows
                additions.GenericParamRows
                constraintRows
                references.AssemblyRefRows
                propertyRows
                eventRows
                additions.PropertyMapRows
                additions.EventMapRows
                additions.MethodSemanticsRows
                streams.StandaloneSignatures
                customAttributeRows
                userStringUpdates
                updates
                (currentHeapOffsets baseline)
                currentCounts

        let pdb =
            baseline.PortablePdb
            |> Option.map (fun _ ->
                let pdbBytes = validateFreshPdb request.Image request.Pdb

                use provider =
                    MetadataReaderProvider.FromPortablePdbImage(ImmutableCollectionsMarshal.AsImmutableArray pdbBytes)

                emitPdbDelta (provider.GetMetadataReader()) methods)

        let added = Array.zeroCreate DeltaTokens.TableCount

        for table, row in metadataDelta.EncMap do
            if row > currentCounts[table.Index] then
                added[table.Index] <- added[table.Index] + 1

        let definitions, chain =
            let addedCode =
                methods
                |> List.choose (fun (method, _) ->
                    if method.Definition.IsAdded then
                        Some(method.Row, method.Code)
                    else
                        None)
                |> Map.ofList

            additions.Extend(baseline.Definitions, references.ExtendChain baseline.Chain, methodRows, fieldRows, constraintRows, addedCode)

        let nextChain =
            { chain with
                MethodAttributes = nextMethodAttributes chain.MethodAttributes [ for row, _ in attributeEdits -> row ] customAttributeRows
                ParameterNames =
                    (chain.ParameterNames, renamedParameterRows)
                    ||> Seq.fold (fun names row -> Map.add row.RowId (Option.defaultValue "" row.Name) names)
                Ordinal = chain.Ordinal + 1
                EncId = encId
                TableEntriesAdded = Array.map2 (+) chain.TableEntriesAdded added
                StringStreamLengthAdded = chain.StringStreamLengthAdded + metadataDelta.HeapSizes.StringHeapSize
                UserStringStreamLengthAdded =
                    chain.UserStringStreamLengthAdded
                    + align4 metadataDelta.HeapSizes.UserStringHeapSize
                BlobStreamLengthAdded = chain.BlobStreamLengthAdded + align4 metadataDelta.HeapSizes.BlobHeapSize
                GuidStreamLengthAdded = metadataDelta.HeapSizes.GuidHeapSize
                ChangedCode =
                    (chain.ChangedCode, methods)
                    ||> List.fold (fun code (method, _) ->
                        if method.Changed then
                            Map.add (tokenOf TableNames.Method method.Row) method.Code code
                        else
                            code)
                UnprovenClasses = Set.union chain.UnprovenClasses (set moved)
            }

        {
            Metadata = metadataDelta.Metadata
            IL = Array.append (Array.zeroCreate ilPrefixLength) streams.IL
            Pdb = pdb
            EncLog = metadataDelta.EncLog
            EncMap = metadataDelta.EncMap
            UpdatedMethodTokens = methods |> List.map (fun (method, _) -> tokenOf TableNames.Method method.Row)
            UpdatedTypeTokens =
                [
                    for method, _ in methods do
                        method.DeclaringTypeRow
                    yield! additions.DeclaringTypeRows
                ]
                |> List.distinct
                |> List.sort
                |> List.map (tokenOf TableNames.TypeDef)
            UserStringUpdates = userStringUpdates
            RequiredCapabilities =
                [
                    EditAndContinueCapability.Baseline
                    if methods |> List.exists (fun (method, _) -> method.IsGenericContext) then
                        EditAndContinueCapability.GenericUpdateMethod
                    if renamedParameterRows.Count > 0 then
                        EditAndContinueCapability.UpdateParameters
                    if attributeEdits.Count > 0 then
                        EditAndContinueCapability.ChangeCustomAttributes
                    yield! additions.RequiredCapabilities
                ]
            GenerationId = encId
            BaseGenerationId = encBaseId
            NextBaseline =
                { baseline with
                    Definitions = definitions
                    Chain = nextChain
                }
        }

let emitMethodBodyDelta (request: MethodBodyDeltaRequest) =
    match List.distinct request.UpdatedMethods with
    | [] when request.Additions.IsEmpty -> Ok ValueNone
    | updatedMethods ->
        let owned =
            { request with
                Image = Array.copy request.Image
                Pdb = Option.map Array.copy request.Pdb
            }

        try
            use original =
                new PEReader(ImmutableCollectionsMarshal.AsImmutableArray owned.Baseline.Image)

            use fresh = new PEReader(ImmutableCollectionsMarshal.AsImmutableArray owned.Image)
            Ok(ValueSome(Emission(owned, original, fresh).Run updatedMethods))
        with
        | Refused refusal -> Error refusal
        | AdditionRefused(AdditionRefusal.NotAnAddition definition) -> Error(BodyEditRefusal.NotAnAddition definition)
        | AdditionRefused(AdditionRefusal.Unsupported(definition, reason)) -> Error(BodyEditRefusal.UnsupportedAddition(definition, reason))
        | AdditionRefused(AdditionRefusal.Changed(definition, detail)) -> Error(BodyEditRefusal.MetadataChanged(definition, detail))
