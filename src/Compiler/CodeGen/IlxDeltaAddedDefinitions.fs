/// Rows for the methods and fields that an edit adds to types the running module holds. The body
/// emitter asks for the token of an added definition while it rewrites the bodies, and for the
/// rows of every addition when it writes the delta.
module internal FSharp.Compiler.IlxDeltaAddedDefinitions

open System
open System.Collections.Generic
open System.Reflection
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335

open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.AbstractIL.DeltaMetadataTypes
open FSharp.Compiler.AbstractIL.ILDeltaHandles
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.HotReloadMetadataIdentity

/// The definitions that an edit adds to types the running module holds, keyed as
/// HotReloadMetadataIdentity reads them from the fresh image.
type DefinitionAdditions =
    {
        Methods: MethodDefinitionKey list
        Fields: FieldDefinitionKey list
    }

    static member None = { Methods = []; Fields = [] }

    member additions.IsEmpty =
        List.isEmpty additions.Methods && List.isEmpty additions.Fields

/// Why the emitter cannot write an addition. The emitter reports it as a BodyEditRefusal.
[<RequireQualifiedAccess>]
type AdditionRefusal =
    /// The fresh image does not hold the definition once, or the running module already holds it.
    | NotAnAddition of definition: string
    /// The addition needs metadata that the emitter does not write.
    | Unsupported of definition: string * reason: string
    /// A method that an earlier delta added changed more than its body.
    | Changed of definition: string * detail: string

exception AdditionRefused of AdditionRefusal

let private refuse refusal : 'T = raise (AdditionRefused refusal)

let private rowOf token = token &&& 0x00FFFFFF

let private tokenOf (table: TableName) row = (table.Index <<< 24) ||| row

let private entityToken (handle: EntityHandle) = MetadataTokens.GetToken handle

let private describeMethod (key: MethodDefinitionKey) = $"{key.DeclaringType}::{key.Name}"

let private describeField (key: FieldDefinitionKey) = $"{key.DeclaringType}::{key.Name}"

let private currentRowCount (baseline: HotReloadBaseline.FSharpEmitBaseline) (table: TableName) =
    baseline.Metadata.TableRowCounts[table.Index]
    + baseline.Chain.TableEntriesAdded[table.Index]

let private parameterShape (reader: MetadataReader) (methodDef: MethodDefinition) =
    methodDef.GetParameters()
    |> Seq.map (fun handle ->
        let parameter = reader.GetParameter handle
        int parameter.SequenceNumber, parameter.Attributes, reader.GetString parameter.Name)
    |> Seq.toList

/// The kind and name of the property or event that has the method as an accessor.
let private accessorOwner (reader: MetadataReader) (handle: MethodDefinitionHandle) =
    let declaringType =
        reader.GetTypeDefinition(reader.GetMethodDefinition(handle).GetDeclaringType())

    let isAccessor (accessors: MethodDefinitionHandle seq) = accessors |> Seq.contains handle

    let property =
        declaringType.GetProperties()
        |> Seq.tryPick (fun propertyHandle ->
            let property = reader.GetPropertyDefinition propertyHandle
            let accessors = property.GetAccessors()

            if isAccessor [ yield accessors.Getter; yield accessors.Setter; yield! accessors.Others ] then
                Some("an accessor of the property", reader.GetString property.Name)
            else
                None)

    match property with
    | Some _ -> property
    | None ->
        declaringType.GetEvents()
        |> Seq.tryPick (fun eventHandle ->
            let event = reader.GetEventDefinition eventHandle
            let accessors = event.GetAccessors()

            if
                isAccessor
                    [
                        yield accessors.Adder
                        yield accessors.Remover
                        yield accessors.Raiser
                        yield! accessors.Others
                    ]
            then
                Some("an accessor of the event", reader.GetString event.Name)
            else
                None)

/// A value type, or a type whose fields have a fixed layout, cannot take a new instance field.
let private hasFixedLayout (reader: MetadataReader) (typeDef: TypeDefinition) =
    let isValueType =
        typeDef.BaseType.Kind = HandleKind.TypeReference
        && (let baseType =
                reader.GetTypeReference(TypeReferenceHandle.op_Explicit typeDef.BaseType)

            reader.GetString baseType.Namespace = "System"
            && (match reader.GetString baseType.Name with
                | "ValueType"
                | "Enum" -> true
                | _ -> false))

    isValueType
    || typeDef.Attributes &&& TypeAttributes.LayoutMask <> TypeAttributes.AutoLayout

type AddedMethod =
    {
        Key: MethodDefinitionKey
        FreshHandle: MethodDefinitionHandle
        Row: int
        DeclaringTypeRow: int
    }

type AddedField =
    {
        Key: FieldDefinitionKey
        FreshHandle: FieldDefinitionHandle
        Row: int
        DeclaringTypeRow: int
    }

/// The row of a method that an earlier delta added, for a delta that updates its body. Refuses a
/// method that changed more than its body.
let updatedAddedMethodRow
    (fresh: MetadataReader)
    (freshHandle: MethodDefinitionHandle)
    (key: MethodDefinitionKey)
    row
    (added: HotReloadBaseline.AddedMethodDefinition)
    (remapSignature: byte[] -> byte[])
    : MethodDefinitionRowInfo =
    let methodDef = fresh.GetMethodDefinition freshHandle

    let changed detail =
        refuse (AdditionRefusal.Changed(describeMethod key, detail))

    if methodDef.Attributes <> added.Attributes then
        changed "its method attributes"

    if methodDef.ImplAttributes <> added.ImplAttributes then
        changed "its implementation flags"

    let signature = remapSignature (fresh.GetBlobBytes methodDef.Signature)

    if not (signature.AsSpan().SequenceEqual(ReadOnlySpan added.Signature)) then
        changed "its signature"

    if parameterShape fresh methodDef <> added.Parameters then
        changed "its parameters"

    {
        Key = key
        RowId = row
        IsAdded = false
        ParentTypeDefRowId = None
        Attributes = added.Attributes
        ImplAttributes = added.ImplAttributes
        Name = added.Name
        NameOffset = None
        Signature = added.Signature
        SignatureOffset = None
        FirstParameterRowId = None
        CodeRva = None
    }

/// The rows of the methods and fields that one delta adds. The constructor allocates the rows in
/// the row order of the fresh image and refuses an addition that needs rows this module does not
/// write: a new type, property or event, a generic method, a literal, static data, a parameter
/// with metadata, or an instance field of a value type.
type AddedDefinitions
    (
        baseline: HotReloadBaseline.FSharpEmitBaseline,
        fresh: MetadataReader,
        freshDefinitions: DefinitionTokens,
        additions: DefinitionAdditions
    ) =

    let declaringTypeRow (declaringType: TypeDefinitionHandle) =
        let name = typeDefinitionName fresh declaringType

        match baseline.Definitions.Types.TryFind name with
        | Some token -> rowOf token
        | None -> refuse (AdditionRefusal.Unsupported(name, "the type"))

    let freshTokens (keys: 'Key list) (freshTokens: Map<'Key, int>) (held: Map<'Key, int>) describe =
        keys
        |> List.distinct
        |> List.map (fun key ->
            match freshTokens.TryFind key with
            | Some token when not (held.ContainsKey key) -> key, token
            | _ -> refuse (AdditionRefusal.NotAnAddition(describe key)))
        |> List.sortBy snd

    let checkParameters name (methodDef: MethodDefinition) =
        for handle in methodDef.GetParameters() do
            let parameter = fresh.GetParameter handle
            let parameterName = $"{name}({fresh.GetString parameter.Name})"

            if parameter.SequenceNumber = 0 then
                refuse (AdditionRefusal.Unsupported(name, "metadata on the return value of"))

            if parameter.Attributes.HasFlag ParameterAttributes.HasDefault then
                refuse (AdditionRefusal.Unsupported(parameterName, "the parameter with a default value"))

            if parameter.Attributes.HasFlag ParameterAttributes.HasFieldMarshal then
                refuse (AdditionRefusal.Unsupported(parameterName, "the marshalled parameter"))

            if parameter.GetCustomAttributes().Count > 0 then
                refuse (AdditionRefusal.Unsupported(parameterName, "the parameter with custom attributes"))

    let methods =
        let firstRow = currentRowCount baseline TableNames.Method + 1

        freshTokens additions.Methods freshDefinitions.Methods baseline.Definitions.Methods describeMethod
        |> List.mapi (fun index (key, token) ->
            let handle = MetadataTokens.MethodDefinitionHandle(rowOf token)
            let methodDef = fresh.GetMethodDefinition handle
            let name = describeMethod key

            match accessorOwner fresh handle with
            | Some(reason, owner) -> refuse (AdditionRefusal.Unsupported($"{key.DeclaringType}::{owner}", reason))
            | None -> ()

            if methodDef.GetGenericParameters().Count > 0 then
                refuse (AdditionRefusal.Unsupported(name, "the generic method"))

            if methodDef.RelativeVirtualAddress = 0 then
                refuse (AdditionRefusal.Unsupported(name, "the method without an IL body"))

            checkParameters name methodDef

            ({
                Key = key
                FreshHandle = handle
                Row = firstRow + index
                DeclaringTypeRow = declaringTypeRow (methodDef.GetDeclaringType())
            }
            : AddedMethod))

    let fields =
        let firstRow = currentRowCount baseline TableNames.Field + 1

        freshTokens additions.Fields freshDefinitions.Fields baseline.Definitions.Fields describeField
        |> List.mapi (fun index (key, token) ->
            let handle = MetadataTokens.FieldDefinitionHandle(rowOf token)
            let field = fresh.GetFieldDefinition handle
            let name = describeField key
            let attributes = field.Attributes

            if attributes.HasFlag FieldAttributes.HasFieldRVA then
                refuse (AdditionRefusal.Unsupported(name, "static data"))

            if
                attributes.HasFlag FieldAttributes.Literal
                || attributes.HasFlag FieldAttributes.HasDefault
            then
                refuse (AdditionRefusal.Unsupported(name, "the literal field"))

            if attributes.HasFlag FieldAttributes.HasFieldMarshal then
                refuse (AdditionRefusal.Unsupported(name, "the marshalled field"))

            let declaringType = field.GetDeclaringType()

            if
                not (attributes.HasFlag FieldAttributes.Static)
                && hasFixedLayout fresh (fresh.GetTypeDefinition declaringType)
            then
                refuse (AdditionRefusal.Unsupported(name, "the instance field of a type with a fixed layout"))

            ({
                Key = key
                FreshHandle = handle
                Row = firstRow + index
                DeclaringTypeRow = declaringTypeRow declaringType
            }
            : AddedField))

    let tokens =
        let tokens = Dictionary<int, int>()

        for added in methods do
            tokens[entityToken (MethodDefinitionHandle.op_Implicit added.FreshHandle)] <- tokenOf TableNames.Method added.Row

        for added in fields do
            tokens[entityToken (FieldDefinitionHandle.op_Implicit added.FreshHandle)] <- tokenOf TableNames.Field added.Row

        tokens

    let isGenericType (handle: TypeDefinitionHandle) =
        fresh.GetTypeDefinition(handle).GetGenericParameters().Count > 0

    let isStatic (added: AddedField) =
        fresh.GetFieldDefinition(added.FreshHandle).Attributes.HasFlag FieldAttributes.Static

    /// The token of a method or field that this delta adds, by its token in the fresh image.
    member _.TryToken(freshToken: int) =
        match tokens.TryGetValue freshToken with
        | true, token -> ValueSome token
        | _ -> ValueNone

    member _.Methods = methods

    /// The TypeDef rows that declare an added method or field.
    member _.DeclaringTypeRows =
        [
            for added in methods do
                added.DeclaringTypeRow
            for added in fields do
                added.DeclaringTypeRow
        ]

    member _.TryMethod(freshHandle: MethodDefinitionHandle) =
        methods |> List.tryFind (fun added -> added.FreshHandle = freshHandle)

    member _.MethodRow(added: AddedMethod, remapSignature: byte[] -> byte[]) : MethodDefinitionRowInfo =
        let methodDef = fresh.GetMethodDefinition added.FreshHandle

        {
            Key = added.Key
            RowId = added.Row
            IsAdded = true
            ParentTypeDefRowId = Some added.DeclaringTypeRow
            Attributes = methodDef.Attributes
            ImplAttributes = methodDef.ImplAttributes
            Name = fresh.GetString methodDef.Name
            NameOffset = None
            Signature = remapSignature (fresh.GetBlobBytes methodDef.Signature)
            SignatureOffset = None
            FirstParameterRowId = None
            CodeRva = None
        }

    /// The Param rows of the added methods, in method row and sequence order.
    member _.ParameterRows: ParameterDefinitionRowInfo list =
        let firstRow = currentRowCount baseline TableNames.Param + 1

        methods
        |> List.collect (fun added ->
            fresh.GetMethodDefinition(added.FreshHandle).GetParameters()
            |> Seq.map (fun handle -> added.Key, fresh.GetParameter handle)
            |> Seq.toList)
        |> List.mapi (fun index (methodKey, parameter) ->
            {
                Key =
                    {
                        Method = methodKey
                        SequenceNumber = int parameter.SequenceNumber
                    }
                RowId = firstRow + index
                IsAdded = true
                Attributes = parameter.Attributes
                SequenceNumber = int parameter.SequenceNumber
                Name =
                    match fresh.GetString parameter.Name with
                    | "" -> None
                    | name -> Some name
                NameOffset = None
            })

    member _.FieldRows(remapSignature: byte[] -> byte[]) : FieldDefinitionRowInfo list =
        fields
        |> List.map (fun added ->
            let field = fresh.GetFieldDefinition added.FreshHandle

            {
                Key = added.Key
                RowId = added.Row
                IsAdded = true
                ParentTypeDefRowId = added.DeclaringTypeRow
                Attributes = field.Attributes
                Name = fresh.GetString field.Name
                NameOffset = None
                Signature = remapSignature (fresh.GetBlobBytes field.Signature)
                SignatureOffset = None
            })

    /// The CustomAttribute rows of the added methods and fields. They follow the table's sort key,
    /// the HasCustomAttribute parent, and keep the fresh order of each parent's attributes.
    member _.CustomAttributeRows(remapEntity: int -> int) : CustomAttributeRowInfo list =
        let firstRow = currentRowCount baseline TableNames.CustomAttribute + 1

        [
            for added in methods do
                for handle in fresh.GetMethodDefinition(added.FreshHandle).GetCustomAttributes() do
                    HCA_MethodDef(MethodDefHandle added.Row), handle
            for added in fields do
                for handle in fresh.GetFieldDefinition(added.FreshHandle).GetCustomAttributes() do
                    HCA_Field(FieldHandle added.Row), handle
        ]
        |> List.sortBy (fun (parent: HasCustomAttribute, _) -> (parent.RowId <<< 5) ||| parent.CodedTag)
        |> List.mapi (fun index (parent, handle) ->
            let attribute = fresh.GetCustomAttribute handle
            let constructor = remapEntity (entityToken attribute.Constructor)

            {
                RowId = firstRow + index
                Parent = parent
                Constructor =
                    if constructor >>> 24 = TableNames.Method.Index then
                        CAT_MethodDef(MethodDefHandle(rowOf constructor))
                    else
                        CAT_MemberRef(MemberRefHandle(rowOf constructor))
                Value = fresh.GetBlobBytes attribute.Value
                ValueOffset = None
            })

    member _.RequiredCapabilities =
        [
            if not (List.isEmpty methods) then
                EditAndContinueCapability.AddMethodToExistingType

            if
                methods
                |> List.exists (fun added -> isGenericType (fresh.GetMethodDefinition(added.FreshHandle).GetDeclaringType()))
            then
                EditAndContinueCapability.GenericAddMethodToExistingType

            if fields |> List.exists isStatic then
                EditAndContinueCapability.AddStaticFieldToExistingType

            if fields |> List.exists (isStatic >> not) then
                EditAndContinueCapability.AddInstanceFieldToExistingType

            if
                fields
                |> List.exists (fun added -> isGenericType (fresh.GetFieldDefinition(added.FreshHandle).GetDeclaringType()))
            then
                EditAndContinueCapability.GenericAddFieldToExistingType
        ]

    /// The definitions and the chain of the next baseline, given the rows that the delta wrote.
    member _.Extend
        (
            definitions: DefinitionTokens,
            chain: HotReloadBaseline.DeltaChain,
            methodRows: MethodDefinitionRowInfo list,
            fieldRows: FieldDefinitionRowInfo list,
            code: Map<int, byte[]>
        ) =
        let rowsByKey =
            methodRows
            |> List.filter _.IsAdded
            |> List.map (fun row -> row.Key, row)
            |> dict

        let nextDefinitions =
            { definitions with
                Methods =
                    (definitions.Methods, methods)
                    ||> List.fold (fun map added -> Map.add added.Key (tokenOf TableNames.Method added.Row) map)
                Fields =
                    (definitions.Fields, fields)
                    ||> List.fold (fun map added -> Map.add added.Key (tokenOf TableNames.Field added.Row) map)
            }

        let addedMethods =
            (chain.AddedMethods, methods)
            ||> List.fold (fun map added ->
                let row = rowsByKey[added.Key]

                let definition: HotReloadBaseline.AddedMethodDefinition =
                    {
                        Attributes = row.Attributes
                        ImplAttributes = row.ImplAttributes
                        Name = row.Name
                        Signature = row.Signature
                        Parameters = parameterShape fresh (fresh.GetMethodDefinition added.FreshHandle)
                        Code = code[added.Row]
                    }

                Map.add added.Row definition map)

        let addedFields =
            (chain.AddedFields, fieldRows)
            ||> List.fold (fun map row -> Map.add row.RowId row.Signature map)

        nextDefinitions,
        { chain with
            AddedMethods = addedMethods
            AddedFields = addedFields
        }
