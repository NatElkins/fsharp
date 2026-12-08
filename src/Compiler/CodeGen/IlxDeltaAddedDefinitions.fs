/// Rows for the methods, fields, properties and events that an edit adds to types the running
/// module holds. The body emitter asks for the token of an added definition while it rewrites the
/// bodies, and for the rows of every addition when it writes the delta.
module internal FSharp.Compiler.IlxDeltaAddedDefinitions

open System
open System.Collections.Generic
open System.Reflection
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335

open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.AbstractIL.DeltaMetadataTypes
open FSharp.Compiler.AbstractIL.ILDeltaHandles
open FSharp.Compiler.CodeGen
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.HotReloadMetadataIdentity
open FSharp.Compiler.TcGlobals

/// The definitions that an edit adds, keyed as HotReloadMetadataIdentity reads them from the fresh
/// image. An added type comes with its methods, fields, properties and events. A property or event
/// has no key here: the edit declares its accessors, and the property or event comes with them. A
/// framework type that the compiler embedded in the fresh image needs no declaration.
type DefinitionAdditions =
    {
        /// The types that the user declared, by typeDefinitionName. An added type comes with its
        /// nested types, which no type the running module holds can match.
        Types: string list
        /// The closure, object expression and state machine classes outside the added types that
        /// the caller matched to no class the running module holds, by typeDefinitionName. The
        /// emitter adds them as it adds declared types. Without this proof, it refuses a new
        /// compiler-generated class.
        GeneratedTypes: string list
        Methods: MethodDefinitionKey list
        Fields: FieldDefinitionKey list
    }

    static member None =
        {
            Types = []
            GeneratedTypes = []
            Methods = []
            Fields = []
        }

    member additions.IsEmpty =
        List.isEmpty additions.Types
        && List.isEmpty additions.GeneratedTypes
        && List.isEmpty additions.Methods
        && List.isEmpty additions.Fields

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

let private typeDefOrRef token =
    match token >>> 24 with
    | 0x02 -> TDR_TypeDef(TypeDefHandle(rowOf token))
    | 0x01 -> TDR_TypeRef(TypeRefHandle(rowOf token))
    | _ -> TDR_TypeSpec(TypeSpecHandle(rowOf token))

let private methodDefOrRef token =
    if token >>> 24 = TableNames.Method.Index then
        MDOR_MethodDef(MethodDefHandle(rowOf token))
    else
        MDOR_MemberRef(MemberRefHandle(rowOf token))

/// A closure, object expression or state machine class. Whether such a class is new depends on its
/// generated name, so the edit must list it among the generated types.
let private isCompilerGeneratedName (name: string) =
    name.IndexOf('@') >= 0 && not (name.StartsWith("<", StringComparison.Ordinal))

/// The name of a type of another assembly, for a TypeRef whose scope is an AssemblyRef.
let private referencedTypeName (reader: MetadataReader) (handle: EntityHandle) =
    if handle.Kind = HandleKind.TypeReference then
        let typeRef = reader.GetTypeReference(TypeReferenceHandle.op_Explicit handle)

        if typeRef.ResolutionScope.Kind = HandleKind.AssemblyReference then
            ValueSome $"{reader.GetString typeRef.Namespace}.{reader.GetString typeRef.Name}"
        else
            ValueNone
    else
        ValueNone

/// The attributes that IlxGenSupport puts on a type that it embeds. An F# source type carries
/// CompilationMappingAttribute, which is not among them.
let private embeddedTypeAttributes =
    set
        [
            "System.Runtime.CompilerServices.CompilerGeneratedAttribute"
            "System.Diagnostics.DebuggerNonUserCodeAttribute"
            "System.FlagsAttribute"
        ]

/// Whether a type that TcGlobals names as embeddable has the shape of one that the compiler embeds in
/// the module because the referenced framework lacks it, such as DynamicDependencyAttribute and its
/// DynamicallyAccessedMemberTypes enum. IlxGenSupport builds each as an internal top-level class: an
/// attribute marked CompilerGenerated, or a sealed Flags enum. CreateILModule leaves a type out when the
/// source declares one of that name.
let private hasEmbeddedFrameworkShape (reader: MetadataReader) (handle: TypeDefinitionHandle) =
    let typeDef = reader.GetTypeDefinition handle

    let attributes =
        [
            for attribute in typeDef.GetCustomAttributes() do
                let constructor = reader.GetCustomAttribute(attribute).Constructor

                if constructor.Kind = HandleKind.MemberReference then
                    referencedTypeName reader (reader.GetMemberReference(MemberReferenceHandle.op_Explicit constructor).Parent)
                else
                    ValueNone
        ]

    let marked name =
        List.contains (ValueSome name) attributes

    typeDef.GetDeclaringType().IsNil
    && typeDef.Attributes &&& TypeAttributes.VisibilityMask = TypeAttributes.NotPublic
    && typeDef.GetGenericParameters().Count = 0
    && typeDef.GetNestedTypes().IsEmpty
    && typeDef.GetInterfaceImplementations().Count = 0
    && typeDef.GetMethodImplementations().Count = 0
    && typeDef.GetEvents().Count = 0
    && attributes
       |> List.forall (function
           | ValueSome name -> embeddedTypeAttributes.Contains name
           | ValueNone -> false)
    && match referencedTypeName reader typeDef.BaseType with
       | ValueSome "System.Attribute" -> marked "System.Runtime.CompilerServices.CompilerGeneratedAttribute"
       | ValueSome "System.Enum" ->
           typeDef.Attributes.HasFlag TypeAttributes.Sealed
           && marked "System.FlagsAttribute"
       | _ -> false

/// The attributes, name and constraint tokens of each generic parameter of a method, with the
/// constraints mapped by remapEntity.
let private genericParameterShape (reader: MetadataReader) (methodDef: MethodDefinition) (remapEntity: int -> int) =
    [
        for handle in methodDef.GetGenericParameters() do
            let parameter = reader.GetGenericParameter handle

            parameter.Attributes,
            reader.GetString parameter.Name,
            [
                for constraintHandle in parameter.GetConstraints() do
                    remapEntity (entityToken (reader.GetGenericParameterConstraint(constraintHandle).Type))
            ]
    ]

let private currentRowCount (baseline: HotReloadBaseline.FSharpEmitBaseline) (table: TableName) =
    baseline.Metadata.TableRowCounts[table.Index]
    + baseline.Chain.TableEntriesAdded[table.Index]

/// A property or event, which owns its accessor methods.
[<RequireQualifiedAccess>]
type AccessorOwner =
    | Property of PropertyDefinitionHandle
    | Event of EventDefinitionHandle

/// The accessors of a property or event with their semantics, in the order Roslyn writes the
/// MethodSemantics rows of one owner.
let private accessors (reader: MetadataReader) (owner: AccessorOwner) =
    match owner with
    | AccessorOwner.Property handle ->
        let accessors = reader.GetPropertyDefinition(handle).GetAccessors()

        [
            MethodSemanticsAttributes.Getter, accessors.Getter
            MethodSemanticsAttributes.Setter, accessors.Setter
            for other in accessors.Others do
                MethodSemanticsAttributes.Other, other
        ]
    | AccessorOwner.Event handle ->
        let accessors = reader.GetEventDefinition(handle).GetAccessors()

        [
            MethodSemanticsAttributes.Adder, accessors.Adder
            MethodSemanticsAttributes.Remover, accessors.Remover
            MethodSemanticsAttributes.Raiser, accessors.Raiser
            for other in accessors.Others do
                MethodSemanticsAttributes.Other, other
        ]
    |> List.filter (fun (_, handle) -> not handle.IsNil)

let private ownerName (reader: MetadataReader) (owner: AccessorOwner) =
    match owner with
    | AccessorOwner.Property handle -> reader.GetString(reader.GetPropertyDefinition(handle).Name)
    | AccessorOwner.Event handle -> reader.GetString(reader.GetEventDefinition(handle).Name)

let private ownerKind (owner: AccessorOwner) =
    match owner with
    | AccessorOwner.Property _ -> "property"
    | AccessorOwner.Event _ -> "event"

/// The declaring type, name and index parameter types tell two properties apart. The property type
/// is left out, so a property that differs from a held one only in its type matches it and stays
/// refused.
let private propertyIdentity (key: PropertyDefinitionKey) =
    key.DeclaringType, key.Name, key.IndexParameterTypes

/// An event cannot be overloaded, so its declaring type and name tell it apart.
let private eventIdentity (key: EventDefinitionKey) = key.DeclaringType, key.Name

/// The property or event that has the method as an accessor.
let private accessorOwner (reader: MetadataReader) (handle: MethodDefinitionHandle) =
    let declaringType =
        reader.GetTypeDefinition(reader.GetMethodDefinition(handle).GetDeclaringType())

    let owners =
        [
            for property in declaringType.GetProperties() do
                AccessorOwner.Property property
            for event in declaringType.GetEvents() do
                AccessorOwner.Event event
        ]

    owners
    |> List.tryFind (fun owner -> accessors reader owner |> List.exists (fun (_, accessor) -> accessor = handle))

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

type AddedType =
    {
        Name: string
        FreshHandle: TypeDefinitionHandle
        Row: int
    }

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

/// A property or event that owns added accessors.
type AddedMember =
    {
        Owner: AccessorOwner
        Name: string
        DeclaringType: TypeDefinitionHandle
        DeclaringTypeRow: int
        /// The Property or Event row.
        Row: int
        /// The PropertyMap or EventMap row of the declaring type.
        MapRow: int
        /// The semantics and MethodDef row of each accessor.
        Accessors: (MethodSemanticsAttributes * int) list
    }

/// The properties and events that one delta adds, with the PropertyMap and EventMap rows that it
/// adds for their declaring types, by TypeDef row. A named record, since an anonymous one compiles
/// to a public type of the assembly.
type private AddedMembers =
    {
        Properties: AddedMember list
        Events: AddedMember list
        NewPropertyMaps: Map<int, int>
        NewEventMaps: Map<int, int>
    }

/// The CustomAttributeType coded index of an attribute constructor token.
let customAttributeType constructor =
    if constructor >>> 24 = TableNames.Method.Index then
        CAT_MethodDef(MethodDefHandle(rowOf constructor))
    else
        CAT_MemberRef(MemberRefHandle(rowOf constructor))

/// The row of a method that an earlier delta added, for a delta that updates its body. Refuses a
/// method that changed more than its body.
let updatedAddedMethodRow
    (fresh: MetadataReader)
    (freshHandle: MethodDefinitionHandle)
    (key: MethodDefinitionKey)
    row
    (added: HotReloadBaseline.AddedMethodDefinition)
    (remapSignature: byte[] -> byte[])
    (remapEntity: int -> int)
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

    if genericParameterShape fresh methodDef remapEntity <> added.GenericParameters then
        changed "its generic parameters"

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

/// The rows of the types, methods, fields, properties and events that one delta adds. The
/// constructor allocates the rows in the row order of the fresh image. A type is added with its
/// members, and a property or event with its accessors: the edit declares the accessor methods, and
/// the property or event must be new to its type. The constructor refuses an addition that needs
/// rows this module does not write: a generic or compiler-generated type, a type with an explicit
/// layout, a method without a body outside an added type, static data, a parameter or generic
/// parameter with metadata, or an instance field of a value type that the running module holds. A
/// literal field gets its Constant row. Besides the declared types, it adds each framework type that
/// the compiler embedded in the fresh image and the running module does not hold.
type AddedDefinitions
    (
        baseline: HotReloadBaseline.FSharpEmitBaseline,
        original: MetadataReader,
        fresh: MetadataReader,
        freshDefinitions: DefinitionTokens,
        additions: DefinitionAdditions
    ) =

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

    let types =
        let firstRow = currentRowCount baseline TableNames.TypeDef + 1
        let generated = set additions.GeneratedTypes

        let listed =
            freshTokens [ yield! additions.Types; yield! additions.GeneratedTypes ] freshDefinitions.Types baseline.Definitions.Types id
            |> List.map (fun (name, token) -> name, MetadataTokens.TypeDefinitionHandle(rowOf token))

        for name, handle in listed do
            if
                isCompilerGeneratedName (fresh.GetString(fresh.GetTypeDefinition(handle).Name))
                && not (generated.Contains name)
            then
                refuse (AdditionRefusal.Unsupported(name, "the compiler-generated class"))

        // The framework types that the compiler embedded for this edit and the running module lacks.
        // No source declares them, so no caller can. The name comes first, so the metadata of other
        // types is never read.
        let declared = listed |> List.map fst |> set

        let embedded =
            [
                for KeyValue(name, token) in freshDefinitions.Types do
                    if
                        TcGlobals.IsInEmbeddableKnownSet name
                        && not (baseline.Definitions.Types.ContainsKey name)
                        && not (declared.Contains name)
                    then
                        let handle = MetadataTokens.TypeDefinitionHandle(rowOf token)

                        if hasEmbeddedFrameworkShape fresh handle then
                            name, handle
            ]

        let rec withNested (handle: TypeDefinitionHandle) =
            [
                handle
                for nested in fresh.GetTypeDefinition(handle).GetNestedTypes() do
                    yield! withNested nested
            ]

        [ yield! listed; yield! embedded ]
        |> List.collect (snd >> withNested)
        |> List.distinct
        |> List.sortBy (fun handle -> MetadataTokens.GetRowNumber(TypeDefinitionHandle.op_Implicit handle: EntityHandle))
        |> List.mapi (fun index handle ->
            let typeDef = fresh.GetTypeDefinition handle
            let name = typeDefinitionName fresh handle

            if typeDef.GetGenericParameters().Count > 0 then
                refuse (AdditionRefusal.Unsupported(name, "the generic type"))

            if
                typeDef.Attributes &&& TypeAttributes.LayoutMask = TypeAttributes.ExplicitLayout
                || not (typeDef.GetLayout().IsDefault)
            then
                refuse (AdditionRefusal.Unsupported(name, "the type with an explicit layout"))

            for implementation in typeDef.GetInterfaceImplementations() do
                if fresh.GetInterfaceImplementation(implementation).GetCustomAttributes().Count > 0 then
                    refuse (AdditionRefusal.Unsupported(name, "the interface implementation with custom attributes"))

            {
                Name = name
                FreshHandle = handle
                Row = firstRow + index
            })

    let typeRows = types |> List.map (fun added -> added.FreshHandle, added.Row) |> dict

    let isAddedTypeRow row =
        row > currentRowCount baseline TableNames.TypeDef

    let declaringTypeRow (declaringType: TypeDefinitionHandle) =
        match typeRows.TryGetValue declaringType with
        | true, row -> row
        | _ ->
            let name = typeDefinitionName fresh declaringType

            match baseline.Definitions.Types.TryFind name with
            | Some token -> rowOf token
            | None -> refuse (AdditionRefusal.Unsupported(name, "the type"))

    let enclosingTypeRow (added: AddedType) =
        let enclosing = fresh.GetTypeDefinition(added.FreshHandle).GetDeclaringType()

        if enclosing.IsNil then
            None
        else
            Some(declaringTypeRow enclosing)

    /// The keys of the declared members and of the members of the added types.
    let memberKeys (declared: 'Key list) (handlesOf: TypeDefinition -> 'Handle seq) (keyOf: 'Handle -> 'Key) =
        [
            yield! declared
            for added in types do
                for handle in handlesOf (fresh.GetTypeDefinition added.FreshHandle) do
                    keyOf handle
        ]

    let methods =
        let firstRow = currentRowCount baseline TableNames.Method + 1

        let keys = memberKeys additions.Methods _.GetMethods() (methodDefinitionKey fresh)

        freshTokens keys freshDefinitions.Methods baseline.Definitions.Methods describeMethod
        |> List.mapi (fun index (key, token) ->
            let handle = MetadataTokens.MethodDefinitionHandle(rowOf token)
            let methodDef = fresh.GetMethodDefinition handle
            let name = describeMethod key

            for handle in methodDef.GetGenericParameters() do
                let parameter = fresh.GetGenericParameter handle

                let hasAttributes =
                    parameter.GetCustomAttributes().Count > 0
                    || parameter.GetConstraints()
                       |> Seq.exists (fun constraintHandle ->
                           fresh.GetGenericParameterConstraint(constraintHandle).GetCustomAttributes().Count > 0)

                if hasAttributes then
                    refuse (
                        AdditionRefusal.Unsupported(
                            $"{name}<{fresh.GetString parameter.Name}>",
                            "the generic parameter with custom attributes"
                        )
                    )

            // An interface or abstract class declares abstract methods, and a delegate type has
            // methods that the runtime implements. A type that the running module holds cannot
            // take either kind.
            let hasNoBody =
                methodDef.Attributes.HasFlag MethodAttributes.Abstract
                || methodDef.ImplAttributes &&& MethodImplAttributes.CodeTypeMask = MethodImplAttributes.Runtime

            if
                methodDef.RelativeVirtualAddress = 0
                && not (hasNoBody && typeRows.ContainsKey(methodDef.GetDeclaringType()))
            then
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

        let keys = memberKeys additions.Fields _.GetFields() (fieldDefinitionKey fresh)

        freshTokens keys freshDefinitions.Fields baseline.Definitions.Fields describeField
        |> List.mapi (fun index (key, token) ->
            let handle = MetadataTokens.FieldDefinitionHandle(rowOf token)
            let field = fresh.GetFieldDefinition handle
            let name = describeField key
            let attributes = field.Attributes

            if attributes.HasFlag FieldAttributes.HasFieldRVA then
                refuse (AdditionRefusal.Unsupported(name, "static data"))

            if attributes.HasFlag FieldAttributes.HasFieldMarshal then
                refuse (AdditionRefusal.Unsupported(name, "the marshalled field"))

            let declaringType = field.GetDeclaringType()

            if
                not (attributes.HasFlag FieldAttributes.Static)
                && not (typeRows.ContainsKey declaringType)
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

    /// The PropertyMap and EventMap rows of the original image, by TypeDef row.
    let originalMaps =
        lazy
            (match ILBaselineReader.BaselineMetadataReader.Create baseline.Image with
             | Some reader ->
                 let rows count (parentOf: int -> int option) =
                     [
                         for row in 1..count do
                             match parentOf row with
                             | Some parent -> parent, row
                             | None -> ()
                     ]
                     |> Map.ofList

                 rows reader.PropertyMapCount (reader.GetPropertyMap >> Option.map _.Parent),
                 rows reader.EventMapCount (reader.GetEventMap >> Option.map _.Parent)
             | None -> invalidOp "The baseline image has no metadata tables.")

    let members =
        let methodRows =
            methods |> List.map (fun added -> added.FreshHandle, added.Row) |> dict

        let owners =
            methods
            |> List.choose (fun added -> accessorOwner fresh added.FreshHandle |> Option.map (fun owner -> owner, added))
            |> List.distinctBy fst

        /// Whether the original type or an earlier delta holds the same property or event.
        let isHeld (owner: AccessorOwner) (declaringType: TypeDefinitionHandle) typeRow =
            let originalType = MetadataTokens.TypeDefinitionHandle typeRow

            let originalDef =
                if typeRow <= original.TypeDefinitions.Count then
                    ValueSome(original.GetTypeDefinition originalType)
                else
                    ValueNone

            match owner with
            | AccessorOwner.Property handle ->
                let identity = propertyIdentity (propertyDefinitionKey fresh declaringType handle)

                baseline.Chain.AddedProperties.Contains identity
                || originalDef
                   |> ValueOption.exists (fun typeDef ->
                       typeDef.GetProperties()
                       |> Seq.exists (fun held -> propertyIdentity (propertyDefinitionKey original originalType held) = identity))
            | AccessorOwner.Event handle ->
                let identity = eventIdentity (eventDefinitionKey fresh declaringType handle)

                baseline.Chain.AddedEvents.Contains identity
                || originalDef
                   |> ValueOption.exists (fun typeDef ->
                       typeDef.GetEvents()
                       |> Seq.exists (fun held -> eventIdentity (eventDefinitionKey original originalType held) = identity))

        let addMembers (table: TableName) (mapTable: TableName) originalMaps chainMaps ownerOf =
            let owned =
                owners
                |> List.choose (fun (owner, added: AddedMethod) -> ownerOf owner |> Option.map (fun handle -> handle, owner, added))
                |> List.sortBy (fun (handle, _, _) -> MetadataTokens.GetRowNumber(handle: EntityHandle))

            let newMaps =
                owned
                |> List.map (fun (_, _, added) -> added.DeclaringTypeRow)
                |> List.distinct
                |> List.filter (fun typeRow -> not (Map.containsKey typeRow originalMaps || Map.containsKey typeRow chainMaps))
                |> List.sort
                |> List.mapi (fun index typeRow -> typeRow, currentRowCount baseline mapTable + 1 + index)
                |> Map.ofList

            let mapRow typeRow =
                [ originalMaps; chainMaps; newMaps ] |> List.pick (Map.tryFind typeRow)

            owned
            |> List.mapi (fun index (_, owner, added) ->
                let declaringType = fresh.GetMethodDefinition(added.FreshHandle).GetDeclaringType()
                let name = ownerName fresh owner
                let describe = $"{typeDefinitionName fresh declaringType}::{name}"

                if isHeld owner declaringType added.DeclaringTypeRow then
                    refuse (AdditionRefusal.Unsupported(describe, $"an accessor of the existing {ownerKind owner}"))

                let accessorRows =
                    accessors fresh owner
                    |> List.map (fun (semantics, handle) ->
                        match methodRows.TryGetValue handle with
                        | true, row -> semantics, row
                        | _ -> refuse (AdditionRefusal.Unsupported(describe, $"the {ownerKind owner} without all of its accessors")))

                match owner with
                | AccessorOwner.Property handle when fresh.GetPropertyDefinition(handle).Attributes.HasFlag PropertyAttributes.HasDefault ->
                    refuse (AdditionRefusal.Unsupported(describe, "the property with a default value"))
                | _ -> ()

                {
                    Owner = owner
                    Name = name
                    DeclaringType = declaringType
                    DeclaringTypeRow = added.DeclaringTypeRow
                    Row = currentRowCount baseline table + 1 + index
                    MapRow = mapRow added.DeclaringTypeRow
                    Accessors = accessorRows
                }),
            newMaps

        let originalPropertyMaps, originalEventMaps =
            if List.isEmpty owners then
                Map.empty, Map.empty
            else
                originalMaps.Force()

        let properties, newPropertyMaps =
            addMembers TableNames.Property TableNames.PropertyMap originalPropertyMaps baseline.Chain.PropertyMaps (function
                | AccessorOwner.Property handle -> Some(PropertyDefinitionHandle.op_Implicit handle: EntityHandle)
                | _ -> None)

        let events, newEventMaps =
            addMembers TableNames.Event TableNames.EventMap originalEventMaps baseline.Chain.EventMaps (function
                | AccessorOwner.Event handle -> Some(EventDefinitionHandle.op_Implicit handle: EntityHandle)
                | _ -> None)

        {
            Properties = properties
            Events = events
            NewPropertyMaps = newPropertyMaps
            NewEventMaps = newEventMaps
        }

    let tokens =
        let tokens = Dictionary<int, int>()

        for added in types do
            tokens[entityToken (TypeDefinitionHandle.op_Implicit added.FreshHandle)] <- tokenOf TableNames.TypeDef added.Row

        for added in methods do
            tokens[entityToken (MethodDefinitionHandle.op_Implicit added.FreshHandle)] <- tokenOf TableNames.Method added.Row

        for added in fields do
            tokens[entityToken (FieldDefinitionHandle.op_Implicit added.FreshHandle)] <- tokenOf TableNames.Field added.Row

        tokens

    /// The added method, handle and GenericParam row of each generic parameter of the added
    /// methods, in method row and parameter number order.
    let genericParameters =
        let firstRow = currentRowCount baseline TableNames.GenericParam + 1

        methods
        |> List.collect (fun added ->
            fresh.GetMethodDefinition(added.FreshHandle).GetGenericParameters()
            |> Seq.map (fun handle -> added, handle)
            |> Seq.toList)
        |> List.mapi (fun index (added, handle) -> added, handle, firstRow + index)

    let isGenericType (handle: TypeDefinitionHandle) =
        fresh.GetTypeDefinition(handle).GetGenericParameters().Count > 0

    let isGenericMethod (added: AddedMethod) =
        let methodDef = fresh.GetMethodDefinition added.FreshHandle

        methodDef.GetGenericParameters().Count > 0
        || isGenericType (methodDef.GetDeclaringType())

    let isStatic (added: AddedField) =
        fresh.GetFieldDefinition(added.FreshHandle).Attributes.HasFlag FieldAttributes.Static

    /// The token of a type, method or field that this delta adds, by its token in the fresh image.
    member _.TryToken(freshToken: int) =
        match tokens.TryGetValue freshToken with
        | true, token -> ValueSome token
        | _ -> ValueNone

    member _.Methods = methods

    /// The added TypeDef rows and the TypeDef rows that declare an added method or field. A property
    /// or event has its accessors in its own type, so the methods name the types of added properties
    /// and events.
    member _.DeclaringTypeRows =
        [
            for added in types do
                added.Row
            for added in methods do
                added.DeclaringTypeRow
            for added in fields do
                added.DeclaringTypeRow
        ]

    member _.TryMethod(freshHandle: MethodDefinitionHandle) =
        methods |> List.tryFind (fun added -> added.FreshHandle = freshHandle)

    /// The TypeDef rows of the added types, with the base type mapped by remapEntity.
    member _.TypeDefinitionRows(remapEntity: int -> int) : TypeDefinitionRowInfo list =
        types
        |> List.map (fun added ->
            let typeDef = fresh.GetTypeDefinition added.FreshHandle

            {
                FullName = added.Name
                RowId = added.Row
                Attributes = typeDef.Attributes
                Name = fresh.GetString typeDef.Name
                NameOffset = None
                Namespace = fresh.GetString typeDef.Namespace
                NamespaceOffset = None
                Extends =
                    if typeDef.BaseType.IsNil then
                        None
                    else
                        Some(typeDefOrRef (remapEntity (entityToken typeDef.BaseType)))
                EnclosingTypeDefRowId = enclosingTypeRow added
            })

    /// The NestedClass rows of the added nested types, in nested type row order.
    member _.NestedClassRows: NestedClassRowInfo list =
        let firstRow = currentRowCount baseline TableNames.Nested + 1

        types
        |> List.choose (fun added -> enclosingTypeRow added |> Option.map (fun enclosing -> added.Row, enclosing))
        |> List.mapi (fun index (nested, enclosing) ->
            {
                RowId = firstRow + index
                NestedTypeDefRowId = nested
                EnclosingTypeDefRowId = enclosing
            })

    /// The InterfaceImpl rows of the added types, with each interface mapped by remapEntity.
    member _.InterfaceImplRows(remapEntity: int -> int) : InterfaceImplRowInfo list =
        let firstRow = currentRowCount baseline TableNames.InterfaceImpl + 1

        [
            for added in types do
                for handle in fresh.GetTypeDefinition(added.FreshHandle).GetInterfaceImplementations() do
                    added.Row, fresh.GetInterfaceImplementation(handle).Interface
        ]
        |> List.mapi (fun index (row, implemented) ->
            {
                RowId = firstRow + index
                ClassTypeDefRowId = row
                Interface = typeDefOrRef (remapEntity (entityToken implemented))
            })

    /// The MethodImpl rows of the added types, the explicit interface implementations of F#, with
    /// each method mapped by remapEntity.
    member _.MethodImplRows(remapEntity: int -> int) : MethodImplRowInfo list =
        let firstRow = currentRowCount baseline TableNames.MethodImpl + 1

        [
            for added in types do
                for handle in fresh.GetTypeDefinition(added.FreshHandle).GetMethodImplementations() do
                    let implementation = fresh.GetMethodImplementation handle
                    added.Row, implementation.MethodBody, implementation.MethodDeclaration
        ]
        |> List.mapi (fun index (row, body, declaration) ->
            {
                RowId = firstRow + index
                ClassTypeDefRowId = row
                MethodBody = methodDefOrRef (remapEntity (entityToken body))
                MethodDeclaration = methodDefOrRef (remapEntity (entityToken declaration))
            })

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

    /// The Constant rows of the added literal fields. The table is sorted by its parent, and the
    /// fields are in row order.
    member _.ConstantRows: ConstantRowInfo list =
        let firstRow = currentRowCount baseline TableNames.Constant + 1

        fields
        |> List.choose (fun added ->
            let value = fresh.GetFieldDefinition(added.FreshHandle).GetDefaultValue()

            if value.IsNil then
                None
            else
                Some(added.Row, fresh.GetConstant value))
        |> List.mapi (fun index (row, constant) ->
            {
                RowId = firstRow + index
                TypeCode = byte constant.TypeCode
                Parent = HC_Field(FieldHandle row)
                Value = fresh.GetBlobBytes constant.Value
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

    member _.GenericParamRows: GenericParamRowInfo list =
        genericParameters
        |> List.map (fun (added, handle, row) ->
            let parameter = fresh.GetGenericParameter handle

            {
                RowId = row
                Number = int parameter.Index
                Attributes = parameter.Attributes
                Owner = TOMD_MethodDef(MethodDefHandle added.Row)
                Name = fresh.GetString parameter.Name
                NameOffset = None
            })

    member _.GenericParamConstraintRows(remapEntity: int -> int) : GenericParamConstraintRowInfo list =
        let firstRow = currentRowCount baseline TableNames.GenericParamConstraint + 1

        [
            for _, handle, row in genericParameters do
                for constraintHandle in fresh.GetGenericParameter(handle).GetConstraints() do
                    row, fresh.GetGenericParameterConstraint(constraintHandle).Type
        ]
        |> List.mapi (fun index (owner, constraintType) ->
            {
                RowId = firstRow + index
                OwnerGenericParamRowId = owner
                Constraint = typeDefOrRef (remapEntity (entityToken constraintType))
            })

    member _.PropertyRows(remapSignature: byte[] -> byte[]) : PropertyDefinitionRowInfo list =
        members.Properties
        |> List.choose (fun added ->
            match added.Owner with
            | AccessorOwner.Property handle ->
                let property = fresh.GetPropertyDefinition handle

                Some
                    {
                        Key = propertyDefinitionKey fresh added.DeclaringType handle
                        RowId = added.Row
                        IsAdded = true
                        ParentPropertyMapRowId = Some added.MapRow
                        Name = added.Name
                        NameOffset = None
                        Signature = remapSignature (fresh.GetBlobBytes property.Signature)
                        SignatureOffset = None
                        Attributes = property.Attributes
                    }
            | AccessorOwner.Event _ -> None)

    member _.EventRows(remapEntity: int -> int) : EventDefinitionRowInfo list =
        members.Events
        |> List.choose (fun added ->
            match added.Owner with
            | AccessorOwner.Event handle ->
                let event = fresh.GetEventDefinition handle
                let eventType = remapEntity (entityToken event.Type)

                Some
                    {
                        Key = eventDefinitionKey fresh added.DeclaringType handle
                        RowId = added.Row
                        IsAdded = true
                        ParentEventMapRowId = Some added.MapRow
                        Name = added.Name
                        NameOffset = None
                        Attributes = event.Attributes
                        EventType = typeDefOrRef eventType
                    }
            | AccessorOwner.Property _ -> None)

    /// The PropertyMap rows for the types that get their first property.
    member _.PropertyMapRows: PropertyMapRowInfo list =
        [
            for KeyValue(typeRow, mapRow) in members.NewPropertyMaps do
                let first =
                    members.Properties |> List.find (fun added -> added.DeclaringTypeRow = typeRow)

                {
                    DeclaringType = typeDefinitionName fresh first.DeclaringType
                    RowId = mapRow
                    TypeDefRowId = typeRow
                    FirstPropertyRowId = Some first.Row
                    IsAdded = true
                }
        ]

    /// The EventMap rows for the types that get their first event.
    member _.EventMapRows: EventMapRowInfo list =
        [
            for KeyValue(typeRow, mapRow) in members.NewEventMaps do
                let first =
                    members.Events |> List.find (fun added -> added.DeclaringTypeRow = typeRow)

                {
                    DeclaringType = typeDefinitionName fresh first.DeclaringType
                    RowId = mapRow
                    TypeDefRowId = typeRow
                    FirstEventRowId = Some first.Row
                    IsAdded = true
                }
        ]

    /// The MethodSemantics rows of the added properties and events. The table is sorted by its
    /// HasSemantics association, so the rows are numbered in that order, each owner's accessors in
    /// the order of AccessorOwner.
    member _.MethodSemanticsRows: MethodSemanticsMetadataUpdate list =
        let firstRow = currentRowCount baseline TableNames.MethodSemantics + 1

        [
            for added in [ yield! members.Properties; yield! members.Events ] do
                let association =
                    match added.Owner with
                    | AccessorOwner.Property handle ->
                        MethodSemanticsAssociation.PropertyAssociation(propertyDefinitionKey fresh added.DeclaringType handle, added.Row)
                    | AccessorOwner.Event handle ->
                        MethodSemanticsAssociation.EventAssociation(eventDefinitionKey fresh added.DeclaringType handle, added.Row)

                for semantics, methodRow in added.Accessors do
                    association, semantics, methodRow
        ]
        |> List.sortBy (fun (association, _, _) -> association.HasSemanticsKey)
        |> List.mapi (fun index (association, semantics, methodRow) ->
            {
                RowId = firstRow + index
                MethodToken = tokenOf TableNames.Method methodRow
                Attributes = semantics
                IsAdded = true
                AssociationInfo = association
            })

    /// The CustomAttribute rows of the added definitions. They follow the table's sort key, the
    /// HasCustomAttribute parent, and keep the fresh order of each parent's attributes.
    /// The new CustomAttribute rows: the attributes of the added definitions, then the attributes
    /// that an edit adds to the held methods, by parent, constructor token and value.
    member _.CustomAttributeRows
        (remapEntity: int -> int, heldAdditions: (HasCustomAttribute * int * byte[]) list)
        : CustomAttributeRowInfo list =
        let firstRow = currentRowCount baseline TableNames.CustomAttribute + 1

        let attribute (parent: HasCustomAttribute, handle) =
            let attribute = fresh.GetCustomAttribute handle
            parent, remapEntity (entityToken attribute.Constructor), fresh.GetBlobBytes attribute.Value

        [
            for added in types do
                for handle in fresh.GetTypeDefinition(added.FreshHandle).GetCustomAttributes() do
                    HCA_TypeDef(TypeDefHandle added.Row), handle
            for added in methods do
                for handle in fresh.GetMethodDefinition(added.FreshHandle).GetCustomAttributes() do
                    HCA_MethodDef(MethodDefHandle added.Row), handle
            for added in fields do
                for handle in fresh.GetFieldDefinition(added.FreshHandle).GetCustomAttributes() do
                    HCA_Field(FieldHandle added.Row), handle
            for added in [ yield! members.Properties; yield! members.Events ] do
                match added.Owner with
                | AccessorOwner.Property handle ->
                    for attribute in fresh.GetPropertyDefinition(handle).GetCustomAttributes() do
                        HCA_Property(PropertyHandle added.Row), attribute
                | AccessorOwner.Event handle ->
                    for attribute in fresh.GetEventDefinition(handle).GetCustomAttributes() do
                        HCA_Event(EventHandle added.Row), attribute
        ]
        |> List.map attribute
        |> fun added -> [ yield! added; yield! heldAdditions ]
        |> List.sortBy (fun (parent: HasCustomAttribute, _, _) -> (parent.RowId <<< 5) ||| parent.CodedTag)
        |> List.mapi (fun index (parent, constructor, value) ->
            {
                RowId = firstRow + index
                Parent = parent
                Constructor = customAttributeType constructor
                Value = value
                ValueOffset = None
            })

    /// The capabilities that the added definitions need. The members of an added type need only
    /// NewTypeDefinition, except for a generic method and an explicit interface implementation.
    member _.RequiredCapabilities =
        let existingMethods =
            methods
            |> List.filter (fun added -> not (isAddedTypeRow added.DeclaringTypeRow))

        let existingFields =
            fields |> List.filter (fun added -> not (isAddedTypeRow added.DeclaringTypeRow))

        [
            if not (List.isEmpty types) then
                EditAndContinueCapability.NewTypeDefinition

            if
                types
                |> List.exists (fun added -> fresh.GetTypeDefinition(added.FreshHandle).GetMethodImplementations().Count > 0)
            then
                EditAndContinueCapability.AddExplicitInterfaceImplementation

            if not (List.isEmpty existingMethods) then
                EditAndContinueCapability.AddMethodToExistingType

            if methods |> List.exists isGenericMethod then
                EditAndContinueCapability.GenericAddMethodToExistingType

            if existingFields |> List.exists isStatic then
                EditAndContinueCapability.AddStaticFieldToExistingType

            if existingFields |> List.exists (isStatic >> not) then
                EditAndContinueCapability.AddInstanceFieldToExistingType

            if
                existingFields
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
            constraintRows: GenericParamConstraintRowInfo list,
            code: Map<int, byte[]>
        ) =
        let rowsByKey =
            methodRows
            |> List.filter _.IsAdded
            |> List.map (fun row -> row.Key, row)
            |> dict

        // The constraint tokens that the delta wrote, by the GenericParam row that owns them.
        let constraints =
            constraintRows
            |> List.groupBy _.OwnerGenericParamRowId
            |> List.map (fun (owner, rows) ->
                owner,
                rows
                |> List.map (fun row ->
                    let table =
                        match row.Constraint with
                        | TDR_TypeDef _ -> TableNames.TypeDef
                        | TDR_TypeRef _ -> TableNames.TypeRef
                        | TDR_TypeSpec _ -> TableNames.TypeSpec

                    tokenOf table row.Constraint.RowId))
            |> dict

        let genericParametersByMethod =
            genericParameters |> List.groupBy (fun (added, _, _) -> added.Row) |> dict

        let genericShape (added: AddedMethod) =
            match genericParametersByMethod.TryGetValue added.Row with
            | true, parameters ->
                [
                    for _, handle, row in parameters do
                        let parameter = fresh.GetGenericParameter handle

                        parameter.Attributes,
                        fresh.GetString parameter.Name,
                        match constraints.TryGetValue row with
                        | true, tokens -> tokens
                        | _ -> []
                ]
            | _ -> []

        let nextDefinitions =
            { definitions with
                Types =
                    (definitions.Types, types)
                    ||> List.fold (fun map added -> Map.add added.Name (tokenOf TableNames.TypeDef added.Row) map)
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
                        GenericParameters = genericShape added
                        Code = code[added.Row]
                    }

                Map.add added.Row definition map)

        let addedFields =
            (chain.AddedFields, fieldRows)
            ||> List.fold (fun map row -> Map.add row.RowId row.Signature map)

        let union (held: Map<int, int>) (added: Map<int, int>) =
            (held, added)
            ||> Map.fold (fun map typeRow mapRow -> Map.add typeRow mapRow map)

        nextDefinitions,
        { chain with
            AddedMethods = addedMethods
            AddedFields = addedFields
            PropertyMaps = union chain.PropertyMaps members.NewPropertyMaps
            EventMaps = union chain.EventMaps members.NewEventMaps
            AddedProperties =
                (chain.AddedProperties, members.Properties)
                ||> List.fold (fun keys added ->
                    match added.Owner with
                    | AccessorOwner.Property handle ->
                        Set.add (propertyIdentity (propertyDefinitionKey fresh added.DeclaringType handle)) keys
                    | AccessorOwner.Event _ -> keys)
            AddedTypes =
                (chain.AddedTypes, types)
                ||> List.fold (fun shapes added -> Map.add added.Row (typeShape fresh added.FreshHandle) shapes)
            AddedEvents =
                (chain.AddedEvents, members.Events)
                ||> List.fold (fun keys added ->
                    match added.Owner with
                    | AccessorOwner.Event handle -> Set.add (eventIdentity (eventDefinitionKey fresh added.DeclaringType handle)) keys
                    | AccessorOwner.Property _ -> keys)
        }
