// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Rows for edits to the metadata of a method that the running module holds. Roslyn's deltas in
/// csharp_enc_reference set the shape: param_rename updates the Param row of a renamed parameter
/// in place, and attr_add, attr_change and attr_remove add, update and zero CustomAttribute rows.
module internal FSharp.Compiler.IlxDeltaMethodMetadata

open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335

open FSharp.Compiler.AbstractIL.DeltaMetadataTypes
open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.AbstractIL.ILDeltaHandles
open FSharp.Compiler.IlxDeltaAddedDefinitions

/// The Param rows of the parameters whose names differ from the names that the running module
/// holds, or ValueNone when the parameters changed more than their names. The held name of a row
/// is the one that an earlier delta wrote, or the original one. A renamed row writes its name
/// into this delta's string heap, because an offset into the fresh heap names something else in
/// the running module.
let renamedParameters
    (heldNames: Map<int, string>)
    (original: MetadataReader)
    (originalDef: MethodDefinition)
    (fresh: MetadataReader)
    (freshDef: MethodDefinition)
    (key: MethodDefinitionKey)
    =
    let held =
        [
            for handle in originalDef.GetParameters() do
                MetadataTokens.GetRowNumber(ParameterHandle.op_Implicit handle: EntityHandle), original.GetParameter handle
        ]

    let current =
        [
            for handle in freshDef.GetParameters() do
                fresh.GetParameter handle
        ]

    let sameShape (_, heldParameter: Parameter) (freshParameter: Parameter) =
        heldParameter.SequenceNumber = freshParameter.SequenceNumber
        && heldParameter.Attributes = freshParameter.Attributes

    if
        List.length held <> List.length current
        || not (List.forall2 sameShape held current)
    then
        ValueNone
    else
        ValueSome
            [
                for (row, heldParameter), freshParameter in List.zip held current do
                    let heldName =
                        heldNames.TryFind row
                        |> Option.defaultWith (fun () -> original.GetString heldParameter.Name)

                    let name = fresh.GetString freshParameter.Name

                    if name <> heldName then
                        ({
                            Key =
                                {
                                    Method = key
                                    SequenceNumber = int freshParameter.SequenceNumber
                                }
                            RowId = row
                            IsAdded = false
                            Attributes = freshParameter.Attributes
                            SequenceNumber = int freshParameter.SequenceNumber
                            Name = if name = "" then None else Some name
                            NameOffset = None
                        }
                        : ParameterDefinitionRowInfo)
            ]

let private attributeHandles (handles: CustomAttributeHandleCollection) = [ for handle in handles -> handle ]

/// The constructor token and value of each attribute, in row order.
let private attributeContents (reader: MetadataReader) (remapEntity: int -> int) (handles: CustomAttributeHandle list) =
    [
        for handle in handles do
            let attribute = reader.GetCustomAttribute handle
            remapEntity (MetadataTokens.GetToken attribute.Constructor), reader.GetBlobBytes attribute.Value
    ]

/// The attribute rows of a held method: the rows that the last delta to write them left, else the
/// rows of the original method. A method that a delta added has no original method.
let heldAttributes (chain: HotReloadBaseline.DeltaChain) (original: MetadataReader) (originalDef: MethodDefinition voption) row =
    match chain.MethodAttributes.TryFind row, originalDef with
    | Some rows, _ -> rows
    | None, ValueNone -> []
    | None, ValueSome originalDef ->
        let handles = attributeHandles (originalDef.GetCustomAttributes())

        List.map2
            (fun handle (constructor, value) ->
                ({
                    Row = MetadataTokens.GetRowNumber(CustomAttributeHandle.op_Implicit handle: EntityHandle)
                    Constructor = constructor
                    Value = value
                }
                : HotReloadBaseline.HeldCustomAttribute))
            handles
            (attributeContents original id handles)

/// An edit to the attributes of one held method.
type AttributeEdit =
    {
        /// The rows that the edit updates in place or zeroes.
        Rows: CustomAttributeRowInfo list
        /// The constructor token and value of each attribute that needs a new row.
        Additions: (HasCustomAttribute * int * byte[]) list
    }

/// A zeroed row deletes its attribute: Roslyn's attr_remove delta writes nil parent, constructor
/// and value columns, and the constructor keeps the MemberRef tag.
let private zeroedAttribute row =
    {
        RowId = row
        Parent = HCA_MethodDef(MethodDefHandle 0)
        Constructor = CAT_MemberRef(MemberRefHandle 0)
        Value = [||]
        ValueOffset = None
    }

/// Pairs the attributes of the fresh method with the rows that the running module holds, in order,
/// or ValueNone when they are the same. A shared position updates its row in place, a held row past
/// the fresh attributes is zeroed, and a fresh attribute past the held rows needs a new row.
let attributeEdit
    (held: HotReloadBaseline.HeldCustomAttribute list)
    (fresh: MetadataReader)
    (freshDef: MethodDefinition)
    (remapEntity: int -> int)
    row
    =
    let current =
        attributeContents fresh remapEntity (attributeHandles (freshDef.GetCustomAttributes()))

    let same (heldAttribute: HotReloadBaseline.HeldCustomAttribute) (constructor, value) =
        heldAttribute.Constructor = constructor && heldAttribute.Value = value

    if List.length held = List.length current && List.forall2 same held current then
        ValueNone
    else
        let parent = HCA_MethodDef(MethodDefHandle row)
        let shared = min held.Length current.Length

        ValueSome
            {
                Rows =
                    [
                        for heldAttribute, (constructor, value) in List.zip (List.take shared held) (List.take shared current) do
                            {
                                RowId = heldAttribute.Row
                                Parent = parent
                                Constructor = customAttributeType constructor
                                Value = value
                                ValueOffset = None
                            }
                        for heldAttribute in List.skip shared held do
                            zeroedAttribute heldAttribute.Row
                    ]
                Additions =
                    [
                        for constructor, value in List.skip shared current do
                            parent, constructor, value
                    ]
            }

/// The held attribute rows of each method after a delta, from the methods whose attributes it
/// edited and every attribute row that it wrote.
let nextMethodAttributes
    (held: Map<int, HotReloadBaseline.HeldCustomAttribute list>)
    (editedMethods: int list)
    (rows: CustomAttributeRowInfo list)
    =
    let written =
        rows
        |> List.choose (fun row ->
            match row.Parent, row.Constructor with
            | HCA_MethodDef parent, constructor when parent.RowId > 0 ->
                let constructorToken =
                    match constructor with
                    | CAT_MethodDef handle -> (TableNames.Method.Index <<< 24) ||| handle.RowId
                    | CAT_MemberRef handle -> (TableNames.MemberRef.Index <<< 24) ||| handle.RowId

                Some(
                    parent.RowId,
                    ({
                        Row = row.RowId
                        Constructor = constructorToken
                        Value = row.Value
                    }
                    : HotReloadBaseline.HeldCustomAttribute)
                )
            | _ -> None)
        |> List.groupBy fst

    let cleared =
        (held, editedMethods) ||> List.fold (fun map method -> Map.add method [] map)

    (cleared, written)
    ||> List.fold (fun map (method, attributes) -> Map.add method (attributes |> List.map snd |> List.sortBy _.Row) map)

/// Whether the parameters of the fresh method have the attributes that the running module holds.
/// Deltas write no attribute of a held parameter, and a method that a delta added has none.
let sameParameterAttributes
    (original: MetadataReader)
    (originalDef: MethodDefinition voption)
    (fresh: MetadataReader)
    (freshDef: MethodDefinition)
    (remapEntity: int -> int)
    =
    let attributes (reader: MetadataReader) (methodDef: MethodDefinition) remap =
        [
            for handle in methodDef.GetParameters() do
                let parameter = reader.GetParameter handle
                parameter.SequenceNumber, attributeContents reader remap (attributeHandles (parameter.GetCustomAttributes()))
        ]
        |> List.filter (snd >> List.isEmpty >> not)

    let held =
        match originalDef with
        | ValueSome originalDef -> attributes original originalDef id
        | ValueNone -> []

    attributes fresh freshDef remapEntity = held

/// Whether the parameters of the fresh method have the default values that the running module holds,
/// by type code and value. Deltas write no Constant row of a held parameter, and a method that a delta
/// added has none.
let sameParameterDefaults
    (original: MetadataReader)
    (originalDef: MethodDefinition voption)
    (fresh: MetadataReader)
    (freshDef: MethodDefinition)
    =
    let defaults (reader: MetadataReader) (methodDef: MethodDefinition) =
        [
            for handle in methodDef.GetParameters() do
                let parameter = reader.GetParameter handle
                let constant = parameter.GetDefaultValue()

                if not constant.IsNil then
                    let constant = reader.GetConstant constant
                    parameter.SequenceNumber, constant.TypeCode, reader.GetBlobBytes constant.Value
        ]

    let held =
        match originalDef with
        | ValueSome originalDef -> defaults original originalDef
        | ValueNone -> []

    defaults fresh freshDef = held
