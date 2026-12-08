// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Rows for edits to the metadata of a method that the original image holds. Roslyn's param_rename
/// delta in csharp_enc_reference updates the Param row of a renamed parameter in place.
module internal FSharp.Compiler.IlxDeltaMethodMetadata

open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335

open FSharp.Compiler.AbstractIL.DeltaMetadataTypes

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
