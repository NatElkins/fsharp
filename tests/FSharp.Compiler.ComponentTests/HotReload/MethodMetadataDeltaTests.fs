// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Deltas that change the metadata of a method that the running module holds, as Roslyn's
/// param_rename delta in csharp_enc_reference does: the MethodDef row updates and so does the Param
/// row of the renamed parameter.
module HotReload.MethodMetadataDeltaTests

open System
open System.Reflection
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open Xunit

open FSharp.Compiler
open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.IlxDeltaAddedDefinitions
open FSharp.Compiler.IlxDeltaEmitter
open FSharp.Test

open HotReload.CompiledImages

let private emitBodies (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) (updated: string list) =
    emitMethodBodyDelta
        {
            Baseline = baseline
            UpdatedMethods = updated |> List.map (methodKey image)
            Additions = DefinitionAdditions.None
            Image = image.Assembly
            Pdb = Some image.Pdb
            ProvenClosureClasses = Map.empty
        }

let private emitted result =
    match result with
    | Ok(ValueSome delta) -> delta
    | Ok ValueNone -> failwith "The request produced no delta."
    | Result.Error(refusal: BodyEditRefusal) -> failwith refusal.Message

let private renameSource (name: string) =
    $"""
module Sample

let shift ({name}: int) = {name} + 1

let getValue () = shift 41
"""

type private Renames =
    {
        Original: Image
        /// Renames amount to value.
        First: IlxDelta
        /// Renames value back to amount.
        Second: IlxDelta
    }

let private emitRenames assemblyName =
    let original = compileImage assemblyName (renameSource "amount")

    let first =
        emitBodies (baselineOf original) (compileImage assemblyName (renameSource "value")) [ "shift" ]
        |> emitted

    let second =
        emitBodies first.NextBaseline (compileImage assemblyName (renameSource "amount")) [ "shift" ]
        |> emitted

    {
        Original = original
        First = first
        Second = second
    }

let private parameterRow (methodName: string) (image: Image) =
    withImageReader image.Assembly (fun reader ->
        let shift = reader.GetMethodDefinition(findMethod reader methodName)
        MetadataTokens.GetRowNumber(ParameterHandle.op_Implicit (Seq.exactlyOne (shift.GetParameters())): EntityHandle))

let private paramUpdate row =
    TableNames.Param.Index, row, int EditAndContinueOperation.Default

[<Fact>]
let ``A renamed parameter updates its Param row in place in each generation`` () =
    let renames = emitRenames "ParameterRename"
    let row = parameterRow "shift" renames.Original
    let log1, map1 = encTables renames.First

    Assert.Contains(paramUpdate row, log1)
    Assert.Contains((TableNames.Param.Index, row), map1)

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.UpdateParameters ],
        renames.First.RequiredCapabilities
    )

    // Renaming back to the original name differs from the name that generation 1 gave the row.
    Assert.Contains(paramUpdate row, fst (encTables renames.Second))
    Assert.Contains(EditAndContinueCapability.UpdateParameters, renames.Second.RequiredCapabilities)

    // An edit that keeps the name of generation 1 leaves the row alone.
    let unchanged =
        emitBodies renames.First.NextBaseline (compileImage "ParameterRename" (renameSource "value")) [ "shift" ]
        |> emitted

    Assert.DoesNotContain(fst (encTables unchanged), fun (table, _, _) -> table = TableNames.Param.Index)
    Assert.Equal<EditAndContinueCapability list>([ EditAndContinueCapability.Baseline ], unchanged.RequiredCapabilities)

/// An extension member compiles to a static method whose first parameter is the receiver.
let private extensionSource (receiver: string) (increment: int) =
    $"""
namespace Sample

type C() = class end

module Extensions =
    type C with
        member {receiver}.M(x: int) = x + {increment}
"""

let private emitReceiverRename assemblyName =
    let original = compileImage assemblyName (extensionSource "this" 1)
    let fresh = compileImage assemblyName (extensionSource "that" 2)
    original, emitBodies (baselineOf original) fresh [ "C.M" ] |> emitted

[<Fact>]
let ``A renamed extension receiver updates its Param row`` () =
    let original, delta = emitReceiverRename "ReceiverRename"

    let receiverRow =
        withImageReader original.Assembly (fun reader ->
            let methodDef = reader.GetMethodDefinition(findMethod reader "C.M")
            MetadataTokens.GetRowNumber(ParameterHandle.op_Implicit (Seq.head (methodDef.GetParameters())): EntityHandle))

    let log, _ = encTables delta
    Assert.Contains(paramUpdate receiverRow, log)
    Assert.Equal(1, log |> Array.filter (fun (table, _, _) -> table = TableNames.Param.Index) |> Array.length)
    Assert.Contains(EditAndContinueCapability.UpdateParameters, delta.RequiredCapabilities)

[<Fact>]
let ``A parameter whose flags change is refused`` () =
    let source (attribute: string) =
        $"""
module Sample

type Ops =
    static member Shift({attribute}amount: int) = amount + 1

let getValue () = Ops.Shift 41
"""

    let original = compileImage "ParameterFlags" (source "")
    let fresh = compileImage "ParameterFlags" (source "[<System.Runtime.InteropServices.Optional>] ")

    Assert.Equal(
        Result.Error(BodyEditRefusal.MetadataChanged("Sample.Ops::Shift", "its parameters")),
        emitBodies (baselineOf original) fresh [ "Shift" ]
    )

let private attributeSource (description: string) =
    let attribute =
        if description = "" then
            ""
        else
            $"[<System.ComponentModel.Description(\"{description}\")>]"

    $"""
module Sample

{attribute}
let existing () = 1

let getValue () = existing () + 41
"""

type private AttributeEdits =
    {
        Original: Image
        /// Adds the attribute with "a".
        First: IlxDelta
        /// Changes the argument to "b".
        Second: IlxDelta
        /// Removes the attribute.
        Third: IlxDelta
    }

let private emitAttributeEdits assemblyName =
    let original = compileImage assemblyName (attributeSource "")

    let next (previous: HotReloadBaseline.FSharpEmitBaseline) description =
        emitBodies previous (compileImage assemblyName (attributeSource description)) [ "existing" ]
        |> emitted

    let first = next (baselineOf original) "a"
    let second = next first.NextBaseline "b"

    {
        Original = original
        First = first
        Second = second
        Third = next second.NextBaseline ""
    }

let private attributeRows (delta: IlxDelta) =
    fst (encTables delta)
    |> Array.choose (fun (table, row, _) -> if table = TableNames.CustomAttribute.Index then Some row else None)
    |> Array.toList

[<Fact>]
let ``An attribute added, changed and removed reuses one CustomAttribute row`` () =
    let edits = emitAttributeEdits "AttributeEdit"
    let baseline = baselineOf edits.Original
    let row = baseline.Metadata.TableRowCounts[TableNames.CustomAttribute.Index] + 1
    let existing = methodKey edits.Original "existing"
    let existingRow = baseline.Definitions.Methods[existing] &&& 0x00FFFFFF
    let changeAttributes = [ EditAndContinueCapability.Baseline; EditAndContinueCapability.ChangeCustomAttributes ]

    // Generation 1 adds the row, generation 2 updates it in place, and generation 3 zeroes it.
    for delta in [ edits.First; edits.Second; edits.Third ] do
        Assert.Equal<int list>([ row ], attributeRows delta)
        Assert.Contains((TableNames.CustomAttribute.Index, row), snd (encTables delta))
        Assert.Equal<EditAndContinueCapability list>(changeAttributes, delta.RequiredCapabilities)

    withDeltaReader edits.First.Metadata (fun reader ->
        let attribute = reader.GetCustomAttribute(MetadataTokens.CustomAttributeHandle 1)
        Assert.Equal(0x06000000 ||| existingRow, MetadataTokens.GetToken attribute.Parent))

    withDeltaReader edits.Third.Metadata (fun reader ->
        let attribute = reader.GetCustomAttribute(MetadataTokens.CustomAttributeHandle 1)
        Assert.True(attribute.Parent.IsNil, "The zeroed row keeps a parent")
        Assert.True(attribute.Constructor.IsNil, "The zeroed row keeps a constructor")
        Assert.True(attribute.Value.IsNil, "The zeroed row keeps a value"))

    Assert.Equal<int list>([ row ], edits.Second.NextBaseline.Chain.MethodAttributes[existingRow] |> List.map _.Row)
    Assert.Empty(edits.Third.NextBaseline.Chain.MethodAttributes[existingRow])

    // The same attribute again is no attribute edit.
    let unchanged =
        emitBodies edits.First.NextBaseline (compileImage "AttributeEdit" (attributeSource "a")) [ "existing" ]
        |> emitted

    Assert.Empty(attributeRows unchanged)
    Assert.Equal<EditAndContinueCapability list>([ EditAndContinueCapability.Baseline ], unchanged.RequiredCapabilities)

[<Fact>]
let ``An attribute added to a parameter is refused`` () =
    let source (attribute: string) =
        $"""
module Sample

let shift ({attribute}amount: int) = amount + 1

let getValue () = shift 41
"""

    let original = compileImage "ParameterAttribute" (source "")

    let fresh =
        compileImage "ParameterAttribute" (source "[<System.ComponentModel.Description(\"a\")>] ")

    Assert.Equal(
        Result.Error(BodyEditRefusal.MetadataChanged("Sample::shift", "the attributes of its parameters")),
        emitBodies (baselineOf original) fresh [ "shift" ]
    )

let private optionalSource (name: string) (defaultValue: int) (increment: int) =
    $"""
module Sample

open System.Runtime.InteropServices

type Ops =
    static member Shift([<Optional; DefaultParameterValue({defaultValue})>] {name}: int) = {name} + {increment}
"""

/// Changes the default of Shift from 3 to 8, which is refused, then retries with the body edit and
/// a rename that keep the default.
let private emitDefaultEdits assemblyName =
    let original = compileImage assemblyName (optionalSource "amount" 3 1)
    let baseline = baselineOf original

    let refused =
        emitBodies baseline (compileImage assemblyName (optionalSource "amount" 8 2)) [ "Shift" ]

    let retry =
        emitBodies baseline (compileImage assemblyName (optionalSource "value" 3 2)) [ "Shift" ]
        |> emitted

    original, refused, retry

[<Fact>]
let ``A changed parameter default is refused and a retry that keeps it applies`` () =
    let original, refused, retry = emitDefaultEdits "ParameterDefault"

    Assert.Equal(Result.Error(BodyEditRefusal.MetadataChanged("Sample.Ops::Shift", "the default values of its parameters")), refused)

    // The retry renames the parameter and keeps its default: the Param row updates and the
    // Constant row stays.
    let log, _ = encTables retry
    Assert.Contains(paramUpdate (parameterRow "Shift" original), log)
    Assert.DoesNotContain(log, fun (table, _, _) -> table = TableNames.Constant.Index)

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.UpdateParameters ],
        retry.RequiredCapabilities
    )

[<Fact>]
let ``Attribute and parameter rename generations validate with mdv`` () =
    let edits = emitAttributeEdits "AttributeEditMdv"
    let attributes = mdvDump "AttributeEditMdv" edits.Original [ edits.First; edits.Second; edits.Third ]
    Assert.Contains("Description", attributes)

    let renames = emitRenames "ParameterRenameMdv"
    let names = mdvDump "ParameterRenameMdv" renames.Original [ renames.First; renames.Second ]
    Assert.Contains("value", names)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A retry that keeps the parameter default applies through the runtime`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let original, _, retry = emitDefaultEdits "ParameterDefaultRuntime"
    let assembly = Assembly.Load original.Assembly
    let shift = assembly.GetType("Sample+Ops", true).GetMethod("Shift")
    Assert.Equal(13, shift.Invoke(null, [| box 12 |]) :?> int)

    applyWithHandlers assembly retry
    let parameter = shift.DeclaringType.GetMethod("Shift").GetParameters().[0]
    Assert.Equal(12, shift.Invoke(null, [| box 10 |]) :?> int)
    Assert.Equal("value", parameter.Name)
    Assert.Equal(3, parameter.DefaultValue :?> int)

[<FactForNETCOREAPP>]
let ``An attribute added, changed and removed applies through the runtime`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let edits = emitAttributeEdits "AttributeEditRuntime"
    let assembly = Assembly.Load edits.Original.Assembly
    let sample = assembly.GetType("Sample", true)

    let descriptions () =
        sample.GetMethod("existing").GetCustomAttributes(typeof<System.ComponentModel.DescriptionAttribute>, false)
        |> Array.map (fun attribute -> (attribute :?> System.ComponentModel.DescriptionAttribute).Description)
        |> Array.toList

    Assert.Empty(descriptions ())

    for delta, expected in [ edits.First, [ "a" ]; edits.Second, [ "b" ]; edits.Third, [] ] do
        applyWithHandlers assembly delta
        Assert.Equal<string list>(expected, descriptions ())
        Assert.Equal(42, sample.GetMethod("getValue").Invoke(null, [||]) :?> int)

[<FactForNETCOREAPP>]
let ``A renamed extension receiver applies through the runtime`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let original, delta = emitReceiverRename "ReceiverRenameRuntime"
    let assembly = Assembly.Load original.Assembly
    let receiver = Activator.CreateInstance(assembly.GetType("Sample.C", true))
    let extensions = assembly.GetType("Sample.Extensions", true)
    let invoke () = extensions.GetMethod("C.M").Invoke(null, [| receiver; box 41 |]) :?> int
    Assert.Equal(42, invoke ())

    applyWithHandlers assembly delta
    Assert.Equal(43, invoke ())
    Assert.Equal("that", extensions.GetMethod("C.M").GetParameters().[0].Name)

[<FactForNETCOREAPP>]
let ``A parameter renamed in two generations applies through the runtime`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let renames = emitRenames "ParameterRenameRuntime"
    let assembly = Assembly.Load renames.Original.Assembly
    let sample = assembly.GetType("Sample", true)
    let name () = sample.GetMethod("shift").GetParameters().[0].Name
    let getValue () = sample.GetMethod("getValue").Invoke(null, [||]) :?> int
    Assert.Equal("amount", name ())

    applyWithHandlers assembly renames.First
    Assert.Equal("value", name ())
    Assert.Equal(42, getValue ())

    applyWithHandlers assembly renames.Second
    Assert.Equal("amount", name ())
    Assert.Equal(42, getValue ())
#endif
