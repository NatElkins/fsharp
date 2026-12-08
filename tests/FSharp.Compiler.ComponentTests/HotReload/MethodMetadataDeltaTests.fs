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

let private parameterRow (image: Image) =
    withImageReader image.Assembly (fun reader ->
        let shift = reader.GetMethodDefinition(findMethod reader "shift")
        MetadataTokens.GetRowNumber(ParameterHandle.op_Implicit (Seq.exactlyOne (shift.GetParameters())): EntityHandle))

let private paramUpdate row =
    TableNames.Param.Index, row, int EditAndContinueOperation.Default

[<Fact>]
let ``A renamed parameter updates its Param row in place in each generation`` () =
    let renames = emitRenames "ParameterRename"
    let row = parameterRow renames.Original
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

#if NETCOREAPP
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
