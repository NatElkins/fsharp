// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Deltas that add methods and fields to a type the running module holds, compiled from F# source.
/// Generation 1 adds the definitions and generation 2 updates them, as in Roslyn's field_add and
/// method add references in csharp_enc_reference.
module HotReload.AddedDefinitionDeltaTests

open System
open System.Diagnostics
open System.IO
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

/// An edit of the fresh image: the methods whose bodies changed and the definitions it adds.
type private Edit =
    {
        Updated: string list
        AddedMethods: string list
        AddedFields: string list
    }

let private emit (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) (edit: Edit) =
    emitMethodBodyDelta
        {
            Baseline = baseline
            UpdatedMethods = edit.Updated |> List.map (methodKey image)
            Additions =
                {
                    Types = []
                    GeneratedTypes = []
                    Methods = edit.AddedMethods |> List.map (methodKey image)
                    Fields = edit.AddedFields |> List.map (fieldKey image)
                }
            Image = image.Assembly
            Pdb = Some image.Pdb
            ProvenClosureClasses = Map.empty
        }

let private emitted baseline image edit =
    match emit baseline image edit with
    | Ok(ValueSome delta) -> delta
    | Ok ValueNone -> failwith "The request produced no delta."
    | Result.Error(refusal: BodyEditRefusal) -> failwith refusal.Message

/// The EncLog of the emitted metadata bytes as (table, row, operation), and the EncMap as (table, row).
let private encTables (delta: IlxDelta) =
    withDeltaReader delta.Metadata (fun reader ->
        let decode (handle: EntityHandle) =
            let token = MetadataTokens.GetToken handle
            token >>> 24, token &&& 0x00FFFFFF

        let log =
            reader.GetEditAndContinueLogEntries()
            |> Seq.map (fun entry ->
                let table, row = decode entry.Handle
                table, row, int entry.Operation)
            |> Seq.toArray

        log, reader.GetEditAndContinueMapEntries() |> Seq.map decode |> Seq.toArray)

let private update (table: TableName) row = table.Index, row, 0

let private add (table: TableName) row (operation: EditAndContinueOperation) = table.Index, row, int operation

let private sampleSource (header: string) (members: string) (moduleItems: string) =
    $"""
module Sample

{header}
type Counter() =
{members}

{moduleItems}

let getValue () = Counter().Next()
"""

let private counterSource members = sampleSource "" members ""

let private baselineMembers =
    """
    member _.Next() = 1
"""

/// Adds the instance fields count and increment and the static method Scale(amount).
let private addedMembers =
    """
    let mutable count = 40
    let increment = 1

    member _.Next() =
        count <- count + Counter.Scale increment
        count

    static member Scale(amount: int) = amount
"""

/// Updates Next and Scale. Next reads and calls the definitions that generation 1 added.
let private updatedMembers =
    """
    let mutable count = 40
    let increment = 1

    member _.Next() =
        count <- count + Counter.Scale(increment + 1)
        count

    static member Scale(amount: int) = amount * 10
"""

type private Generations =
    {
        Original: Image
        FirstImage: Image
        First: IlxDelta
        Second: IlxDelta
    }

let private emitGenerations assemblyName =
    let original = compileImage assemblyName (counterSource baselineMembers)
    let firstImage = compileImage assemblyName (counterSource addedMembers)

    let first =
        emitted
            (baselineOf original)
            firstImage
            {
                Updated = [ ".ctor"; "Next" ]
                AddedMethods = [ "Scale" ]
                AddedFields = [ "count"; "increment" ]
            }

    let second =
        emitted
            first.NextBaseline
            (compileImage assemblyName (counterSource updatedMembers))
            {
                Updated = [ "Next"; "Scale" ]
                AddedMethods = []
                AddedFields = []
            }

    {
        Original = original
        FirstImage = firstImage
        First = first
        Second = second
    }

[<Fact>]
let ``Added methods and fields get rows in generation 1 and update in place in generation 2`` () =
    let generations = emitGenerations "AddedMembersLayout"
    let baseline = baselineOf generations.Original
    let rowCount (table: TableName) = baseline.Metadata.TableRowCounts[table.Index]
    let counterRow = baseline.Definitions.Types["Sample.Counter"] &&& 0x00FFFFFF
    let scaleRow = rowCount TableNames.Method + 1
    let countRow = rowCount TableNames.Field + 1
    let incrementRow = countRow + 1
    let amountRow = rowCount TableNames.Param + 1

    // Roslyn field_add and generic_method_add: each field and method follows the TypeDef entry
    // that adds it, and the parameter follows the MethodDef entry that adds it.
    let log1, map1 = encTables generations.First

    let definitionEntries =
        log1
        |> Array.filter (fun (table, _, _) ->
            table = TableNames.TypeDef.Index
            || table = TableNames.Field.Index
            || table = TableNames.Method.Index
            || table = TableNames.Param.Index)

    let ctorRow = baseline.Definitions.Methods[methodKey generations.Original ".ctor"] &&& 0x00FFFFFF
    let nextRow = baseline.Definitions.Methods[methodKey generations.Original "Next"] &&& 0x00FFFFFF

    Assert.Equal<(int * int * int)[]>(
        [|
            add TableNames.TypeDef counterRow EditAndContinueOperation.AddField
            update TableNames.Field countRow
            add TableNames.TypeDef counterRow EditAndContinueOperation.AddField
            update TableNames.Field incrementRow
            update TableNames.Method ctorRow
            update TableNames.Method nextRow
            add TableNames.TypeDef counterRow EditAndContinueOperation.AddMethod
            update TableNames.Method scaleRow
            add TableNames.Method scaleRow EditAndContinueOperation.AddParameter
            update TableNames.Param amountRow
        |],
        definitionEntries
    )

    for table, row in [ TableNames.Field, countRow; TableNames.Field, incrementRow; TableNames.Method, scaleRow; TableNames.Param, amountRow ] do
        Assert.Contains((table.Index, row), map1)

    Assert.Equal<EditAndContinueCapability list>(
        [
            EditAndContinueCapability.Baseline
            EditAndContinueCapability.AddMethodToExistingType
            EditAndContinueCapability.AddInstanceFieldToExistingType
        ],
        generations.First.RequiredCapabilities
    )

    // The next baseline holds the added definitions, so generation 2 updates the method row that
    // generation 1 added and adds no row.
    let next = generations.First.NextBaseline
    Assert.Equal(0x06000000 ||| scaleRow, next.Definitions.Methods[methodKey generations.FirstImage "Scale"])
    Assert.Equal(0x04000000 ||| incrementRow, next.Definitions.Fields[fieldKey generations.FirstImage "increment"])

    let log2, _ = encTables generations.Second

    for _, _, operation in log2 do
        Assert.Equal(0, operation)

    Assert.Equal<(int * int * int)[]>(
        [| update TableNames.Method nextRow; update TableNames.Method scaleRow |],
        log2 |> Array.filter (fun (table, _, _) -> table = TableNames.Method.Index)
    )

    Assert.DoesNotContain(log2, fun (table, _, _) -> table = TableNames.Field.Index || table = TableNames.Param.Index)
    Assert.Equal<EditAndContinueCapability list>([ EditAndContinueCapability.Baseline ], generations.Second.RequiredCapabilities)
    Assert.Equal(generations.First.GenerationId, generations.Second.BaseGenerationId)

/// The mdv dump of the original image and its deltas. Skips the test when mdv is not on PATH.
let private mdvDump (assemblyName: string) (original: Image) (deltas: IlxDelta list) =
    let directory = TestFramework.createTemporaryDirectory ()
    let assemblyPath = Path.Combine(directory.FullName, $"{assemblyName}.dll")
    File.WriteAllBytes(assemblyPath, original.Assembly)

    let generationArguments =
        deltas
        |> List.mapi (fun index delta ->
            let metadataPath = Path.Combine(directory.FullName, $"{index + 1}.meta")
            let ilPath = Path.Combine(directory.FullName, $"{index + 1}.il")
            File.WriteAllBytes(metadataPath, delta.Metadata)
            File.WriteAllBytes(ilPath, delta.IL)
            $"\"/g:{metadataPath};{ilPath}\"")
        |> String.concat " "

    let startInfo =
        ProcessStartInfo("mdv", $"\"{assemblyPath}\" {generationArguments} /stats+ /md+ /il+", RedirectStandardOutput = true, RedirectStandardError = true, UseShellExecute = false)

    // The test host uses the repository SDK, which can be newer than the global tool's target.
    startInfo.EnvironmentVariables["DOTNET_ROLL_FORWARD"] <- "LatestMajor"

    let mdv =
        try
            ValueSome(Process.Start startInfo)
        with :? ComponentModel.Win32Exception ->
            ValueNone

    match mdv with
    | ValueNone ->
        // Assert.Skip throws, so no test reads this dump.
        Assert.Skip("metadata-tools (mdv) CLI not found on PATH.")
        ""
    | ValueSome mdv ->
        use mdv = mdv
        let stdout = mdv.StandardOutput.ReadToEndAsync()
        let stderr = mdv.StandardError.ReadToEndAsync()
        mdv.WaitForExit()
        let dump = stdout.Result
        Assert.True(mdv.ExitCode = 0 && String.IsNullOrWhiteSpace stderr.Result, $"mdv failed: {stderr.Result}\n{dump}")
        Assert.DoesNotContain("<bad metadata>", dump)
        dump

[<Fact>]
let ``Added method and fields generations validate with mdv`` () =
    let generations = emitGenerations "AddedMembersMdv"
    let dump = mdvDump "AddedMembersMdv" generations.Original [ generations.First; generations.Second ]

    for name in [ "'Scale'"; "'count'"; "'increment'"; "'amount'" ] do
        Assert.Contains(name, dump)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``Added methods and fields apply through the runtime for two generations`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let generations = emitGenerations "AddedMembersRuntime"
    let assembly = Assembly.Load generations.Original.Assembly

    let getValue () =
        assembly.GetType("Sample").GetMethod("getValue").Invoke(null, [||]) :?> int

    let apply (delta: IlxDelta) =
        MetadataUpdater.ApplyUpdate(assembly, ReadOnlySpan delta.Metadata, ReadOnlySpan delta.IL, ReadOnlySpan(Option.defaultValue [||] delta.Pdb))

    Assert.Equal(1, getValue ())

    // A new Counter starts with count = 40, and Next adds Scale increment to it.
    apply generations.First
    Assert.Equal(41, getValue ())

    let counter = assembly.GetType("Sample+Counter")
    Assert.NotNull(counter.GetField("count", BindingFlags.NonPublic ||| BindingFlags.Instance))
    Assert.Equal(3, counter.GetMethod("Scale").Invoke(null, [| box 3 |]) :?> int)

    apply generations.Second
    Assert.Equal(60, getValue ())
    Assert.Equal(30, counter.GetMethod("Scale").Invoke(null, [| box 3 |]) :?> int)
#endif

/// Adds the curried module function combine, which nothing calls, so the edit updates no method.
let private emitAddedFunction assemblyName =
    let original = compileImage assemblyName (counterSource baselineMembers)
    let baseline = baselineOf original
    let fresh = compileImage assemblyName (sampleSource "" baselineMembers "let combine (a: int) (b: int) = a * 10 + b")

    let delta =
        emitted
            baseline
            fresh
            {
                Updated = []
                AddedMethods = [ "combine" ]
                AddedFields = []
            }

    original, baseline, delta

[<Fact>]
let ``An added function that nothing calls gets its method, parameter and attribute rows`` () =
    let _, baseline, delta = emitAddedFunction "AddedFunction"

    let rowCount (table: TableName) = baseline.Metadata.TableRowCounts[table.Index]
    let combineRow = rowCount TableNames.Method + 1
    let attributeRow = rowCount TableNames.CustomAttribute + 1
    let log, map = encTables delta

    Assert.Equal<(int * int * int)[]>(
        [|
            add TableNames.TypeDef (baseline.Definitions.Types["Sample"] &&& 0x00FFFFFF) EditAndContinueOperation.AddMethod
            update TableNames.Method combineRow
            add TableNames.Method combineRow EditAndContinueOperation.AddParameter
            update TableNames.Param (rowCount TableNames.Param + 1)
            add TableNames.Method combineRow EditAndContinueOperation.AddParameter
            update TableNames.Param (rowCount TableNames.Param + 2)
        |],
        log
        |> Array.filter (fun (table, _, _) ->
            table = TableNames.TypeDef.Index
            || table = TableNames.Method.Index
            || table = TableNames.Param.Index)
    )

    // F# marks a curried function with CompilationArgumentCounts. The added row names the added method.
    Assert.Contains(update TableNames.CustomAttribute attributeRow, log)
    Assert.Contains((TableNames.CustomAttribute.Index, attributeRow), map)

    let attributeParent =
        withDeltaReader delta.Metadata (fun reader -> reader.GetCustomAttribute(Seq.exactlyOne reader.CustomAttributes).Parent)

    Assert.Equal(0x06000000 ||| combineRow, MetadataTokens.GetToken attributeParent)
    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.AddMethodToExistingType ],
        delta.RequiredCapabilities
    )

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``An added function that nothing calls applies through the runtime with its attribute`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let original, _, delta = emitAddedFunction "AddedFunctionRuntime"
    let assembly = Assembly.Load original.Assembly
    MetadataUpdater.ApplyUpdate(assembly, ReadOnlySpan delta.Metadata, ReadOnlySpan delta.IL, ReadOnlySpan(Option.defaultValue [||] delta.Pdb))

    let combine = assembly.GetType("Sample").GetMethod("combine")
    Assert.Equal(42, combine.Invoke(null, [| box 4; box 2 |]) :?> int)

    let counts =
        combine.GetCustomAttributes(typeof<CompilationArgumentCountsAttribute>, false)
        |> Seq.exactlyOne
        :?> CompilationArgumentCountsAttribute

    Assert.Equal<int seq>([ 1; 1 ], counts.Counts)
#endif

[<Theory>]
[<InlineData("",
             "    static member Pick<[<System.CLSCompliant(true)>] 'T>(value: 'T) = value",
             "",
             "Pick",
             "",
             "Sample.Counter::Pick<T>",
             "the generic parameter with custom attributes")>]
[<InlineData("",
             "    static member Pad([<System.Runtime.InteropServices.Optional; System.Runtime.InteropServices.DefaultParameterValue(3)>] width: int) = width",
             "",
             "Pad",
             "",
             "Sample.Counter::Pad(width)",
             "the parameter with a default value")>]
[<InlineData("[<Struct>]\ntype Point =\n    val mutable X: int",
             "",
             "[<Struct>]\ntype Point =\n    val mutable X: int\n    val mutable Y: int",
             "",
             "Y",
             "Sample.Point::Y",
             "the instance field of a type with a fixed layout")>]
[<InlineData("", "", "type Other() =\n    member _.Run() = 1", "Run", "", "Sample.Other", "the type")>]
[<InlineData("type IShape =\n    abstract Area: unit -> int",
             "",
             "type IShape =\n    abstract Area: unit -> int\n    abstract Perimeter: unit -> int",
             "Perimeter",
             "",
             "Sample.IShape::Perimeter",
             "the method without an IL body")>]
let ``An addition that needs rows the emitter does not write is refused``
    (baselineItems: string)
    (members: string)
    (freshItems: string)
    (addedMethod: string)
    (addedField: string)
    (definition: string)
    (reason: string)
    =
    let original = compileImage "AddedRefused" (sampleSource "" baselineMembers baselineItems)
    let baseline = baselineOf original
    let fresh = compileImage "AddedRefused" (sampleSource "" (baselineMembers + members) freshItems)
    let names name = if String.IsNullOrEmpty name then [] else [ name ]

    let result =
        emit
            baseline
            fresh
            {
                Updated = []
                AddedMethods = names addedMethod
                AddedFields = names addedField
            }

    Assert.Equal(Result.Error(BodyEditRefusal.UnsupportedAddition(definition, reason)), result)

[<Fact>]
let ``A declared addition that the running module already holds is refused`` () =
    let original = compileImage "AddedHeld" (counterSource baselineMembers)
    let baseline = baselineOf original

    let result =
        emit
            baseline
            original
            {
                Updated = []
                AddedMethods = [ "Next" ]
                AddedFields = []
            }

    Assert.Equal(Result.Error(BodyEditRefusal.NotAnAddition "Sample.Counter::Next"), result)

[<Fact>]
let ``An update of an added method is checked against the metadata that its delta committed`` () =
    let generations = emitGenerations "AddedChanged"

    let changed =
        updatedMembers.Replace(
            "    static member Scale",
            "    [<System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)>]\n    static member Scale"
        )

    let result =
        emit
            generations.First.NextBaseline
            (compileImage "AddedChanged" (counterSource changed))
            {
                Updated = [ "Scale" ]
                AddedMethods = []
                AddedFields = []
            }

    Assert.Equal(Result.Error(BodyEditRefusal.MetadataChanged("Sample.Counter::Scale", "its implementation flags")), result)

/// Holder and Counter, where Counter.Next returns next. A DefaultValue val adds a Field row and
/// changes no method, so an edit that adds one to a type can leave every method of the type as it was.
let private ownerSource holderMembers counterMembers (next: int) =
    sampleSource $"type Holder() =\n    member _.Get() = 1\n{holderMembers}" $"{counterMembers}    member _.Next() = {next}" ""

let private extraField = "    [<DefaultValue>]\n    val mutable Extra: int\n"

/// Adds Extra to Holder and changes the body of Counter.Next.
let private emitOwners assemblyName =
    let original = compileImage assemblyName (ownerSource "" "" 1)
    let baseline = baselineOf original
    let fresh = compileImage assemblyName (ownerSource extraField "" 2)

    let delta =
        emitted
            baseline
            fresh
            {
                Updated = [ "Next" ]
                AddedMethods = []
                AddedFields = [ "Extra" ]
            }

    original, baseline, delta

[<Fact>]
let ``The type of an added field is an updated type once, in row order, also when none of its methods change`` () =
    let _, baseline, delta = emitOwners "AddedFieldOwner"
    let holder = baseline.Definitions.Types["Sample.Holder"]
    let counter = baseline.Definitions.Types["Sample.Counter"]
    Assert.Equal<int list>([ holder; counter ], delta.UpdatedTypeTokens)

    let updatedTypes holderMembers counterMembers next edit =
        (emitted baseline (compileImage "AddedFieldOwner" (ownerSource holderMembers counterMembers next)) edit)
            .UpdatedTypeTokens

    let fieldOnly =
        updatedTypes
            extraField
            ""
            1
            {
                Updated = []
                AddedMethods = []
                AddedFields = [ "Extra" ]
            }

    let fieldAndBodyOfOneType =
        updatedTypes
            ""
            extraField
            2
            {
                Updated = [ "Next" ]
                AddedMethods = []
                AddedFields = [ "Extra" ]
            }

    Assert.Equal<int list>([ holder ], fieldOnly)
    Assert.Equal<int list>([ counter ], fieldAndBodyOfOneType)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``The updated types resolve after the runtime applies an added field`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let original, _, delta = emitOwners "AddedFieldOwnerRuntime"
    let assembly = Assembly.Load original.Assembly
    MetadataUpdater.ApplyUpdate(assembly, ReadOnlySpan delta.Metadata, ReadOnlySpan delta.IL, ReadOnlySpan(Option.defaultValue [||] delta.Pdb))

    // A metadata update handler gets these types; it must find the added field on Holder.
    let updatedTypes =
        delta.UpdatedTypeTokens |> List.map assembly.ManifestModule.ResolveType

    Assert.Equal<string list>([ "Sample+Holder"; "Sample+Counter" ], updatedTypes |> List.map _.FullName)

    let holder = updatedTypes.Head
    let extra = holder.GetField "Extra"
    let instance = Activator.CreateInstance holder
    extra.SetValue(instance, box 42)
    Assert.Equal(42, extra.GetValue instance :?> int)
    Assert.Equal(2, assembly.GetType("Sample").GetMethod("getValue").Invoke(null, [||]) :?> int)
#endif

[<Theory>]
[<InlineData("    member _.Total with get () = 5\n",
             "    member _.Total with get () = 5 and set (_: int) = ()\n",
             "set_Total",
             "Sample.Counter::Total",
             "an accessor of the existing property")>]
[<InlineData("",
             "    member _.Total with get () = 5 and set (_: int) = ()\n",
             "get_Total",
             "Sample.Counter::Total",
             "the property without all of its accessors")>]
[<InlineData("",
             "    let changed = Event<int>()\n    [<CLIEvent>]\n    member _.Changed = changed.Publish\n",
             "add_Changed",
             "Sample.Counter::Changed",
             "the event without all of its accessors")>]
let ``An added accessor needs a new property or event and each of its accessors``
    (baselineExtra: string)
    (freshExtra: string)
    (addedMethod: string)
    (definition: string)
    (reason: string)
    =
    let original = compileImage "AddedAccessor" (counterSource (baselineExtra + baselineMembers))
    let fresh = compileImage "AddedAccessor" (counterSource (freshExtra + baselineMembers))

    let result =
        emit
            (baselineOf original)
            fresh
            {
                Updated = []
                AddedMethods = [ addedMethod ]
                AddedFields = []
            }

    Assert.Equal(Result.Error(BodyEditRefusal.UnsupportedAddition(definition, reason)), result)

/// Counter in three generations. Generation 0 has the property Start, so Counter has a PropertyMap
/// row and no EventMap row. Generation 1 adds the event Changed, the auto property Label and the
/// static val seed, which F# compiles to the field seed@ and a private static property.
/// Generation 2 adds the property Doubled and the event Reset, so it reuses the original
/// PropertyMap row and the EventMap row of generation 1.
let private memberSource generation =
    [
        if generation >= 1 then
            "    let changed = Event<int>()"
        if generation >= 2 then
            "    let reset = Event<unit>()"
        if generation >= 1 then
            "    [<DefaultValue>]"
            "    static val mutable private seed: int"
            "    [<CLIEvent>]"
            "    member _.Changed = changed.Publish"
        if generation >= 2 then
            "    [<CLIEvent>]"
            "    member _.Reset = reset.Publish"
        if generation >= 1 then
            "    member val Label = \"a\" with get, set"
        "    member _.Start = 0"
        if generation >= 2 then
            "    member _.Doubled = Counter.seed * 2"
        match generation with
        | 0 -> "    member _.Next() = 1"
        | 1 ->
            "    member _.Next() =\n        Counter.seed <- Counter.seed + 1\n        changed.Trigger Counter.seed\n        Counter.seed"
        | _ ->
            "    member _.Next() =\n        Counter.seed <- Counter.seed + 10\n        changed.Trigger Counter.seed\n        reset.Trigger()\n        Counter.seed"
    ]
    |> String.concat "\n"
    |> counterSource

/// The Semantics, MethodDef row and association (table, row) of each MethodSemantics row of a
/// delta, read from its table bytes: MetadataReader has no reader for this table.
let private methodSemantics (delta: IlxDelta) =
    withDeltaReader delta.Metadata (fun reader ->
        let table = TableIndex.MethodSemantics
        let offset = reader.GetTableMetadataOffset table
        let rowSize = reader.GetTableRowSize table
        // Semantics is 2 bytes. The Method and Association indexes have one size in a delta.
        Assert.True(rowSize = 6 || rowSize = 10, $"MethodSemantics row size {rowSize}")
        let indexSize = (rowSize - 2) / 2

        let read position size =
            if size = 2 then
                int (BitConverter.ToUInt16(delta.Metadata, position))
            else
                BitConverter.ToInt32(delta.Metadata, position)

        [
            for row in 0 .. reader.GetTableRowCount table - 1 do
                let start = offset + row * rowSize
                let association = read (start + 2 + indexSize) indexSize

                enum<MethodSemanticsAttributes> (read start 2),
                read (start + 2) indexSize,
                ((if association &&& 1 = 0 then
                      TableNames.Event.Index
                  else
                      TableNames.Property.Index),
                 association >>> 1)
        ])

type private MemberGenerations =
    {
        Original: Image
        First: IlxDelta
        Second: IlxDelta
    }

let private emitMemberGenerations assemblyName =
    let original = compileImage assemblyName (memberSource 0)

    let first =
        emitted
            (baselineOf original)
            (compileImage assemblyName (memberSource 1))
            {
                Updated = [ ".ctor"; "Next" ]
                AddedMethods = [ "get_seed"; "set_seed"; "add_Changed"; "remove_Changed"; "get_Label"; "set_Label" ]
                AddedFields = [ "changed"; "seed@"; "Label@" ]
            }

    let second =
        emitted
            first.NextBaseline
            (compileImage assemblyName (memberSource 2))
            {
                Updated = [ ".ctor"; "Next" ]
                AddedMethods = [ "add_Reset"; "remove_Reset"; "get_Doubled" ]
                AddedFields = [ "reset" ]
            }

    {
        Original = original
        First = first
        Second = second
    }

[<Fact>]
let ``Added properties and events get map, member and semantics rows in two generations`` () =
    let generations = emitMemberGenerations "AddedPropertiesEvents"
    let baseline = baselineOf generations.Original
    let rowCount (table: TableName) = baseline.Metadata.TableRowCounts[table.Index]
    let counter = baseline.Definitions.Types["Sample.Counter"]
    Assert.Equal(1, rowCount TableNames.PropertyMap)
    Assert.Equal(0, rowCount TableNames.EventMap)

    let property = rowCount TableNames.Property
    let semantics = rowCount TableNames.MethodSemantics

    let methods = rowCount TableNames.Method

    // The writer chooses the order of independent log groups. Each AddProperty or AddEvent entry
    // must name the map row and precede its member row, and a new map row must precede the
    // entry that names it.
    let memberPairs delta =
        let log = fst (encTables delta)

        [
            for index in 0 .. log.Length - 2 do
                match log[index] with
                | table, mapRow, operation when
                    operation = int EditAndContinueOperation.AddProperty
                    || operation = int EditAndContinueOperation.AddEvent
                    ->
                    let memberTable, memberRow, _ = log[index + 1]
                    (table, mapRow), (memberTable, memberRow)
                | _ -> ()
        ]
        |> List.sort

    let logged delta entry =
        fst (encTables delta) |> Array.tryFindIndex ((=) entry)

    let propertyMap, eventMap = TableNames.PropertyMap.Index, TableNames.EventMap.Index
    let propertyTable, eventTable = TableNames.Property.Index, TableNames.Event.Index

    Assert.Equal<((int * int) * (int * int)) list>(
        [
            (eventMap, 1), (eventTable, 1)
            (propertyMap, 1), (propertyTable, property + 1)
            (propertyMap, 1), (propertyTable, property + 2)
        ],
        memberPairs generations.First
    )

    Assert.True(
        logged generations.First (update TableNames.EventMap 1) < logged generations.First (add TableNames.EventMap 1 EditAndContinueOperation.AddEvent)
    )

    // Generation 2 reuses the original PropertyMap row and the EventMap row of generation 1.
    Assert.Equal<((int * int) * (int * int)) list>(
        [
            (eventMap, 1), (eventTable, 2)
            (propertyMap, 1), (propertyTable, property + 3)
        ],
        memberPairs generations.Second
    )

    Assert.DoesNotContain(fst (encTables generations.Second), (fun (table, _, operation) -> (table = propertyMap || table = eventMap) && operation = 0))

    // The MethodSemantics rows follow the HasSemantics order of their associations: the rows of
    // event 1 sort before those of property 2. Generation 1 adds get_seed, set_seed, add_Changed,
    // remove_Changed, get_Label and set_Label, in that row order, and generation 2 adds add_Reset,
    // remove_Reset and get_Doubled.
    let eventRow row = TableNames.Event.Index, row
    let propertyRow row = TableNames.Property.Index, row

    Assert.Equal<(MethodSemanticsAttributes * int * (int * int)) list>(
        [
            MethodSemanticsAttributes.Adder, methods + 3, eventRow 1
            MethodSemanticsAttributes.Remover, methods + 4, eventRow 1
            MethodSemanticsAttributes.Getter, methods + 1, propertyRow (property + 1)
            MethodSemanticsAttributes.Setter, methods + 2, propertyRow (property + 1)
            MethodSemanticsAttributes.Getter, methods + 5, propertyRow (property + 2)
            MethodSemanticsAttributes.Setter, methods + 6, propertyRow (property + 2)
        ],
        methodSemantics generations.First
    )

    Assert.Equal<(MethodSemanticsAttributes * int * (int * int)) list>(
        [
            MethodSemanticsAttributes.Adder, methods + 7, eventRow 2
            MethodSemanticsAttributes.Remover, methods + 8, eventRow 2
            MethodSemanticsAttributes.Getter, methods + 9, propertyRow (property + 3)
        ],
        methodSemantics generations.Second
    )

    for delta, rows in [ generations.First, [ semantics + 1 .. semantics + 6 ]; generations.Second, [ semantics + 7 .. semantics + 9 ] ] do
        Assert.Equal<int list>(
            rows,
            snd (encTables delta)
            |> Array.filter (fun (table, _) -> table = TableNames.MethodSemantics.Index)
            |> Array.map snd
            |> Array.toList
        )

    Assert.Equal<EditAndContinueCapability list>(
        [
            EditAndContinueCapability.Baseline
            EditAndContinueCapability.AddMethodToExistingType
            EditAndContinueCapability.AddStaticFieldToExistingType
            EditAndContinueCapability.AddInstanceFieldToExistingType
        ],
        generations.First.RequiredCapabilities
    )

    Assert.Equal<int list>([ counter ], generations.First.UpdatedTypeTokens)
    Assert.Equal<int list>([ counter ], generations.Second.UpdatedTypeTokens)

    // CLIEvent marks each event, so each generation adds a CustomAttribute row with an Event parent.
    for delta, eventRow in [ generations.First, 1; generations.Second, 2 ] do
        let parents =
            withDeltaReader delta.Metadata (fun reader ->
                reader.CustomAttributes
                |> Seq.map (fun handle -> MetadataTokens.GetToken(reader.GetCustomAttribute(handle).Parent))
                |> Seq.toList)

        Assert.Contains(0x14000000 ||| eventRow, parents)

[<Fact>]
let ``Added property and event generations validate with mdv`` () =
    let generations = emitMemberGenerations "AddedPropertiesEventsMdv"

    let dump =
        mdvDump "AddedPropertiesEventsMdv" generations.Original [ generations.First; generations.Second ]

    for name in [ "'Changed'"; "'Label'"; "'seed'"; "'seed@'"; "'Reset'"; "'Doubled'" ] do
        Assert.Contains(name, dump)

#if NETCOREAPP
/// Applies the delta, then clears the reflection caches of the updated types, as the hot reload
/// agent does with the handlers that System.Private.CoreLib names.
let private applyWithHandlers (assembly: Assembly) (delta: IlxDelta) =
    MetadataUpdater.ApplyUpdate(assembly, ReadOnlySpan delta.Metadata, ReadOnlySpan delta.IL, ReadOnlySpan(Option.defaultValue [||] delta.Pdb))

    let updatedTypes =
        delta.UpdatedTypeTokens |> List.map assembly.ManifestModule.ResolveType |> List.toArray

    for handler in typeof<obj>.Assembly.GetCustomAttributes<MetadataUpdateHandlerAttribute>() do
        let flags = BindingFlags.Public ||| BindingFlags.NonPublic ||| BindingFlags.Static

        match handler.HandlerType.GetMethod("ClearCache", flags, null, [| typeof<Type[]> |], null) with
        | null -> ()
        | clearCache -> clearCache.Invoke(null, [| box updatedTypes |]) |> ignore

[<FactForNETCOREAPP>]
let ``Added properties and events apply through the runtime for two generations`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let generations = emitMemberGenerations "AddedPropertiesEventsRuntime"
    let assembly = Assembly.Load generations.Original.Assembly
    let counterType = assembly.GetType("Sample+Counter", true)
    let next (counter: obj) = counterType.GetMethod("Next").Invoke(counter, [||]) :?> int
    applyWithHandlers assembly generations.First

    let counter = Activator.CreateInstance counterType
    let changes = Collections.Generic.List<int>()
    counterType.GetEvent("Changed").AddEventHandler(counter, Handler<int>(fun _ value -> changes.Add value))
    Assert.Equal(1, next counter)
    Assert.Equal(2, next counter)
    Assert.Equal<int seq>([ 1; 2 ], changes)

    let label = counterType.GetProperty "Label"
    Assert.Equal("a", label.GetValue counter :?> string)
    label.SetValue(counter, "b")
    Assert.Equal("b", label.GetValue counter :?> string)

    let seed =
        counterType.GetProperty("seed", BindingFlags.NonPublic ||| BindingFlags.Static)

    Assert.Equal(2, seed.GetValue null :?> int)
    applyWithHandlers assembly generations.Second

    let counter = Activator.CreateInstance counterType
    let mutable resets = 0
    counterType.GetEvent("Reset").AddEventHandler(counter, Handler<unit>(fun _ () -> resets <- resets + 1))
    Assert.Equal(12, next counter)
    Assert.Equal(1, resets)
    Assert.Equal(24, counterType.GetProperty("Doubled").GetValue counter :?> int)
#endif

/// Generation 1 adds the generic methods Pick and Close, where Close constrains its type parameter
/// to IDisposable, and calls Pick from Next. Generation 2 changes the body of Pick.
let private genericSource generation =
    let pick =
        if generation = 2 then
            "    static member Pick<'T>(value: 'T) = [ value; value ]"
        else
            "    static member Pick<'T>(value: 'T) = [ value ]"

    match generation with
    | 0 -> counterSource baselineMembers
    | _ ->
        counterSource (
            String.concat
                "\n"
                [
                    pick
                    "    static member Close<'T when 'T :> System.IDisposable>(value: 'T) = value.Dispose()"
                    "    member _.Next() = (Counter.Pick 41).Length + 41"
                ]
        )

let private emitGenericGenerations assemblyName =
    let original = compileImage assemblyName (genericSource 0)

    let first =
        emitted
            (baselineOf original)
            (compileImage assemblyName (genericSource 1))
            {
                Updated = [ "Next" ]
                AddedMethods = [ "Pick"; "Close" ]
                AddedFields = []
            }

    let second =
        emitted
            first.NextBaseline
            (compileImage assemblyName (genericSource 2))
            {
                Updated = [ "Pick" ]
                AddedMethods = []
                AddedFields = []
            }

    {
        Original = original
        First = first
        Second = second
    }

[<Fact>]
let ``Added generic methods get generic parameter and constraint rows, and update in place`` () =
    let generations = emitGenericGenerations "AddedGenericMethods"
    let baseline = baselineOf generations.Original
    let rowCount (table: TableName) = baseline.Metadata.TableRowCounts[table.Index]
    let pickRow = rowCount TableNames.Method + 1
    let closeRow = pickRow + 1
    let genericParam = rowCount TableNames.GenericParam
    let constraintRow = rowCount TableNames.GenericParamConstraint + 1

    let genericLog delta =
        fst (encTables delta)
        |> Array.filter (fun (table, _, _) ->
            table = TableNames.GenericParam.Index
            || table = TableNames.GenericParamConstraint.Index)

    Assert.Equal<(int * int * int)[]>(
        [|
            update TableNames.GenericParam (genericParam + 1)
            update TableNames.GenericParam (genericParam + 2)
            update TableNames.GenericParamConstraint constraintRow
        |],
        genericLog generations.First
    )

    // The GenericParam rows name the added methods as their owners, in method row order, and the
    // constraint names the GenericParam row of Close. A delta's string offsets continue the
    // baseline heap, so mdv checks the names.
    withDeltaReader generations.First.Metadata (fun reader ->
        let owners =
            [
                for row in 1..2 do
                    let parameter = reader.GetGenericParameter(MetadataTokens.GenericParameterHandle row)
                    MetadataTokens.GetToken(parameter.Parent: EntityHandle), parameter.Index
            ]

        Assert.Equal<(int * int) list>([ 0x06000000 ||| pickRow, 0; 0x06000000 ||| closeRow, 0 ], owners)

        let constraintDef =
            reader.GetGenericParameterConstraint(MetadataTokens.GenericParameterConstraintHandle 1)

        Assert.Equal(0x2A000000 ||| (genericParam + 2), MetadataTokens.GetToken(GenericParameterHandle.op_Implicit constraintDef.Parameter: EntityHandle)))

    Assert.Equal<EditAndContinueCapability list>(
        [
            EditAndContinueCapability.Baseline
            EditAndContinueCapability.AddMethodToExistingType
            EditAndContinueCapability.GenericAddMethodToExistingType
        ],
        generations.First.RequiredCapabilities
    )

    // Generation 2 updates the body of the generic method that generation 1 added.
    Assert.Empty(genericLog generations.Second)
    Assert.Contains(update TableNames.Method pickRow, fst (encTables generations.Second))
    Assert.Equal<int list>([ 0x06000000 ||| pickRow ], generations.Second.UpdatedMethodTokens)

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.GenericUpdateMethod ],
        generations.Second.RequiredCapabilities
    )

[<Fact>]
let ``A later change to the constraint of an added generic method is refused`` () =
    let generations = emitGenericGenerations "AddedGenericConstraint"

    let changed =
        (genericSource 1)
            .Replace("'T when 'T :> System.IDisposable>(value: 'T) = value.Dispose()", "'T when 'T :> System.IComparable>(value: 'T) = ignore value")

    let result =
        emit
            generations.First.NextBaseline
            (compileImage "AddedGenericConstraint" changed)
            {
                Updated = [ "Close" ]
                AddedMethods = []
                AddedFields = []
            }

    Assert.Equal(Result.Error(BodyEditRefusal.MetadataChanged("Sample.Counter::Close", "its generic parameters")), result)

[<Fact>]
let ``Added generic method generations validate with mdv`` () =
    let generations = emitGenericGenerations "AddedGenericMethodsMdv"

    let dump =
        mdvDump "AddedGenericMethodsMdv" generations.Original [ generations.First; generations.Second ]

    for name in [ "'Pick'"; "'Close'"; "'T'"; "System.IDisposable" ] do
        Assert.Contains(name, dump)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``Added generic methods apply through the runtime for two generations`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let generations = emitGenericGenerations "AddedGenericMethodsRuntime"
    let assembly = Assembly.Load generations.Original.Assembly
    let counterType = assembly.GetType("Sample+Counter", true)
    let getValue () = assembly.GetType("Sample").GetMethod("getValue").Invoke(null, [||]) :?> int

    let pick (value: obj) =
        counterType.GetMethod("Pick").MakeGenericMethod(value.GetType()).Invoke(null, [| value |]) :?> Collections.IEnumerable
        |> Seq.cast<obj>
        |> Seq.toList

    Assert.Equal(1, getValue ())
    applyWithHandlers assembly generations.First
    Assert.Equal(42, getValue ())
    Assert.Equal<obj list>([ box "a" ], pick "a")

    let stream = new IO.MemoryStream()
    counterType.GetMethod("Close").MakeGenericMethod(typeof<IO.MemoryStream>).Invoke(null, [| stream |]) |> ignore
    Assert.False(stream.CanRead)

    applyWithHandlers assembly generations.Second
    Assert.Equal(43, getValue ())
    Assert.Equal<obj list>([ box "a"; box "a" ], pick "a")
#endif

/// Lookup has the indexer Item(int). Generation 1 adds the overload Item(string), and generation 2
/// adds Item(int64). Each is a new property with the name Item.
let private indexerSource (overloads: string list) =
    String.concat
        "\n"
        [
            "module Sample"
            "type Lookup() ="
            "    member _.Item with get (index: int) = index + 1"
            yield! overloads
        ]

let private stringIndexer =
    "    member _.Item with get (index: string) = index.Length + 20"

let private int64Indexer = "    member _.Item with get (index: int64) = int index * 2"

/// The key of the one method with the name that the image holds and the baseline does not.
let private newMethodKey (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) (name: string) =
    withImageReader image.Assembly (fun reader ->
        reader.MethodDefinitions
        |> Seq.map (HotReloadMetadataIdentity.methodDefinitionKey reader)
        |> Seq.filter (fun key -> key.Name = name && not (baseline.Definitions.Methods.ContainsKey key))
        |> Seq.exactlyOne)

let private addMethods (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) (names: string list) =
    emitMethodBodyDelta
        {
            Baseline = baseline
            UpdatedMethods = []
            Additions =
                {
                    Types = []
                    GeneratedTypes = []
                    Methods = names |> List.map (newMethodKey baseline image)
                    Fields = []
                }
            Image = image.Assembly
            Pdb = Some image.Pdb
            ProvenClosureClasses = Map.empty
        }

let private emittedDelta result =
    match result with
    | Ok(ValueSome delta) -> delta
    | Ok ValueNone -> failwith "The request produced no delta."
    | Result.Error(refusal: BodyEditRefusal) -> failwith refusal.Message

let private emitIndexerGenerations assemblyName =
    let original = compileImage assemblyName (indexerSource [])

    let first =
        addMethods (baselineOf original) (compileImage assemblyName (indexerSource [ stringIndexer ])) [ "get_Item" ]
        |> emittedDelta

    let second =
        addMethods first.NextBaseline (compileImage assemblyName (indexerSource [ stringIndexer; int64Indexer ])) [ "get_Item" ]
        |> emittedDelta

    {
        Original = original
        First = first
        Second = second
    }

[<Fact>]
let ``An added indexer overload is a new property in each generation`` () =
    let generations = emitIndexerGenerations "AddedIndexer"
    let baseline = baselineOf generations.Original
    let property = baseline.Metadata.TableRowCounts[TableNames.Property.Index]

    for delta, row in [ generations.First, property + 1; generations.Second, property + 2 ] do
        let log = fst (encTables delta)
        let addProperty = Array.findIndex ((=) (add TableNames.PropertyMap 1 EditAndContinueOperation.AddProperty)) log
        Assert.Equal(update TableNames.Property row, log[addProperty + 1])

    // Item(string) is a property that generation 1 added, so a setter is an accessor of it.
    let withSetter =
        compileImage
            "AddedIndexer"
            (indexerSource [ stringIndexer + " and set (index: string) (value: int) = ()" ])

    Assert.Equal(
        Result.Error(BodyEditRefusal.UnsupportedAddition("Sample.Lookup::Item", "an accessor of the existing property")),
        addMethods generations.First.NextBaseline withSetter [ "set_Item" ]
    )

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``Added indexer overloads read through an instance created before the updates`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let generations = emitIndexerGenerations "AddedIndexerRuntime"
    let assembly = Assembly.Load generations.Original.Assembly
    let lookupType = assembly.GetType("Sample+Lookup", true)
    let lookup = Activator.CreateInstance lookupType

    let get (index: obj) =
        lookupType.GetProperty("Item", [| index.GetType() |]).GetValue(lookup, [| index |]) :?> int

    Assert.Equal(6, get 5)
    applyWithHandlers assembly generations.First
    Assert.Equal(6, get 5)
    Assert.Equal(23, get "abc")
    applyWithHandlers assembly generations.Second
    Assert.Equal(6, get 5)
    Assert.Equal(23, get "abc")
    Assert.Equal(8, get 4L)
#endif

/// A module whose function run uses the types that the edit declares before it.
let private typeSource (types: string) (run: string) =
    $"""
module Sample

{types}

let run () =
{run}
"""

let private otherSource (members: string) =
    $"""
type Other(seed: int) =
    member _.Run() = {members}
    member val Label = "a" with get, set
    interface System.IDisposable with
        member _.Dispose() = ()

type Point = {{ X: int; Y: int }}
"""

/// Generation 1 adds the class Other and the record Point. Generation 2 updates Other.Run and adds
/// Other.Scale.
let private firstTypes = otherSource "seed + 1"

let private secondTypes =
    otherSource "seed + 2\n    member _.Scale(factor: int) = seed * factor"

let private firstRun =
    """    use other = new Other(41)
    other.Run() + other.Label.Length + (if { X = 1; Y = 2 } = { X = 1; Y = 2 } then 100 else 0)"""

let private secondRun =
    """    use other = new Other(41)
    other.Run() + other.Scale 2 + other.Label.Length + (if { X = 1; Y = 2 } = { X = 1; Y = 2 } then 100 else 0)"""

let private addTypes
    (baseline: HotReloadBaseline.FSharpEmitBaseline)
    (image: Image)
    (updated: string list)
    (types: string list)
    (methods: string list)
    =
    emitMethodBodyDelta
        {
            Baseline = baseline
            UpdatedMethods = updated |> List.map (methodKey image)
            Additions =
                {
                    Types = types
                    GeneratedTypes = []
                    Methods = methods |> List.map (newMethodKey baseline image)
                    Fields = []
                }
            Image = image.Assembly
            Pdb = Some image.Pdb
            ProvenClosureClasses = Map.empty
        }

let private emitTypeGenerationsWith compile assemblyName =
    let original = compile assemblyName (typeSource "" "    1")
    let firstImage = compile assemblyName (typeSource firstTypes firstRun)

    let first =
        addTypes (baselineOf original) firstImage [ "run" ] [ "Sample.Other"; "Sample.Point" ] []
        |> emittedDelta

    let second =
        addTypes first.NextBaseline (compile assemblyName (typeSource secondTypes secondRun)) [ "run"; "Run" ] [] [ "Scale" ]
        |> emittedDelta

    {
        Original = original
        FirstImage = firstImage
        First = first
        Second = second
    }

/// Built against the framework of the test, as a project of that framework would be.
let private emitTypeGenerations = emitTypeGenerationsWith compileImage

let private typeDefToken row = (TableNames.TypeDef.Index <<< 24) ||| row

/// The rows of a delta table whose columns are indexes of one size.
let private indexRows (delta: IlxDelta) (table: TableIndex) columns =
    withDeltaReader delta.Metadata (fun reader ->
        let offset = reader.GetTableMetadataOffset table
        let rowSize = reader.GetTableRowSize table
        Assert.True(rowSize = 2 * columns || rowSize = 4 * columns, $"{table} row size {rowSize}")
        let size = rowSize / columns

        [
            for row in 0 .. reader.GetTableRowCount table - 1 do
                [
                    for column in 0 .. columns - 1 do
                        let position = offset + row * rowSize + column * size

                        if size = 2 then
                            int (BitConverter.ToUInt16(delta.Metadata, position))
                        else
                            BitConverter.ToInt32(delta.Metadata, position)
                ]
        ])

/// The names of the types that the image holds and the baseline does not, as a caller that
/// matched the compiler-generated classes would list them.
let private newTypeNames (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) =
    withImageReader image.Assembly (fun reader ->
        reader.TypeDefinitions
        |> Seq.map (HotReloadMetadataIdentity.typeDefinitionName reader)
        |> Seq.filter (baseline.Definitions.Types.ContainsKey >> not)
        |> Seq.toList)

/// The types that the compiler embeds for the DynamicDependencyAttribute of a record constructor when
/// the referenced framework lacks the attribute, by name.
let private embeddedDependencyTypes =
    [
        "System.Diagnostics.CodeAnalysis.DynamicDependencyAttribute"
        "System.Diagnostics.CodeAnalysis.DynamicallyAccessedMemberTypes"
    ]

/// The types that the compiler embeds for the record of generation 1 against the framework of the
/// test: none on .NET, which has DynamicDependencyAttribute, and both on .NET Framework, which lacks it.
let private embeddedForRecord: string list =
#if NETCOREAPP
    []
#else
    embeddedDependencyTypes
#endif

[<Fact>]
let ``Added types get their type, nesting, interface and method implementation rows`` () =
    let generations = emitTypeGenerations "AddedTypes"
    let baseline = baselineOf generations.Original
    let next = generations.First.NextBaseline
    let rowCount (table: TableName) = baseline.Metadata.TableRowCounts[table.Index]
    let sampleRow = baseline.Definitions.Types["Sample"] &&& 0x00FFFFFF
    let otherRow = rowCount TableNames.TypeDef + 1
    let pointRow = otherRow + 1
    let log1, map1 = encTables generations.First

    Assert.Equal(typeDefToken otherRow, next.Definitions.Types["Sample.Other"])
    Assert.Equal(typeDefToken pointRow, next.Definitions.Types["Sample.Point"])

    // The TypeDef row of each added type comes before the entries that add its members.
    for row in [ otherRow; pointRow ] do
        let typeDef = Array.findIndex ((=) (update TableNames.TypeDef row)) log1

        let firstMember =
            log1
            |> Array.findIndex (fun (table, parent, operation) -> table = TableNames.TypeDef.Index && parent = row && operation <> 0)

        Assert.True(typeDef < firstMember, $"TypeDef {row} is logged at {typeDef}, its first member at {firstMember}")
        Assert.Contains((TableNames.TypeDef.Index, row), map1)

    Assert.Equal<int list list>(
        [ [ otherRow; sampleRow ]; [ pointRow; sampleRow ] ],
        indexRows generations.First TableIndex.NestedClass 2
    )

    let interfaceCounts, implementations =
        withImageReader generations.FirstImage.Assembly (fun reader ->
            let typeDef name =
                reader.TypeDefinitions
                |> Seq.find (fun handle -> HotReloadMetadataIdentity.typeDefinitionName reader handle = name)
                |> reader.GetTypeDefinition

            let count name =
                typeDef(name).GetInterfaceImplementations().Count

            let implementations =
                [
                    for handle in typeDef("Sample.Other").GetMethodImplementations() do
                        let body = reader.GetMethodImplementation(handle).MethodBody
                        HotReloadMetadataIdentity.methodDefinitionKey reader (MethodDefinitionHandle.op_Explicit body)
                ]

            [ otherRow, count "Sample.Other"; pointRow, count "Sample.Point" ], implementations)

    Assert.Equal<int list>(
        [
            for row, count in interfaceCounts do
                yield! List.replicate count row
        ],
        indexRows generations.First TableIndex.InterfaceImpl 2 |> List.map List.head
    )

    // Other implements IDisposable explicitly: the body is the added MethodDef and the
    // declaration a MemberRef in the MethodDefOrRef coding.
    let dispose = next.Definitions.Methods[List.exactlyOne implementations] &&& 0x00FFFFFF

    match indexRows generations.First TableIndex.MethodImpl 3 with
    | [ [ owner; body; declaration ] ] ->
        Assert.Equal(otherRow, owner)
        Assert.Equal(dispose <<< 1, body)
        Assert.Equal(1, declaration &&& 1)
    | rows -> failwith $"Expected one MethodImpl row: %A{rows}"

    Assert.Equal<EditAndContinueCapability list>(
        [
            EditAndContinueCapability.Baseline
            EditAndContinueCapability.NewTypeDefinition
            EditAndContinueCapability.AddExplicitInterfaceImplementation
        ],
        generations.First.RequiredCapabilities
    )

    // The updated types are Sample, whose run changes, and each type of the fresh image that the running
    // module lacks, at the rows after the held ones.
    let added = newTypeNames baseline generations.FirstImage
    Assert.Equal<Set<string>>(set [ "Sample.Other"; "Sample.Point"; yield! embeddedForRecord ], set added)

    Assert.Equal<int list>(
        sampleRow :: [ otherRow .. otherRow + added.Length - 1 ] |> List.map typeDefToken,
        generations.First.UpdatedTypeTokens
    )

    // Generation 2 adds a method to Other, which the running module now holds.
    let log2, _ = encTables generations.Second
    let scaleRow = next.Metadata.TableRowCounts[TableNames.Method.Index] + next.Chain.TableEntriesAdded[TableNames.Method.Index] + 1
    Assert.Contains(add TableNames.TypeDef otherRow EditAndContinueOperation.AddMethod, log2)
    Assert.Contains(update TableNames.Method scaleRow, log2)
    Assert.DoesNotContain(log2, fun (table, _, operation) -> table = TableNames.TypeDef.Index && operation = 0)

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.AddMethodToExistingType ],
        generations.Second.RequiredCapabilities
    )

    Assert.Equal<int list>([ sampleRow; otherRow ] |> List.map typeDefToken, generations.Second.UpdatedTypeTokens)

[<Fact>]
let ``Added type generations validate with mdv`` () =
    let generations = emitTypeGenerations "AddedTypesMdv"
    let dump = mdvDump "AddedTypesMdv" generations.Original [ generations.First; generations.Second ]

    for name in [ "'Other'"; "'Point'"; "'Scale'"; "NestedClass"; "MethodImpl"; "InterfaceImpl" ] do
        Assert.Contains(name, dump)

[<Theory>]
[<InlineData("type Box<'T>(value: 'T) =\n    member _.Value = value", "Sample.Box`1", "Sample.Box`1", "the generic type")>]
[<InlineData("[<System.Runtime.InteropServices.StructLayout(System.Runtime.InteropServices.LayoutKind.Sequential, Size = 16)>]\n[<Struct>]\ntype Pair =\n    val mutable A: int",
             "Sample.Pair",
             "Sample.Pair",
             "the type with an explicit layout")>]
[<InlineData("type Other(seed: int) =\n    member _.Run() = List.map (fun value -> value + seed) [ 1 ]",
             "Sample.Other,Sample.Other.Run@5",
             "Sample.Other.Run@5",
             "the compiler-generated class")>]
let ``An added type that needs rows the emitter does not write is refused`` (types: string) (declared: string) (definition: string) (reason: string) =
    let original = compileImage "AddedTypeRefused" (typeSource "" "    1")
    let fresh = compileImage "AddedTypeRefused" (typeSource types "    1")
    let result =
        addTypes (baselineOf original) fresh [] (List.ofArray (declared.Split ',')) []

    Assert.Equal(Result.Error(BodyEditRefusal.UnsupportedAddition(definition, reason)), result)

[<Fact>]
let ``A declared type that the running module already holds is refused`` () =
    let original = compileImage "AddedTypeHeld" (typeSource firstTypes firstRun)
    let result = addTypes (baselineOf original) original [] [ "Sample.Other" ] []
    Assert.Equal(Result.Error(BodyEditRefusal.NotAnAddition "Sample.Other"), result)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``Added types apply through the runtime for two generations`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let generations = emitTypeGenerations "AddedTypesRuntime"
    let assembly = Assembly.Load generations.Original.Assembly
    let run () = assembly.GetType("Sample").GetMethod("run").Invoke(null, [||]) :?> int
    Assert.Equal(1, run ())

    // Run is seed + 1, the label is "a", and the two points are equal.
    applyWithHandlers assembly generations.First
    Assert.Equal(143, run ())

    let otherType = assembly.GetType("Sample+Other", true)
    Assert.True(typeof<IDisposable>.IsAssignableFrom otherType)
    let other = Activator.CreateInstance(otherType, [| box 41 |])
    Assert.Equal(42, otherType.GetMethod("Run").Invoke(other, [||]) :?> int)

    let mapping =
        assembly.GetType("Sample+Point", true).GetCustomAttributes(typeof<CompilationMappingAttribute>, false)
        |> Seq.exactlyOne
        :?> CompilationMappingAttribute

    Assert.Equal(SourceConstructFlags.RecordType, mapping.SourceConstructFlags)

    // Run becomes seed + 2, and Scale 2 adds 82. The instance from generation 1 sees both.
    applyWithHandlers assembly generations.Second
    Assert.Equal(226, run ())
    Assert.Equal(43, otherType.GetMethod("Run").Invoke(other, [||]) :?> int)
    Assert.Equal(82, otherType.GetMethod("Scale").Invoke(other, [| box 2 |]) :?> int)
#endif

/// The embedded types that an image defines, and whether it refers to a DynamicDependencyAttribute of
/// another assembly.
let private dependencyAttributeOf (image: Image) =
    withImageReader image.Assembly (fun reader ->
        let defined =
            reader.TypeDefinitions
            |> Seq.map (HotReloadMetadataIdentity.typeDefinitionName reader)
            |> Seq.filter (fun name -> List.contains name embeddedDependencyTypes)
            |> Seq.sort
            |> Seq.toList

        let referenced =
            reader.TypeReferences
            |> Seq.exists (fun handle -> reader.GetString(reader.GetTypeReference(handle).Name) = "DynamicDependencyAttribute")

        defined, referenced)

#if NETCOREAPP
// A library built against netstandard2.0 runs on the current runtime. The record of generation 1 makes
// the compiler embed DynamicDependencyAttribute and its enum, which the running module does not hold.
[<FactForNETCOREAPP>]
let ``A first record of a library built without DynamicDependencyAttribute adds the embedded types, and the next generation reuses them``
    ()
    =
    // Built against the current framework, the record refers to the framework's attribute instead.
    Assert.Equal(([], true), dependencyAttributeOf (compileImage "ReferencedDependency" (typeSource firstTypes firstRun)))

    let generations = emitTypeGenerationsWith compileNetStandard20Image "EmbeddedDependency"
    Assert.Equal(([], false), dependencyAttributeOf generations.Original)
    Assert.Equal((embeddedDependencyTypes, false), dependencyAttributeOf generations.FirstImage)

    // Generation 1 adds each as a TypeDef row that the running module does not hold, apart from the
    // declared types, and lists it among the updated types.
    let held = (baselineOf generations.Original).Metadata.TableRowCounts[TableNames.TypeDef.Index]
    let tokensOf names (delta: IlxDelta) = names |> List.map (fun name -> delta.NextBaseline.Definitions.Types[name])
    let tokensIn = tokensOf embeddedDependencyTypes
    let log1, map1 = encTables generations.First

    for token in tokensIn generations.First do
        let row = token &&& 0x00FFFFFF
        Assert.Equal(typeDefToken row, token)
        Assert.True(row > held, $"TypeDef {row} is a row of the running module, which holds {held}")
        Assert.Contains(update TableNames.TypeDef row, log1)
        Assert.Contains((TableNames.TypeDef.Index, row), map1)
        Assert.Contains(token, generations.First.UpdatedTypeTokens)

    let added =
        tokensOf [ "Sample.Other"; "Sample.Point"; yield! embeddedDependencyTypes ] generations.First

    Assert.Equal<int list>(added, List.distinct added)
    Assert.Contains(EditAndContinueCapability.NewTypeDefinition, generations.First.RequiredCapabilities)

    // Generation 2 holds them under the same tokens and adds no type.
    Assert.Equal<int list>(tokensIn generations.First, tokensIn generations.Second)
    let log2, _ = encTables generations.Second
    Assert.DoesNotContain(log2, fun (table, _, operation) -> table = TableNames.TypeDef.Index && operation = 0)

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.AddMethodToExistingType ],
        generations.Second.RequiredCapabilities
    )

    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let assembly = Assembly.Load generations.Original.Assembly
    let run () = assembly.GetType("Sample").GetMethod("run").Invoke(null, [||]) :?> int
    Assert.Equal(1, run ())

    applyWithHandlers assembly generations.First
    Assert.Equal(143, run ())

    // The constructor of the record carries the attribute that its own module now defines.
    let dependency =
        assembly.GetType("Sample+Point", true).GetConstructors()
        |> Seq.collect _.GetCustomAttributesData()
        |> Seq.map _.AttributeType
        |> Seq.filter (fun attributeType -> attributeType.Name = "DynamicDependencyAttribute")
        |> Seq.exactlyOne

    Assert.Same(assembly, dependency.Assembly)

    applyWithHandlers assembly generations.Second
    Assert.Equal(226, run ())
#endif

/// A library that declares its own DynamicDependencyAttribute and enum for an older framework, internal
/// and at the top level as the compiler embeds them, and calls the attribute constructor from run.
let private polyfillSource (declarations: string) (run: string) =
    $"""
namespace System.Diagnostics.CodeAnalysis

{declarations}

namespace Sample

module Run =
    let run () = {run}
"""

let private polyfill =
    """[<System.Flags>]
type internal DynamicallyAccessedMemberTypes =
    | None = 0
    | PublicConstructors = 3

type internal DynamicDependencyAttribute(memberType: DynamicallyAccessedMemberTypes, ``type``: System.Type) =
    inherit System.Attribute()
    member _.MemberType = memberType
    member _.Type = ``type``"""

// The names and shape match the embedded types. The source declares them, so only a declaration of the
// edit can add them.
[<Fact>]
let ``A user declaration of an embeddable type is refused when the edit does not declare it`` () =
    let original =
        compileNetStandard20Image "UserDependency" "\nnamespace Sample\n\nmodule Run =\n    let run () = 1\n"

    let image =
        compileNetStandard20Image
            "UserDependency"
            (polyfillSource
                polyfill
                "int (System.Diagnostics.CodeAnalysis.DynamicDependencyAttribute(System.Diagnostics.CodeAnalysis.DynamicallyAccessedMemberTypes.PublicConstructors, typeof<int>).MemberType)")

    Assert.Equal((embeddedDependencyTypes, false), dependencyAttributeOf image)

    Assert.Equal(
        Result.Error(BodyEditRefusal.UnsupportedAddition("System.Diagnostics.CodeAnalysis.DynamicDependencyAttribute::.ctor", "the method")),
        addTypes (baselineOf original) image [ "run" ] [] []
    )

/// A module that keeps a delegate from capture, and whose function run the edits change.
let private closureSource (run: string) =
    $"""
module Sample

let mutable retained: System.Func<int, int> = null

let capture () =
    retained <- System.Func<int, int>(fun value -> value * 2)

let run () =
{run}
"""

/// Generation 1 adds a lambda that captures offset, and generation 2 changes its body.
let private closureRunFrom (offset: int) (body: string) =
    $"""    let offset = {offset}
    List.map (fun value -> {body}) [ 1 ] |> List.head"""

let private closureRun = closureRunFrom 41

/// Pairs each named class of the image with the running class of the same name, as a caller that
/// proved the classes lists them.
let private sameClasses (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) (names: string list) =
    withImageReader image.Assembly (fun reader ->
        reader.TypeDefinitions
        |> Seq.filter (fun handle -> List.contains (HotReloadMetadataIdentity.typeDefinitionName reader handle) names)
        |> Seq.map (fun handle ->
            MetadataTokens.GetToken(TypeDefinitionHandle.op_Implicit handle: EntityHandle),
            baseline.Definitions.Types[HotReloadMetadataIdentity.typeDefinitionName reader handle])
        |> Map.ofSeq)

let private generateWith
    (proven: Map<int, int>)
    (baseline: HotReloadBaseline.FSharpEmitBaseline)
    (image: Image)
    (types: string list)
    (generated: string list)
    =
    emitMethodBodyDelta
        {
            Baseline = baseline
            UpdatedMethods = [ methodKey image "run" ]
            Additions =
                {
                    Types = types
                    GeneratedTypes = generated
                    Methods = []
                    Fields = []
                }
            Image = image.Assembly
            Pdb = Some image.Pdb
            ProvenClosureClasses = proven
        }

let private addGenerated = generateWith Map.empty

let private emitClosureGenerations assemblyName =
    let original = compileImage assemblyName (closureSource "    1")
    let baseline = baselineOf original
    let firstImage = compileImage assemblyName (closureSource (closureRun "value + offset"))
    let first = addGenerated baseline firstImage [] (newTypeNames baseline firstImage) |> emittedDelta

    // run keeps its code, so each instance of the class still comes from its lambda.
    let second =
        addGenerated first.NextBaseline (compileImage assemblyName (closureSource (closureRun "value + offset + 1"))) [] []
        |> emittedDelta

    {
        Original = original
        FirstImage = firstImage
        First = first
        Second = second
    }

[<Fact>]
let ``A new closure class is refused until the edit lists it among the generated types`` () =
    let original = compileImage "AddedClosure" (closureSource "    1")
    let baseline = baselineOf original
    let fresh = compileImage "AddedClosure" (closureSource (closureRun "value + offset"))
    let closure = newTypeNames baseline fresh |> List.exactlyOne
    Assert.Contains("@", closure)
    let refused = Result.Error(BodyEditRefusal.UnsupportedAddition(closure, "the compiler-generated class"))

    Assert.Equal(refused, addGenerated baseline fresh [] [])
    Assert.Equal(refused, addGenerated baseline fresh [ closure ] [])

    let delta = addGenerated baseline fresh [] [ closure ] |> emittedDelta
    let closureRow = baseline.Metadata.TableRowCounts[TableNames.TypeDef.Index] + 1
    Assert.Equal(typeDefToken closureRow, delta.NextBaseline.Definitions.Types[closure])
    Assert.Contains(update TableNames.TypeDef closureRow, fst (encTables delta))

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.NewTypeDefinition ],
        delta.RequiredCapabilities
    )

[<Fact>]
let ``A closure class that an earlier delta added updates in place`` () =
    let generations = emitClosureGenerations "AddedClosureUpdate"
    let next = generations.First.NextBaseline
    let closure = newTypeNames (baselineOf generations.Original) generations.FirstImage |> List.exactlyOne
    let closureRow = next.Definitions.Types[closure] &&& 0x00FFFFFF
    let log2, map2 = encTables generations.Second

    // The class and its methods keep their rows: generation 2 adds no type and no method.
    Assert.DoesNotContain(log2, fun (table, _, _) -> table = TableNames.TypeDef.Index)
    Assert.DoesNotContain(map2, fun (table, _) -> table = TableNames.TypeDef.Index)

    let invoke =
        next.Definitions.Methods
        |> Map.toList
        |> List.pick (fun (key, token) ->
            if key.DeclaringType = closure && key.Name = "Invoke" then
                Some(token &&& 0x00FFFFFF)
            else
                None)

    Assert.True(Map.containsKey invoke next.Chain.AddedMethods)
    Assert.Contains(update TableNames.Method invoke, log2)
    Assert.Contains(typeDefToken closureRow, generations.Second.UpdatedTypeTokens)
    Assert.Equal<EditAndContinueCapability list>([ EditAndContinueCapability.Baseline ], generations.Second.RequiredCapabilities)

[<Fact>]
let ``A closure class that an earlier delta added changes with its creator only with the caller's proof`` () =
    let generations = emitClosureGenerations "AddedClosureProof"
    let next = generations.First.NextBaseline
    let closure = newTypeNames (baselineOf generations.Original) generations.FirstImage |> List.exactlyOne

    // run and the lambda both change. The lambda keeps its line, so the class keeps its name.
    let changed =
        compileImage "AddedClosureProof" (closureSource (closureRunFrom 40 "value + offset + 2"))

    Assert.Equal(Result.Error(BodyEditRefusal.AmbiguousClosureIdentity [ closure ]), addGenerated next changed [] [])

    let proven =
        generateWith (sameClasses next changed [ closure ]) next changed [] []
        |> emittedDelta

    Assert.False(proven.NextBaseline.Chain.UnprovenClasses.Contains next.Definitions.Types[closure])

    // The chain holds the code that generation 1 added, so the same code is no change and needs
    // no proof.
    let unchanged = addGenerated next generations.FirstImage [] [] |> emittedDelta

    for KeyValue(key, token) in next.Definitions.Methods do
        if key.DeclaringType = closure then
            Assert.False(unchanged.NextBaseline.Chain.ChangedCode.ContainsKey token, $"{key.Name} changed")

[<Fact>]
let ``A closure class that an earlier delta added cannot change its shape`` () =
    let generations = emitClosureGenerations "AddedClosureShape"
    let closure = newTypeNames (baselineOf generations.Original) generations.FirstImage |> List.exactlyOne

    // Capturing a second value adds a field to the class. The lambda stays on its line, so the
    // class keeps its name.
    let captures =
        compileImage
            "AddedClosureShape"
            (closureSource "    let offset, scale = 41, 2\n    List.map (fun value -> value * scale + offset) [ 1 ] |> List.head")

    Assert.Equal(
        Result.Error(BodyEditRefusal.MetadataChanged(closure, "the shape of its compiler-generated class")),
        addGenerated generations.First.NextBaseline captures [] []
    )

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``An added closure runs and updates while a delegate from before the edits stays`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let generations = emitClosureGenerations "AddedClosureRuntime"
    let assembly = Assembly.Load generations.Original.Assembly
    let sample = assembly.GetType("Sample", true)
    let run () = sample.GetMethod("run").Invoke(null, [||]) :?> int
    sample.GetMethod("capture").Invoke(null, [||]) |> ignore
    let retained = sample.GetProperty("retained").GetValue(null) :?> Func<int, int>
    Assert.Equal(1, run ())
    Assert.Equal(10, retained.Invoke 5)

    applyWithHandlers assembly generations.First
    Assert.Equal(42, run ())
    Assert.Equal(10, retained.Invoke 5)

    applyWithHandlers assembly generations.Second
    Assert.Equal(43, run ())
    Assert.Equal(10, retained.Invoke 5)
#endif

/// A class whose member creates a closure. The closure class nests in the class.
let private classWithClosure =
    "type Other(seed: int) =\n    member _.Run() = List.map (fun value -> value + seed) [ 1 ] |> List.head"

let private emitClassWithClosure assemblyName =
    let original = compileImage assemblyName (typeSource "" "    1")
    let baseline = baselineOf original
    let fresh = compileImage assemblyName (typeSource classWithClosure "    Other(41).Run()")
    original, baseline, fresh, addTypes baseline fresh [ "run" ] [ "Sample.Other" ] [] |> emittedDelta

[<Fact>]
let ``An added type comes with the closure classes nested in it`` () =
    let _, baseline, fresh, delta = emitClassWithClosure "AddedTypeClosure"
    let added = newTypeNames baseline fresh

    // A class nested in a new type cannot match a class the running module holds.
    Assert.Equal(2, added.Length)
    Assert.Contains(added, fun name -> name.StartsWith("Sample.Other.", StringComparison.Ordinal) && name.Contains "@")

    for name in added do
        Assert.True(delta.NextBaseline.Definitions.Types.ContainsKey name, $"{name} has no token in the next baseline")

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``An added type with a nested closure class runs through the runtime`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let original, _, _, delta = emitClassWithClosure "AddedTypeClosureRuntime"
    let assembly = Assembly.Load original.Assembly
    let run () = assembly.GetType("Sample").GetMethod("run").Invoke(null, [||]) :?> int
    Assert.Equal(1, run ())
    applyWithHandlers assembly delta
    Assert.Equal(42, run ())
#endif

/// The Constant rows of a delta as (parent field row, type code). The value blobs continue the
/// running module's heap, so a reader of the delta alone cannot read them; the runtime tests read
/// the values.
let private constants (delta: IlxDelta) =
    withDeltaReader delta.Metadata (fun reader ->
        [
            for row in 1 .. reader.GetTableRowCount TableIndex.Constant do
                let constant = reader.GetConstant(MetadataTokens.ConstantHandle row)
                let parent = MetadataTokens.GetToken constant.Parent
                Assert.Equal(TableNames.Field.Index, parent >>> 24)
                parent &&& 0x00FFFFFF, constant.TypeCode
        ])

let private emitLiteral assemblyName =
    let original = compileImage assemblyName (counterSource baselineMembers)
    let baseline = baselineOf original
    let fresh = compileImage assemblyName (sampleSource "" baselineMembers "[<Literal>]\nlet Answer = 42")

    let delta =
        emitted
            baseline
            fresh
            {
                Updated = []
                AddedMethods = []
                AddedFields = [ "Answer" ]
            }

    original, baseline, delta

[<Fact>]
let ``An added literal field gets its constant after the field`` () =
    let _, baseline, delta = emitLiteral "AddedLiteral"
    let answer = baseline.Metadata.TableRowCounts[TableNames.Field.Index] + 1
    let constant = baseline.Metadata.TableRowCounts[TableNames.Constant.Index] + 1
    let log, map = encTables delta

    Assert.Equal<(int * ConstantTypeCode) list>([ answer, ConstantTypeCode.Int32 ], constants delta)
    Assert.True(Array.IndexOf(log, update TableNames.Field answer) < Array.IndexOf(log, update TableNames.Constant constant))
    Assert.Contains((TableNames.Constant.Index, constant), map)

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.AddStaticFieldToExistingType ],
        delta.RequiredCapabilities
    )

let private enumSource =
    "type Color =\n    | Red = 1\n    | Green = 2\n    | Blue = 4"

let private unionSource =
    "type Shape =\n    | Circle of radius: int\n    | Square of side: int"

let private unionRun =
    "    match Circle 41 with\n    | Circle radius -> radius + 1\n    | Square side -> side * side"

[<Fact>]
let ``An added enum gets a constant for each member`` () =
    let original = compileImage "AddedEnum" (typeSource "" "    1")
    let baseline = baselineOf original
    let fresh = compileImage "AddedEnum" (typeSource enumSource "    41 + int Color.Red")
    let delta = addTypes baseline fresh [ "run" ] [ "Sample.Color" ] [] |> emittedDelta
    let first = baseline.Metadata.TableRowCounts[TableNames.Field.Index] + 1

    // value__ is the first field and has no constant.
    Assert.Equal<(int * ConstantTypeCode) list>(
        [
            for offset in 1..3 do
                first + offset, ConstantTypeCode.Int32
        ],
        constants delta
    )

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.NewTypeDefinition ],
        delta.RequiredCapabilities
    )

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``An added literal, enum and union run through the runtime`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let original, _, literal = emitLiteral "AddedConstantsRuntime"
    let assembly = Assembly.Load original.Assembly
    applyWithHandlers assembly literal

    let answer = assembly.GetType("Sample", true).GetField("Answer")
    Assert.True answer.IsLiteral
    Assert.Equal(42, answer.GetRawConstantValue() :?> int)

    let enumOriginal = compileImage "AddedEnumRuntime" (typeSource "" "    1")
    let enumAssembly = Assembly.Load enumOriginal.Assembly
    let enumFresh = compileImage "AddedEnumRuntime" (typeSource enumSource "    41 + int Color.Red")
    applyWithHandlers enumAssembly (addTypes (baselineOf enumOriginal) enumFresh [ "run" ] [ "Sample.Color" ] [] |> emittedDelta)
    Assert.Equal(42, enumAssembly.GetType("Sample").GetMethod("run").Invoke(null, [||]) :?> int)

    let color = enumAssembly.GetType("Sample+Color", true)
    Assert.True color.IsEnum
    Assert.Equal(4, color.GetField("Blue").GetRawConstantValue() :?> int)
    Assert.Equal("Green", Enum.GetName(color, box 2))
    Assert.Equal(4, Convert.ToInt32(Enum.Parse(color, "Blue")))

    let unionOriginal = compileImage "AddedUnionRuntime" (typeSource "" "    1")
    let unionAssembly = Assembly.Load unionOriginal.Assembly
    let unionFresh = compileImage "AddedUnionRuntime" (typeSource unionSource unionRun)
    applyWithHandlers unionAssembly (addTypes (baselineOf unionOriginal) unionFresh [ "run" ] [ "Sample.Shape" ] [] |> emittedDelta)
    Assert.Equal(42, unionAssembly.GetType("Sample").GetMethod("run").Invoke(null, [||]) :?> int)

    let shape = unionAssembly.GetType("Sample+Shape", true)
    let circle = shape.GetMethod("NewCircle").Invoke(null, [| box 7 |])
    Assert.Equal(0, shape.GetProperty("Tag").GetValue(circle) :?> int)
    Assert.True(shape.GetProperty("IsCircle").GetValue(circle) :?> bool)
    let tags = shape.GetNestedType("Tags", BindingFlags.Public ||| BindingFlags.NonPublic)
    Assert.Equal(1, tags.GetField("Square").GetRawConstantValue() :?> int)
#endif

let private interfaceSource =
    "type IShape =\n    abstract Area: unit -> int\n\ntype Square(side: int) =\n    interface IShape with\n        member _.Area() = side * side"

let private delegateSource =
    "type Combiner = delegate of int * int -> int\n\ntype Ops() =\n    static member Add(a: int, b: int) = a + b\n    static member Combine(x: int) = Combiner(fun a b -> a + b).Invoke(x, 1)"

let private emitBodyless assemblyName =
    let original = compileImage assemblyName (typeSource "" "    1")
    let baseline = baselineOf original

    let fresh =
        compileImage
            assemblyName
            (typeSource (interfaceSource + "\n\n" + delegateSource) "    (Square(6) :> IShape).Area() + Ops.Combine 4")

    original, addTypes baseline fresh [ "run" ] [ "Sample.IShape"; "Sample.Square"; "Sample.Combiner"; "Sample.Ops" ] [] |> emittedDelta

[<Fact>]
let ``Abstract and runtime methods of added types get rows without code`` () =
    let _, delta = emitBodyless "AddedBodyless"

    let methods =
        withDeltaReader delta.Metadata (fun reader ->
            [
                for handle in reader.MethodDefinitions do
                    let methodDef = reader.GetMethodDefinition handle

                    let hasNoBody =
                        methodDef.Attributes.HasFlag MethodAttributes.Abstract
                        || methodDef.ImplAttributes &&& MethodImplAttributes.CodeTypeMask = MethodImplAttributes.Runtime

                    hasNoBody, methodDef.RelativeVirtualAddress
            ])

    // IShape.Area and the delegate's constructor, Invoke, BeginInvoke and EndInvoke.
    Assert.Equal(5, methods |> List.filter fst |> List.length)

    for hasNoBody, rva in methods do
        Assert.Equal(hasNoBody, (rva = 0))

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``An added interface and delegate run through the runtime`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let original, delta = emitBodyless "AddedBodylessRuntime"
    let assembly = Assembly.Load original.Assembly
    let run () = assembly.GetType("Sample").GetMethod("run").Invoke(null, [||]) :?> int
    Assert.Equal(1, run ())

    // 6 * 6 from the interface call and 4 + 1 from the delegate.
    applyWithHandlers assembly delta
    Assert.Equal(41, run ())

    let shape = assembly.GetType("Sample+IShape", true)
    let square = assembly.GetType("Sample+Square", true)
    Assert.True shape.IsInterface
    Assert.True(shape.IsAssignableFrom square)
    Assert.Equal(25, shape.GetMethod("Area").Invoke(Activator.CreateInstance(square, [| box 5 |]), [||]) :?> int)

    let combiner = assembly.GetType("Sample+Combiner", true)
    Assert.True(combiner.IsSubclassOf typeof<MulticastDelegate>)
    let add = Delegate.CreateDelegate(combiner, assembly.GetType("Sample+Ops", true).GetMethod("Add"))
    Assert.Equal(9, add.DynamicInvoke(box 4, box 5) :?> int)
#endif

/// The types that the image adds, and the methods and fields that it adds to types the baseline
/// holds, as a caller that compared the two compiles would declare them.
let private newDefinitions (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) =
    withImageReader image.Assembly (fun reader ->
        let held (declaringType: string) key (definitions: Map<_, int>) =
            baseline.Definitions.Types.ContainsKey declaringType && not (definitions.ContainsKey key)

        {
            Types =
                reader.TypeDefinitions
                |> Seq.map (HotReloadMetadataIdentity.typeDefinitionName reader)
                |> Seq.filter (baseline.Definitions.Types.ContainsKey >> not)
                |> Seq.toList
            GeneratedTypes = []
            Methods =
                reader.MethodDefinitions
                |> Seq.map (HotReloadMetadataIdentity.methodDefinitionKey reader)
                |> Seq.filter (fun key -> held key.DeclaringType key baseline.Definitions.Methods)
                |> Seq.toList
            Fields =
                reader.FieldDefinitions
                |> Seq.map (HotReloadMetadataIdentity.fieldDefinitionKey reader)
                |> Seq.filter (fun key -> held key.DeclaringType key baseline.Definitions.Fields)
                |> Seq.toList
        })

let private moduleSource (bump: string) =
    $"""module Tools =
    let mutable counter = 5

    let bump (x: int) =
        counter <- {bump}
        counter

    module Inner =
        let triple (x: int) = x * 3

[<Measure>]
type kg"""

let private moduleRun =
    "    Tools.bump 1 + Tools.Inner.triple 2 + int (1.0<kg> / 1.0<kg>)"

/// Generation 1 adds the module Tools with a nested module and a mutable value, and the measure
/// kg. Generation 2 changes the body of Tools.bump.
let private emitModuleGenerations assemblyName =
    let original = compileImage assemblyName (typeSource "" "    1")
    let baseline = baselineOf original
    let firstImage = compileImage assemblyName (typeSource (moduleSource "counter + x") moduleRun)

    let request baseline (image: Image) updated additions =
        emitMethodBodyDelta
            {
                Baseline = baseline
                UpdatedMethods = updated |> List.map (methodKey image)
                Additions = additions
                Image = image.Assembly
                Pdb = Some image.Pdb
                ProvenClosureClasses = Map.empty
            }
        |> emittedDelta

    let first = request baseline firstImage [ "run" ] (newDefinitions baseline firstImage)

    let second =
        request
            first.NextBaseline
            (compileImage assemblyName (typeSource (moduleSource "counter + x + 100") moduleRun))
            [ "bump" ]
            DefinitionAdditions.None

    {
        Original = original
        FirstImage = firstImage
        First = first
        Second = second
    }

[<Fact>]
let ``An added module puts its value on the startup class the running module holds`` () =
    let generations = emitModuleGenerations "AddedModule"
    let baseline = baselineOf generations.Original
    let additions = newDefinitions baseline generations.FirstImage

    Assert.Equal<string list>([ "Sample.Tools"; "Sample.Tools.Inner"; "Sample.kg" ], List.sort additions.Types)

    // The mutable value and the flag of the file's static initialization are fields of the
    // startup class, which also gets the static constructor that sets them.
    for key in additions.Fields do
        Assert.StartsWith("<StartupCode$", key.DeclaringType)

    Assert.Contains(additions.Methods, fun key -> key.Name = ".cctor")

    Assert.Equal<EditAndContinueCapability list>(
        [
            EditAndContinueCapability.Baseline
            EditAndContinueCapability.NewTypeDefinition
            EditAndContinueCapability.AddMethodToExistingType
            EditAndContinueCapability.AddStaticFieldToExistingType
        ],
        generations.First.RequiredCapabilities
    )

    Assert.Equal<EditAndContinueCapability list>([ EditAndContinueCapability.Baseline ], generations.Second.RequiredCapabilities)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``An added module, nested module and measure run through the runtime for two generations`` () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")
    let generations = emitModuleGenerations "AddedModuleRuntime"
    let assembly = Assembly.Load generations.Original.Assembly
    let run () = assembly.GetType("Sample").GetMethod("run").Invoke(null, [||]) :?> int
    Assert.Equal(1, run ())

    // counter starts at 5, bump 1 makes it 6, triple 2 is 6, and kg cancels out to 1.
    applyWithHandlers assembly generations.First
    Assert.Equal(13, run ())

    let tools = assembly.GetType("Sample+Tools", true)
    let counter = tools.GetProperty("counter")
    Assert.Equal(6, counter.GetValue(null) :?> int)
    Assert.Equal(9, assembly.GetType("Sample+Tools+Inner", true).GetMethod("triple").Invoke(null, [| box 3 |]) :?> int)

    let kg = assembly.GetType("Sample+kg", true)
    Assert.Contains(kg.GetCustomAttributes(false), fun attribute -> attribute :? MeasureAttribute)

    // bump now adds 100 more: counter becomes 107.
    applyWithHandlers assembly generations.Second
    Assert.Equal(114, run ())
    Assert.Equal(107, counter.GetValue(null) :?> int)
#endif
