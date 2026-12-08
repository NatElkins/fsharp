// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Deltas that add methods and fields to a type the running module holds, compiled from F# source.
/// Generation 1 adds the definitions and generation 2 updates them, as in Roslyn's field_add and
/// method add references in csharp_enc_reference.
module HotReload.AddedDefinitionDeltaTests

open System
open System.Collections.Immutable
open System.Diagnostics
open System.IO
open System.Reflection
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open Xunit

open FSharp.Compiler
open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.IlxDeltaAddedDefinitions
open FSharp.Compiler.IlxDeltaEmitter
open FSharp.Test
open FSharp.Test.Compiler

type private Image = { Assembly: byte[]; Pdb: byte[] }

let private compileImage (assemblyName: string) (source: string) =
    let output =
        FSharp source
        |> withName assemblyName
        |> asLibrary
        |> withPortablePdb
        |> withNoOptimize
        |> withOutputDirectory (Some(TestFramework.createTemporaryDirectory ()))
        |> compile
        |> shouldSucceed

    let assemblyPath = Option.get output.OutputPath

    {
        Assembly = File.ReadAllBytes assemblyPath
        Pdb = File.ReadAllBytes(Path.ChangeExtension(assemblyPath, ".pdb"))
    }

let private withImageReader (assembly: byte[]) (read: MetadataReader -> 'T) =
    use pe = new PEReader(ImmutableArray.Create<byte>(assembly))
    read (pe.GetMetadataReader())

let private methodKey (image: Image) (name: string) =
    withImageReader image.Assembly (fun reader ->
        reader.MethodDefinitions
        |> Seq.filter (fun handle -> reader.GetString(reader.GetMethodDefinition(handle).Name) = name)
        |> Seq.exactlyOne
        |> HotReloadMetadataIdentity.methodDefinitionKey reader)

let private fieldKey (image: Image) (name: string) =
    withImageReader image.Assembly (fun reader ->
        match
            reader.FieldDefinitions
            |> Seq.filter (fun handle -> reader.GetString(reader.GetFieldDefinition(handle).Name) = name)
            |> Seq.toList
        with
        | [ handle ] -> HotReloadMetadataIdentity.fieldDefinitionKey reader handle
        | _ ->
            let names =
                reader.FieldDefinitions |> Seq.map (fun handle -> reader.GetString(reader.GetFieldDefinition(handle).Name))

            failwith $"""The image has no single field '{name}': {String.Join(", ", names)}""")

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
    use provider =
        MetadataReaderProvider.FromMetadataImage(ImmutableArray.Create<byte>(delta.Metadata))

    let reader = provider.GetMetadataReader()

    let decode (handle: EntityHandle) =
        let token = MetadataTokens.GetToken handle
        token >>> 24, token &&& 0x00FFFFFF

    let log =
        reader.GetEditAndContinueLogEntries()
        |> Seq.map (fun entry ->
            let table, row = decode entry.Handle
            table, row, int entry.Operation)
        |> Seq.toArray

    log, reader.GetEditAndContinueMapEntries() |> Seq.map decode |> Seq.toArray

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
            (HotReloadBaseline.readFromAssemblyAndPdbBytes original.Assembly (Some original.Pdb))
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
    let baseline = HotReloadBaseline.readFromAssemblyAndPdbBytes generations.Original.Assembly (Some generations.Original.Pdb)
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

[<Fact>]
let ``Added method and fields generations validate with mdv`` () =
    let generations = emitGenerations "AddedMembersMdv"
    let directory = TestFramework.createTemporaryDirectory ()
    let assemblyPath = Path.Combine(directory.FullName, "AddedMembersMdv.dll")
    File.WriteAllBytes(assemblyPath, generations.Original.Assembly)

    let generationArguments =
        [ generations.First; generations.Second ]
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
    | ValueNone -> Assert.Skip("metadata-tools (mdv) CLI not found on PATH.")
    | ValueSome mdv ->
        use mdv = mdv
        let stdout = mdv.StandardOutput.ReadToEndAsync()
        let stderr = mdv.StandardError.ReadToEndAsync()
        mdv.WaitForExit()
        let dump = stdout.Result
        Assert.True(mdv.ExitCode = 0 && String.IsNullOrWhiteSpace stderr.Result, $"mdv failed: {stderr.Result}\n{dump}")
        Assert.DoesNotContain("<bad metadata>", dump)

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
    let baseline = HotReloadBaseline.readFromAssemblyAndPdbBytes original.Assembly (Some original.Pdb)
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

    use provider =
        MetadataReaderProvider.FromMetadataImage(ImmutableArray.Create<byte>(delta.Metadata))

    let reader = provider.GetMetadataReader()
    let attribute = reader.GetCustomAttribute(Seq.exactlyOne reader.CustomAttributes)
    Assert.Equal(0x06000000 ||| combineRow, MetadataTokens.GetToken attribute.Parent)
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
[<InlineData("", "    member _.Total = 5", "", "get_Total", "", "Sample.Counter::Total", "an accessor of the property")>]
[<InlineData("", "    static member Pick<'T>(value: 'T) = value", "", "Pick", "", "Sample.Counter::Pick", "the generic method")>]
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
[<InlineData("", "", "[<Literal>]\nlet Answer = 42", "", "Answer", "Sample::Answer", "the literal field")>]
[<InlineData("", "", "type Other() =\n    member _.Run() = 1", "Run", "", "Sample.Other", "the type")>]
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
    let baseline = HotReloadBaseline.readFromAssemblyAndPdbBytes original.Assembly (Some original.Pdb)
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
    let baseline = HotReloadBaseline.readFromAssemblyAndPdbBytes original.Assembly (Some original.Pdb)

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
    let baseline = HotReloadBaseline.readFromAssemblyAndPdbBytes original.Assembly (Some original.Pdb)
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
