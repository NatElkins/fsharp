// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

module HotReload.MethodBodyDeltaTests

open System
open System.Buffers.Binary
open System.Collections.Immutable
open System.IO
open System.Reflection
open System.Reflection.Metadata
open System.Reflection.Metadata.Ecma335
open System.Reflection.PortableExecutable
open Xunit

open FSharp.Compiler
open FSharp.Compiler.AbstractIL.BinaryConstants
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.IlxDeltaEmitter
open FSharp.Test
open FSharp.Test.Compiler

type private Image = { Assembly: byte[]; Pdb: byte[] }

let private compileImageWith (references: CompilationUnit list) (assemblyName: string) (source: string) =
    let output =
        FSharp source
        |> withName assemblyName
        |> withReferences references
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

let private compileImage = compileImageWith []

let private baselineOf (image: Image) =
    HotReloadBaseline.readFromAssemblyAndPdbBytes image.Assembly (Some image.Pdb)

let private withImageReader (assembly: byte[]) (read: MetadataReader -> 'T) =
    use pe = new PEReader(ImmutableArray.Create<byte>(assembly))
    read (pe.GetMetadataReader())

let private findMethod (reader: MetadataReader) (name: string) =
    reader.MethodDefinitions
    |> Seq.filter (fun handle -> reader.GetString(reader.GetMethodDefinition(handle).Name) = name)
    |> Seq.exactlyOne

let private methodKey (image: Image) (name: string) =
    withImageReader image.Assembly (fun reader -> HotReloadMetadataIdentity.methodDefinitionKey reader (findMethod reader name))

let private baselineToken (baseline: HotReloadBaseline.FSharpEmitBaseline) image name =
    baseline.Definitions.Methods[methodKey image name]

let private emitWith pdb (baseline: HotReloadBaseline.FSharpEmitBaseline) (image: Image) (methods: string list) =
    emitMethodBodyDelta
        {
            Baseline = baseline
            UpdatedMethods = methods |> List.map (methodKey image)
            Additions = IlxDeltaAddedDefinitions.DefinitionAdditions.None
            Image = image.Assembly
            Pdb = pdb
        }

let private emit baseline (image: Image) methods = emitWith (Some image.Pdb) baseline image methods

let private emitted baseline image methods =
    match emit baseline image methods with
    | Ok(ValueSome delta) -> delta
    | Ok ValueNone -> failwith "The request produced no delta."
    | Result.Error(refusal: BodyEditRefusal) -> failwith refusal.Message

let private refused baseline image methods =
    match emit baseline image methods with
    | Result.Error refusal -> refusal
    | Ok _ -> failwith "The emitter accepted an edit that it must refuse."

let private loggedRows (table: TableName) (delta: IlxDelta) =
    delta.EncLog
    |> Array.choose (fun (logged, row, _) -> if logged = table then Some row else None)
    |> Array.toList

let private withDeltaReader (metadata: byte[]) (read: MetadataReader -> 'T) =
    use provider =
        MetadataReaderProvider.FromMetadataImage(ImmutableArray.Create<byte>(metadata))

    read (provider.GetMetadataReader())

type private DeltaBody =
    {
        Rva: int
        LocalSignatureToken: int
        Code: byte[]
    }

/// The method bodies of the delta, in the row order of its MethodDef table.
let private deltaBodies (delta: IlxDelta) =
    withDeltaReader delta.Metadata (fun reader ->
        [
            for handle in reader.MethodDefinitions do
                let rva = reader.GetMethodDefinition(handle).RelativeVirtualAddress
                let header = delta.IL[rva]

                if header &&& 3uy = 2uy then
                    {
                        Rva = rva
                        LocalSignatureToken = 0
                        Code = delta.IL[rva + 1 .. rva + int (header >>> 2)]
                    }
                else
                    let codeSize = BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(delta.IL, rva + 4, 4))

                    {
                        Rva = rva
                        LocalSignatureToken = BinaryPrimitives.ReadInt32LittleEndian(ReadOnlySpan(delta.IL, rva + 8, 4))
                        Code = delta.IL[rva + 12 .. rva + 11 + codeSize]
                    }
        ])

let private hasInstruction (opCode: byte) (token: int) (code: byte[]) =
    let instruction = Array.append [| opCode |] (BitConverter.GetBytes token)
    code |> Array.windowed instruction.Length |> Array.contains instruction

let private callOperands (code: byte[]) =
    code
    |> Array.windowed 5
    |> Array.filter (fun window -> window[0] = 0x28uy && window[4] = 0x0Auy)
    |> Array.map (fun window -> BitConverter.ToInt32(window, 1))
    |> Array.distinct
    |> Array.toList

let private rowOf token = token &&& 0x00FFFFFF

let private memberReferenceToken (image: Image) (name: string) =
    withImageReader image.Assembly (fun reader ->
        reader.MemberReferences
        |> Seq.filter (fun handle -> reader.GetString(reader.GetMemberReference(handle).Name) = name)
        |> Seq.map (fun handle -> MetadataTokens.GetToken(MemberReferenceHandle.op_Implicit handle: EntityHandle))
        |> Seq.exactlyOne)

/// Sets or clears MethodImplAttributes bits of a MethodDef row in place.
let private patchImplAttributes (methodName: string) (isRuntimeAsync: bool) (image: Image) =
    let assembly = Array.copy image.Assembly
    use pe = new PEReader(ImmutableArray.Create<byte>(image.Assembly))
    let reader = pe.GetMetadataReader()
    let row = MetadataTokens.GetRowNumber(findMethod reader methodName)

    let offset =
        pe.PEHeaders.MetadataStartOffset
        + reader.GetTableMetadataOffset TableIndex.MethodDef
        + (row - 1) * reader.GetTableRowSize TableIndex.MethodDef
        + 4

    let current = BinaryPrimitives.ReadUInt16LittleEndian(ReadOnlySpan(assembly, offset, 2))

    let updated =
        if isRuntimeAsync then
            current ||| 0x2000us
        else
            current &&& ~~~0x2000us

    BinaryPrimitives.WriteUInt16LittleEndian(Span(assembly, offset, 2), updated)
    { image with Assembly = assembly }

#if NETCOREAPP
let private requireRuntimeUpdates () =
    Assert.SkipUnless(MetadataUpdater.IsSupported, "Set DOTNET_MODIFIABLE_ASSEMBLIES=debug to enable runtime updates.")

let private invoke (assembly: Assembly) (name: string) =
    assembly.GetType("Sample").GetMethod(name).Invoke(null, [||])

let private apply (assembly: Assembly) (delta: IlxDelta) =
    MetadataUpdater.ApplyUpdate(assembly, ReadOnlySpan delta.Metadata, ReadOnlySpan delta.IL, ReadOnlySpan(Option.defaultValue [||] delta.Pdb))
#endif

let private concatSource (value: int) =
    $"""
module Sample

let getValue () =
    let prefix = "v"
    System.String.Concat(prefix, "%d{value}")
"""

let private maxSource (body: string) =
    $"""
module Sample

let getValue () = {body}
"""

let private closureSource (body: string) =
    $"""
module Sample

let getValue () =
    {body}
"""

let private closureBaselineBody = "[ 41 ] |> List.map (fun x -> x + 1) |> List.head"

let private closureClassName = "Sample.Pipe #1 stage #1 at line 5@5"

let private staticDataSource (firstData: string) =
    $"""
module Sample

let first () = [| {firstData} |].[0]
let second () = [| 7; 8; 9; 10; 11; 12 |].[0]
"""

let private staticDataBaseline = "1; 2; 3; 4; 5; 6"

[<FactForNETCOREAPP>]
let ``A body edit applies through the runtime for two generations`` () =
#if NETCOREAPP
    requireRuntimeUpdates ()
    let original = compileImage "BodyEditRuntime" (concatSource 42)

    let first =
        emitted (baselineOf original) (compileImage "BodyEditRuntime" (concatSource 43)) [ "getValue" ]

    let second =
        emitted first.NextBaseline (compileImage "BodyEditRuntime" (concatSource 44)) [ "getValue" ]

    let assembly = Assembly.Load original.Assembly
    Assert.Equal(box "v42", invoke assembly "getValue")
    apply assembly first
    Assert.Equal(box "v43", invoke assembly "getValue")
    apply assembly second
    Assert.Equal(box "v44", invoke assembly "getValue")
#endif

[<Fact>]
let ``A body edit keeps the method token and chains rows and generations`` () =
    let original = compileImage "BodyEditLayout" (concatSource 42)
    let baseline = baselineOf original
    let firstImage = compileImage "BodyEditLayout" (concatSource 43)
    let first = emitted baseline firstImage [ "getValue" ]
    let second = emitted first.NextBaseline (compileImage "BodyEditLayout" (concatSource 44)) [ "getValue" ]
    let methodToken = baselineToken baseline original "getValue"

    for delta in [ first; second ] do
        Assert.Equal<int list>([ methodToken ], delta.UpdatedMethodTokens)
        Assert.Equal<int list>([ baseline.Definitions.Types["Sample"] ], delta.UpdatedTypeTokens)
        Assert.Equal<EditAndContinueCapability list>([ EditAndContinueCapability.Baseline ], delta.RequiredCapabilities)
        // The unchanged String.Concat call and its references keep their rows.
        Assert.Empty(loggedRows TableNames.MemberRef delta)
        Assert.Empty(loggedRows TableNames.TypeRef delta)
        Assert.Empty(loggedRows TableNames.AssemblyRef delta)

        let body = Assert.Single(deltaBodies delta)
        Assert.True(hasInstruction 0x28uy (memberReferenceToken original "Concat") body.Code)

    Assert.Equal(Guid.Empty, first.BaseGenerationId)
    Assert.Equal(first.GenerationId, second.BaseGenerationId)

    // The locals did not change, but each generation appends a StandAloneSig row with the same blob.
    let localSignatureRows = baseline.Metadata.TableRowCounts[TableNames.StandAloneSig.Index]
    Assert.Equal<int list>([ localSignatureRows + 1 ], loggedRows TableNames.StandAloneSig first)
    Assert.Equal<int list>([ localSignatureRows + 2 ], loggedRows TableNames.StandAloneSig second)
    Assert.Equal(0x11000000 ||| (localSignatureRows + 1), (Assert.Single(deltaBodies first)).LocalSignatureToken)

    let originalBlob, originalModuleName =
        withImageReader original.Assembly (fun reader ->
            let signature =
                reader.GetStandaloneSignature(MetadataTokens.StandaloneSignatureHandle localSignatureRows).Signature

            reader.GetBlobBytes signature, MetadataTokens.GetHeapOffset(reader.GetModuleDefinition().Name))

    // Delta heap handles continue the offsets of the heaps they extend.
    withDeltaReader first.Metadata (fun reader ->
        let signature =
            reader.GetStandaloneSignature(MetadataTokens.StandaloneSignatureHandle 1).Signature

        let localSignature =
            MetadataTokens.BlobHandle(MetadataTokens.GetHeapOffset signature - baseline.Metadata.HeapSizes.BlobHeapSize)

        Assert.Equal<byte list>(List.ofArray originalBlob, List.ofArray (reader.GetBlobBytes localSignature))
        let moduleDef = reader.GetModuleDefinition()
        Assert.Equal(originalModuleName, MetadataTokens.GetHeapOffset moduleDef.Name)
        Assert.Equal(baseline.ModuleId, reader.GetGuid moduleDef.Mvid)
        Assert.Equal(first.GenerationId, reader.GetGuid moduleDef.GenerationId)
        Assert.Equal(0, reader.GetTableRowCount TableIndex.Param))

    // A method RVA of 0 would mean "no body".
    Assert.Equal<int list>([ 4 ], deltaBodies first |> List.map _.Rva)
    Assert.Equal<byte list>([ 0uy; 0uy; 0uy; 0uy ], List.ofArray first.IL[0..3])

    let (_, literalToken, _) =
        first.UserStringUpdates |> List.find (fun (_, _, literal) -> literal = "43")

    Assert.Equal<string list>([ "v"; "43" ], first.UserStringUpdates |> List.map (fun (_, _, literal) -> literal))
    Assert.True(hasInstruction 0x72uy literalToken (Assert.Single(deltaBodies first)).Code)

[<FactForNETCOREAPP>]
let ``A body edit appends a new member reference once and reuses it in the next generation`` () =
#if NETCOREAPP
    requireRuntimeUpdates ()
    let original = compileImage "BodyEditReferences" (maxSource "0")
    let baseline = baselineOf original

    let first =
        emitted baseline (compileImage "BodyEditReferences" (maxSource "System.Math.Max(System.Math.Max(1, 2), 3)")) [ "getValue" ]

    let second =
        emitted first.NextBaseline (compileImage "BodyEditReferences" (maxSource "System.Math.Max(System.Math.Max(1, 2), 4)")) [ "getValue" ]

    let rowCount (table: TableName) =
        baseline.Metadata.TableRowCounts[table.Index]

    Assert.Equal<int list>([ rowCount TableNames.TypeRef + 1 ], loggedRows TableNames.TypeRef first)
    Assert.Equal<int list>([ rowCount TableNames.MemberRef + 1 ], loggedRows TableNames.MemberRef first)
    Assert.Empty(loggedRows TableNames.AssemblyRef first)
    Assert.Empty(loggedRows TableNames.TypeRef second)
    Assert.Empty(loggedRows TableNames.MemberRef second)

    let maxToken = 0x0A000000 ||| (rowCount TableNames.MemberRef + 1)
    Assert.Equal<int list>([ maxToken ], callOperands (Assert.Single(deltaBodies first)).Code)
    Assert.Equal<int list>([ maxToken ], callOperands (Assert.Single(deltaBodies second)).Code)

    let assembly = Assembly.Load original.Assembly
    Assert.Equal(box 0, invoke assembly "getValue")
    apply assembly first
    Assert.Equal(box 3, invoke assembly "getValue")
    apply assembly second
    Assert.Equal(box 4, invoke assembly "getValue")
#endif

[<FactForNETCOREAPP>]
let ``A body edit with an exception handler applies through the runtime`` () =
#if NETCOREAPP
    requireRuntimeUpdates ()
    let source (value: int) =
        $"""
module Sample

let getValue () =
    try
        int (System.String.Empty.Substring 1)
    with :? System.ArgumentOutOfRangeException ->
        %d{value}
"""

    let original = compileImage "BodyEditHandler" (source 41)

    let delta =
        emitted (baselineOf original) (compileImage "BodyEditHandler" (source 42)) [ "getValue" ]

    let assembly = Assembly.Load original.Assembly
    Assert.Equal(box 41, invoke assembly "getValue")
    apply assembly delta
    Assert.Equal(box 42, invoke assembly "getValue")
#endif

[<Fact>]
let ``A body edit that uses a new assembly appends its AssemblyRef once and reuses it in the next generation`` () =
    let shared =
        CSharp "namespace Shared { public class T { } public class U { } }" |> withName "SharedNew"

    let compile (body: string) =
        compileImageWith [ shared ] "BodyEditNewAssembly" $"\nmodule Sample\n\nlet getValue () = {body}\n"

    // The baseline references SharedNew but does not use it, so its image has no AssemblyRef for it.
    let baseline = baselineOf (compile "0")
    let first = emitted baseline (compile "if isNull (Shared.T()) then 1 else 2") [ "getValue" ]

    let second =
        emitted first.NextBaseline (compile "if isNull (Shared.U()) then 1 else 2") [ "getValue" ]

    let assemblyRefRows = baseline.Metadata.TableRowCounts[TableNames.AssemblyRef.Index]
    Assert.Equal<int list>([ assemblyRefRows + 1 ], loggedRows TableNames.AssemblyRef first)
    Assert.Single(loggedRows TableNames.TypeRef first) |> ignore

    // Shared.U is a new TypeRef whose resolution scope is the AssemblyRef that the first delta added.
    Assert.Empty(loggedRows TableNames.AssemblyRef second)
    Assert.Single(loggedRows TableNames.TypeRef second) |> ignore

[<FactForNETCOREAPP>]
let ``A body edit re-emits the closure classes that the method uses`` () =
#if NETCOREAPP
    requireRuntimeUpdates ()
    let original = compileImage "BodyEditClosure" (closureSource closureBaselineBody)
    let baseline = baselineOf original

    let delta =
        emitted baseline (compileImage "BodyEditClosure" (closureSource "[ 41 ] |> List.map (fun x -> x + 2) |> List.head")) [ "getValue" ]

    let invokeToken =
        baseline.Definitions.Methods
        |> Map.pick (fun key token ->
            if key.Name = "Invoke" && key.DeclaringType = closureClassName then
                Some token
            else
                None)

    Assert.Contains(baselineToken baseline original "getValue", delta.UpdatedMethodTokens)
    Assert.Contains(invokeToken, delta.UpdatedMethodTokens)
    Assert.Empty(loggedRows TableNames.TypeDef delta)

    let assembly = Assembly.Load original.Assembly
    Assert.Equal(box 42, invoke assembly "getValue")
    apply assembly delta
    Assert.Equal(box 43, invoke assembly "getValue")
#endif

[<Theory>]
[<InlineData("[ 41 ] |> List.map (fun x -> x + 1) |> List.map (fun x -> x * 2) |> List.head", "Sample.Pipe #1 stage #2 at line 5@5")>]
[<InlineData("\n    [ 41 ] |> List.map (fun x -> x + 1) |> List.head", "Sample.Pipe #1 stage #1 at line 6@6")>]
let ``A body edit that needs a closure class the running module does not hold is refused`` (body: string) (closureClass: string) =
    let baseline =
        baselineOf (compileImage "BodyEditNewClosure" (closureSource closureBaselineBody))

    match refused baseline (compileImage "BodyEditNewClosure" (closureSource body)) [ "getValue" ] with
    | BodyEditRefusal.UnsupportedAddition(definition, "the compiler-generated class") -> Assert.Equal(closureClass, definition)
    | refusal -> failwith refusal.Message

[<Fact>]
let ``A body edit that changes the captures of a closure class is refused`` () =
    let baseline =
        baselineOf (compileImage "BodyEditCapture" (closureSource closureBaselineBody))

    let updated =
        compileImage "BodyEditCapture" (closureSource "let k = 1 in [ 41 ] |> List.map (fun x -> x + k) |> List.head")

    match refused baseline updated [ "getValue" ] with
    | BodyEditRefusal.MetadataChanged(definition, "the shape of its compiler-generated class") ->
        Assert.Equal(closureClassName, definition)
    | refusal -> failwith refusal.Message

[<FactForNETCOREAPP>]
let ``A body edit pairs static data with the baseline field that holds the same bytes`` () =
#if NETCOREAPP
    requireRuntimeUpdates ()
    let original = compileImage "BodyEditStaticData" (staticDataSource staticDataBaseline)
    let baseline = baselineOf original
    // The fresh compile gives the data of 'second' the field name that 'first' had in the baseline.
    let delta =
        emitted baseline (compileImage "BodyEditStaticData" (staticDataSource "7; 8; 9; 10; 11; 12")) [ "first" ]

    Assert.Empty(loggedRows TableNames.Field delta)

    let assembly = Assembly.Load original.Assembly
    Assert.Equal(box 1, invoke assembly "first")
    apply assembly delta
    Assert.Equal(box 7, invoke assembly "first")
    Assert.Equal(box 7, invoke assembly "second")
#endif

[<Theory>]
[<InlineData("13; 14; 15; 16; 17; 18")>]
[<InlineData("7; 8; 9; 10; 11; 12; 13")>]
let ``A body edit with static data that the running module does not hold is refused`` (data: string) =
    let baseline =
        baselineOf (compileImage "BodyEditNewStaticData" (staticDataSource staticDataBaseline))

    match refused baseline (compileImage "BodyEditNewStaticData" (staticDataSource data)) [ "first" ] with
    | BodyEditRefusal.UnsupportedAddition(_, "static data") -> ()
    | refusal -> failwith refusal.Message

[<Theory>]
[<InlineData(false, true)>]
[<InlineData(true, false)>]
[<InlineData(true, true)>]
let ``A body edit keeps the runtime-async flag and refuses a change to it`` (baselineAsync: bool) (updatedAsync: bool) =
    let original =
        compileImage "BodyEditAsyncFlag" (concatSource 42)
        |> patchImplAttributes "getValue" baselineAsync

    let updated =
        compileImage "BodyEditAsyncFlag" (concatSource 43)
        |> patchImplAttributes "getValue" updatedAsync

    match emit (baselineOf original) updated [ "getValue" ] with
    | Ok(ValueSome delta) when baselineAsync = updatedAsync ->
        withDeltaReader delta.Metadata (fun reader ->
            let methodDef = reader.GetMethodDefinition(MetadataTokens.MethodDefinitionHandle 1)
            Assert.Equal(0x2000, int methodDef.ImplAttributes &&& 0x2000))
    | Result.Error(BodyEditRefusal.MetadataChanged(definition, "its runtime-async implementation flag")) when baselineAsync <> updatedAsync ->
        Assert.Equal("Sample::getValue", definition)
    | result -> failwith $"Unexpected result {result}"

[<Theory>]
[<InlineData("let helper (value: Shared.T) = 1\nlet getValue () = helper null")>]
[<InlineData("let mutable shared: Shared.T = null\nlet getValue () = if isNull shared then 1 else 2")>]
let ``A body edit that uses a definition whose type moved to another assembly is refused`` (declarations: string) =
    let sharedType assemblyName =
        CSharp "namespace Shared { public class T { } }" |> withName assemblyName

    let source = $"\nmodule Sample\n\n{declarations}\n"
    let baseline = baselineOf (compileImageWith [ sharedType "SharedA" ] "BodyEditScope" source)
    let updated = compileImageWith [ sharedType "SharedB" ] "BodyEditScope" source

    match refused baseline updated [ "getValue" ] with
    | BodyEditRefusal.MetadataChanged(_, "its signature") -> ()
    | refusal -> failwith refusal.Message

[<Fact>]
let ``A body edit with a calli instruction is refused`` () =
    let baseline = baselineOf (compileImage "BodyEditCalli" (maxSource "0"))
    let updated = compileImage "BodyEditCalli" (maxSource "System.Math.Max(1, 2)")
    let call = Array.append [| 0x28uy |] (BitConverter.GetBytes(memberReferenceToken updated "Max"))

    let callOffset =
        updated.Assembly |> Array.windowed call.Length |> Array.findIndex ((=) call)

    let assembly = Array.copy updated.Assembly
    assembly[callOffset] <- 0x29uy

    match refused baseline { updated with Assembly = assembly } [ "getValue" ] with
    | BodyEditRefusal.UnsupportedConstruct detail -> Assert.Contains("calli", detail)
    | refusal -> failwith refusal.Message

[<Theory>]
[<InlineData("let describe<'T> (value: 'T) = System.String.Concat(\"PREFIX\", value.ToString())", "describe")>]
[<InlineData("type Box<'T>(value: 'T) =\n    member _.Describe() = System.String.Concat(\"PREFIX\", value.ToString())", "Describe")>]
let ``A body edit in a generic context requires the generic update capability`` (declaration: string) (methodName: string) =
    let source (prefix: string) =
        let body = declaration.Replace("PREFIX", prefix)
        $"\nmodule Sample\n\n{body}\n"

    let baseline = baselineOf (compileImage "BodyEditGeneric" (source "a"))
    let delta = emitted baseline (compileImage "BodyEditGeneric" (source "b")) [ methodName ]

    Assert.Equal<EditAndContinueCapability list>(
        [ EditAndContinueCapability.Baseline; EditAndContinueCapability.GenericUpdateMethod ],
        delta.RequiredCapabilities
    )

[<Fact>]
let ``A body edit carries the sequence points of the fresh portable PDB`` () =
    let original = compileImage "BodyEditPdb" (concatSource 42)
    let baseline = baselineOf original
    let updated = compileImage "BodyEditPdb" (concatSource 43)
    let delta = emitted baseline updated [ "getValue" ]

    let sequencePoints (reader: MetadataReader) (handle: MethodDefinitionHandle) =
        reader.GetMethodDebugInformation(handle).GetSequencePoints()
        |> Seq.map (fun point ->
            reader.GetString(reader.GetDocument(point.Document).Name),
            point.Offset,
            point.StartLine,
            point.StartColumn,
            point.EndLine,
            point.EndColumn)
        |> Seq.toList

    let expected =
        use provider =
            MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.Create<byte>(updated.Pdb))

        let methodHandle =
            withImageReader updated.Assembly (fun reader -> findMethod reader "getValue")

        sequencePoints (provider.GetMetadataReader()) methodHandle

    use provider =
        MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.Create<byte>(Option.get delta.Pdb))

    let reader = provider.GetMetadataReader()
    Assert.NotEmpty expected
    Assert.Equal<_ list>(expected, sequencePoints reader (MetadataTokens.MethodDefinitionHandle 1))

    let methodRow = rowOf (baselineToken baseline original "getValue")

    Assert.Equal<int list>(
        [ 0x31000000 ||| methodRow ],
        reader.GetEditAndContinueMapEntries() |> Seq.map MetadataTokens.GetToken |> Seq.toList
    )

[<Theory>]
[<InlineData(false)>]
[<InlineData(true)>]
let ``A body edit without the portable PDB of the fresh image is refused`` (useBaselinePdb: bool) =
    let original = compileImage "BodyEditPdbMismatch" (concatSource 42)
    let updated = compileImage "BodyEditPdbMismatch" (concatSource 43)
    let pdb = if useBaselinePdb then Some original.Pdb else None

    match emitWith pdb (baselineOf original) updated [ "getValue" ] with
    | Result.Error(BodyEditRefusal.DebugInformationMismatch _) -> ()
    | result -> failwith $"Unexpected result {result}"

[<Fact>]
let ``An empty edit produces no generation`` () =
    let image = compileImage "BodyEditEmpty" (concatSource 42)

    let result =
        emitMethodBodyDelta
            {
                Baseline = baselineOf image
                UpdatedMethods = []
                Additions = IlxDeltaAddedDefinitions.DefinitionAdditions.None
                Image = image.Assembly
                Pdb = Some image.Pdb
            }

    Assert.Equal(Ok ValueNone, result)

[<Fact>]
let ``An update of a method that the running module does not hold is refused`` () =
    let baseline = baselineOf (compileImage "BodyEditMissing" (maxSource "0"))

    let updated =
        compileImage "BodyEditMissing" (maxSource "0\nlet added () = 1")

    match refused baseline updated [ "added" ] with
    | BodyEditRefusal.MethodNotFound "Sample::added" -> ()
    | refusal -> failwith refusal.Message
