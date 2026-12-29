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

let private compileImageConfigured
    (configure: CompilationUnit -> CompilationUnit)
    (references: CompilationUnit list)
    (assemblyName: string)
    (source: string)
    =
    let output =
        FSharp source
        |> withName assemblyName
        |> withReferences references
        |> configure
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

let private compileImageWith = compileImageConfigured id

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
            Image = image.Assembly
            Pdb = pdb
            ProvenClosureClasses = Map.empty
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

/// Points the Name column of the AssemblyRef row named `name` at the name of the row named `sameAs`, so two
/// rows of the image share one simple name and differ in their other identity columns.
let private renameAssemblyReference (name: string) (sameAs: string) (image: Image) =
    let assembly = Array.copy image.Assembly
    use pe = new PEReader(ImmutableArray.Create<byte>(image.Assembly))
    let reader = pe.GetMetadataReader()

    let find (referenceName: string) =
        reader.AssemblyReferences
        |> Seq.find (fun handle -> reader.GetString(reader.GetAssemblyReference(handle).Name) = referenceName)

    let indexSize heap =
        if reader.GetHeapSize heap < 0x10000 then 2 else 4

    // The version (8 bytes), the flags (4) and the PublicKeyOrToken blob index come before the name.
    let offset =
        pe.PEHeaders.MetadataStartOffset
        + reader.GetTableMetadataOffset TableIndex.AssemblyRef
        + (MetadataTokens.GetRowNumber(find name) - 1) * reader.GetTableRowSize TableIndex.AssemblyRef
        + 12
        + indexSize HeapIndex.Blob

    let target = MetadataTokens.GetHeapOffset(reader.GetAssemblyReference(find sameAs).Name)

    if indexSize HeapIndex.String = 2 then
        BinaryPrimitives.WriteUInt16LittleEndian(Span(assembly, offset, 2), uint16 target)
    else
        BinaryPrimitives.WriteInt32LittleEndian(Span(assembly, offset, 4), target)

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

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A body edit applies through the runtime for two generations`` () =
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
let ``The PDB delta preserves local scopes and imports for the updated method`` () =
    let source value = (concatSource value).Replace("module Sample", "module Sample\nopen System\nlet other () = 0")
    let original = compileImage "BodyEditScopes" (source 42)
    let updated = compileImage "BodyEditScopes" (source 43)
    let baseline = baselineOf original
    let delta = emitted baseline updated [ "getValue" ]
    let methodRow = baselineToken baseline original "getValue" &&& 0xFFFFFF
    let methodHandle = MetadataTokens.MethodDefinitionHandle methodRow

    let scopes (reader: MetadataReader) =
        [
            for handle in reader.GetLocalScopes methodHandle do
                let scope = reader.GetLocalScope handle
                let variables =
                    [
                        for variableHandle in scope.GetLocalVariables() do
                            let variable = reader.GetLocalVariable variableHandle
                            reader.GetString variable.Name, variable.Index, variable.Attributes
                    ]

                let imports = reader.GetImportScope scope.ImportScope
                let targets =
                    [
                        for import in imports.GetImports() do
                            match import.Kind with
                            | ImportDefinitionKind.ImportNamespace -> yield System.Text.Encoding.UTF8.GetString(reader.GetBlobBytes import.TargetNamespace)
                            | ImportDefinitionKind.ImportType -> yield string (MetadataTokens.GetToken import.TargetType)
                            | kind -> failwith $"Unexpected import {kind}"
                    ]

                scope.StartOffset, scope.Length, variables, targets
        ]

    use fresh = MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.Create<byte>(updated.Pdb))
    use provider = MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.Create<byte>(Option.get delta.Pdb))
    let reader = provider.GetMetadataReader()
    let expected = scopes (fresh.GetMetadataReader())
    Assert.NotEmpty expected
    Assert.True(methodRow > 1)
    Assert.True((expected = scopes reader))
    Assert.Equal<int list>([ 0x31000000 ||| methodRow ], reader.GetEditAndContinueMapEntries() |> Seq.map MetadataTokens.GetToken |> Seq.toList)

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

    Assert.Equal<int list>([ 4 ], deltaBodies first |> List.map _.Rva)
    Assert.Equal<byte list>([ 0uy; 0uy; 0uy; 0uy ], List.ofArray first.IL[0..3])

    let (_, literalToken, _) =
        first.UserStringUpdates |> List.find (fun (_, _, literal) -> literal = "43")

    Assert.Equal<string list>([ "v"; "43" ], first.UserStringUpdates |> List.map (fun (_, _, literal) -> literal))
    Assert.True(hasInstruction 0x72uy literalToken (Assert.Single(deltaBodies first)).Code)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A body edit appends a new member reference once and reuses it in the next generation`` () =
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

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A body edit with an exception handler applies through the runtime`` () =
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

[<Fact>]
let ``A body edit resolves new type references through the assembly reference of their own version`` () =
    let library (name: string) (version: string) (newType: string) =
        CSharp
            $"""[assembly: System.Reflection.AssemblyVersion("{version}")] namespace {name} {{ public class T {{ }} public class {newType} {{ }} }}"""
        |> withName name

    let references =
        [ library "SharedOld" "1.0.0.0" "V"; library "SharedNew" "2.0.0.0" "U" ]

    // The image names both references SharedOld, as for two versions of one assembly.
    let compile (body: string) =
        compileImageWith
            references
            "BodyEditSameName"
            $"\nmodule Sample\n\nlet older () = SharedOld.T()\nlet newer () = SharedNew.T()\nlet getValue () = {body}\n"
        |> renameAssemblyReference "SharedNew" "SharedOld"

    let original = compile "0"
    let baseline = baselineOf original

    let rowOfVersion =
        withImageReader original.Assembly (fun reader ->
            [
                for handle in reader.AssemblyReferences do
                    let reference = reader.GetAssemblyReference handle

                    if reader.GetString reference.Name = "SharedOld" then
                        reference.Version.Major, MetadataTokens.GetRowNumber handle
            ])
        |> Map.ofList

    Assert.Equal<int list>([ 1; 2 ], Map.keys rowOfVersion |> List.ofSeq)

    let delta =
        emitted baseline (compile "if isNull (SharedOld.V()) || isNull (SharedNew.U()) then 1 else 2") [ "getValue" ]

    Assert.Empty(loggedRows TableNames.AssemblyRef delta)

    // Strings that the delta adds continue the offsets of the original heap.
    let stringHeapSize = baseline.Metadata.HeapSizes.StringHeapSize

    let scopes =
        withDeltaReader delta.Metadata (fun reader ->
            [
                for handle in reader.TypeReferences do
                    let reference = reader.GetTypeReference handle
                    let offset = MetadataTokens.GetHeapOffset reference.Name

                    let name =
                        if offset >= stringHeapSize then
                            reader.GetString(MetadataTokens.StringHandle(offset - stringHeapSize))
                        else
                            withImageReader original.Assembly (fun original -> original.GetString reference.Name)

                    name, MetadataTokens.GetRowNumber reference.ResolutionScope
            ])

    // Each new TypeRef resolves through the reference of its own version.
    Assert.Equal<(string * int) list>([ "U", rowOfVersion[2]; "V", rowOfVersion[1] ], List.sort scopes)

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A body edit re-emits the closure classes that the method uses`` () =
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

let private checkGeneratedBodyEdit name body readValue =
    requireRuntimeUpdates ()
    let compile value = compileImage name (closureSource (body value))
    let original = compile 1
    let delta = emitted (baselineOf original) (compile 2) [ "getValue" ]
    let assembly = Assembly.Load original.Assembly
    let run () = invoke assembly "getValue" |> readValue
    Assert.Equal<int>(1, run ())
    apply assembly delta
    Assert.Equal<int>(2, run ())

[<FactForNETCOREAPP>]
let ``An edit to a sequence updates the yielded value`` () =
    checkGeneratedBodyEdit "BodyEditSequence" (fun n -> $"seq {{ yield %d{n} }}") (unbox<seq<int>> >> Seq.exactlyOne)

[<FactForNETCOREAPP>]
let ``An edit to a task updates its result`` () =
    checkGeneratedBodyEdit "BodyEditTask" (fun n -> $"task {{ return %d{n} }}") (fun value ->
        (unbox<System.Threading.Tasks.Task<int>> value).GetAwaiter().GetResult())

[<FactForNETCOREAPP>]
let ``An edit to an object expression updates its interface method`` () =
    checkGeneratedBodyEdit
        "BodyEditObject"
        (fun n -> $"{{ new System.IComparable with member _.CompareTo _ = %d{n} }}")
        (fun value -> (unbox<IComparable> value).CompareTo(null))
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

[<Theory>]
[<InlineData("[ 41 ] |> List.map (fun x -> x + 1) |> List.head",
             "let k = 1 in [ 41 ] |> List.map (fun x -> x + k) |> List.head",
             "Sample.Pipe #1 stage #1 at line 5@5")>]
// The class keeps its name and members and derives from another base type.
[<InlineData("{ new obj() with override _.ToString() = \"a\" } |> string",
             "{ new System.Exception() with override _.ToString() = \"a\" } |> string",
             "Sample.Pipe #1 input at line 5@5")>]
let ``A body edit that changes the shape of a closure class is refused`` (baselineBody: string) (updatedBody: string) (closureClass: string) =
    let baseline = baselineOf (compileImage "BodyEditCapture" (closureSource baselineBody))
    let updated = compileImage "BodyEditCapture" (closureSource updatedBody)

    // The caller proves that the class keeps its place, so only the shape check can refuse the edit.
    let proven =
        withImageReader updated.Assembly (fun reader ->
            let fresh =
                reader.TypeDefinitions
                |> Seq.find (fun handle -> HotReloadMetadataIdentity.typeDefinitionName reader handle = closureClass)

            Map [ MetadataTokens.GetToken(TypeDefinitionHandle.op_Implicit fresh: EntityHandle), baseline.Definitions.Types[closureClass] ])

    let result =
        emitMethodBodyDelta
            {
                Baseline = baseline
                UpdatedMethods = [ methodKey updated "getValue" ]
                Image = updated.Assembly
                Pdb = Some updated.Pdb
                ProvenClosureClasses = proven
            }

    match result with
    | Result.Error(BodyEditRefusal.MetadataChanged(definition, "the shape of its compiler-generated class")) ->
        Assert.Equal(closureClass, definition)
    | Result.Error refusal -> failwith refusal.Message
    | Ok _ -> failwith "The emitter accepted an edit that it must refuse."

let private handler (key: string) (body: string) =
    $"handlers[\"{key}\"] <- (fun (x: int) -> {body})"

/// `register` stores two handlers whose lambdas have the same shape, and `run` calls the stored delegates.
/// `declaration` fills line 5, so it moves no line.
let private handlersSourceWith (declaration: string) (first: string) (second: string) =
    $"""
module Sample

let handlers = System.Collections.Generic.Dictionary<string, int -> int>()
{declaration}
let register () =
    {first}
    {second}

let run () = string (handlers["A"] 5) + "," + string (handlers["B"] 5)
"""

let private handlersSource = handlersSourceWith ""

#if NETCOREAPP
let private runHandlers (assembly: Assembly) = invoke assembly "run" :?> string

/// What `run` returns in a full build of the source.
let private fullBuild (source: string) =
    let assembly = Assembly.Load (compileImage "ClosureIdentity" source).Assembly
    invoke assembly "register" |> ignore
    runHandlers assembly

/// Loads the source and calls `register` once, as a running app does at startup.
let private registered (source: string) =
    let image = compileImage "ClosureIdentity" source
    let assembly = Assembly.Load image.Assembly
    invoke assembly "register" |> ignore
    assembly, baselineOf image

/// The stored delegates must return what a full build of the source returns when the emitter accepts the
/// edit, and must not change when it asks for a restart. Returns the next baseline when the edit applied.
let private appliedOrRefused (assembly: Assembly) (source: string) result =
    let running = runHandlers assembly

    match result with
    | Ok(ValueSome(delta: IlxDelta)) ->
        apply assembly delta
        Assert.Equal(fullBuild source, runHandlers assembly)
        ValueSome delta.NextBaseline
    | Result.Error(BodyEditRefusal.AmbiguousClosureIdentity _) ->
        Assert.Equal(running, runHandlers assembly)
        ValueNone
    | Ok ValueNone -> failwith "The request produced no delta."
    | Result.Error refusal -> failwith refusal.Message

let private updateHandlers assembly baseline (source: string) =
    emit baseline (compileImage "ClosureIdentity" source) [ "register" ]
    |> appliedOrRefused assembly source

/// Pairs the fresh closure classes of register with running classes, in name order, as a caller with a proof
/// would. `pair` gives the running class of each fresh class.
let private provenHandlerClasses (baseline: HotReloadBaseline.FSharpEmitBaseline) (pair: string list -> string list) (image: Image) =
    withImageReader image.Assembly (fun reader ->
        let classes =
            reader.TypeDefinitions
            |> Seq.map (fun handle ->
                HotReloadMetadataIdentity.typeDefinitionName reader handle, MetadataTokens.GetToken(TypeDefinitionHandle.op_Implicit handle: EntityHandle))
            |> Seq.filter (fun (name, _) -> name.Contains("register@", StringComparison.Ordinal))
            |> Seq.sort
            |> Seq.toList

        classes
        |> List.map fst
        |> pair
        |> List.map2 (fun (_, fresh) running -> fresh, baseline.Definitions.Types[running]) classes
        |> Map.ofList)
#endif

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``Reordered handlers keep the stored delegates correct or ask for a restart that leaves the baseline usable`` () =
    requireRuntimeUpdates ()
    let distinct = handlersSource (handler "A" "x + 1") (handler "B" "x * 10")
    let twins = handlersSource (handler "A" "x + 1") (handler "B" "x + 1")

    for original, reordered, inPlace, inPlaceResult in
        [
            // The lines swap. Each class keeps its position, so both get the other lambda's code.
            distinct, handlersSource (handler "B" "x * 10") (handler "A" "x + 1"), handlersSource (handler "A" "x + 2") (handler "B" "x * 10"), "7,50"
            // B moves first with an edit. Only the first class changes, to the code of B.
            distinct, handlersSource (handler "B" "x + 2") (handler "A" "x * 10"), handlersSource (handler "A" "x + 2") (handler "B" "x * 10"), "7,50"
            // Twins swap and A changes. Only the second class changes, and it held B.
            twins, handlersSource (handler "B" "x + 1") (handler "A" "x + 2"), handlersSource (handler "A" "x + 1") (handler "B" "x + 2"), "6,7"
        ]
        do
        let assembly, baseline = registered original

        if (updateHandlers assembly baseline reordered).IsNone then
            apply assembly (emitted baseline (compileImage "ClosureIdentity" inPlace) [ "register" ])
            Assert.Equal(fullBuild inPlace, runHandlers assembly)
            Assert.Equal(inPlaceResult, runHandlers assembly)
#endif

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``Handler edits in place apply when the method that creates the closures keeps its code`` () =
    requireRuntimeUpdates ()
    let distinct = handlersSource (handler "A" "x + 1") (handler "B" "x * 10")

    for original, edited, result in
        [
            distinct, handlersSource (handler "A" "x + 2") (handler "B" "x * 10"), "7,50"
            // The closure classes get the code that the swap in the previous test gives them.
            distinct, handlersSource (handler "A" "x * 10") (handler "B" "x + 1"), "50,6"
            handlersSource (handler "A" "x + 1") (handler "B" "x + 1"), handlersSource (handler "A" "x + 1") (handler "B" "x + 2"), "6,7"
        ]
        do
        let assembly, baseline = registered original
        apply assembly (emitted baseline (compileImage "ClosureIdentity" edited) [ "register" ])
        Assert.Equal(fullBuild edited, runHandlers assembly)
        Assert.Equal(result, runHandlers assembly)
#endif

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A closure edit counts every body that the method creating the closures ran with`` () =
    requireRuntimeUpdates ()
    let assembly, baseline = registered (handlersSource (handler "A" "x + 1") (handler "B" "x + 1"))
    let edited = handlersSource (handler "A" "x + 2") (handler "B" "x + 1")
    let first = emitted baseline (compileImage "ClosureIdentity" edited) [ "register" ]
    apply assembly first
    Assert.Equal("7,6", runHandlers assembly)

    // Only register changes. The first class keeps the code that the first delta gave it.
    let swapped = handlersSource (handler "B" "x + 2") (handler "A" "x + 1")
    let second = emitted first.NextBaseline (compileImage "ClosureIdentity" swapped) [ "register" ]
    apply assembly second
    invoke assembly "register" |> ignore
    Assert.Equal(fullBuild swapped, runHandlers assembly)
    Assert.Equal("6,7", runHandlers assembly)

    // register gets its original code back. The stored delegates still come from the swapped body.
    let third = emitted second.NextBaseline (compileImage "ClosureIdentity" edited) [ "register" ]
    apply assembly third
    Assert.Equal("6,7", runHandlers assembly)

    // A full build gives A x + 5. Applied, the change would reach the stored B delegate instead.
    updateHandlers assembly third.NextBaseline (handlersSource (handler "A" "x + 5") (handler "B" "x + 1"))
    |> ignore
#endif

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A proof from the caller applies a closure edit whose creating method changed, for the pairing the emitter uses`` () =
    requireRuntimeUpdates ()

    let emitProven pair (source: string) =
        let assembly, baseline = registered (handlersSource (handler "A" "x + 1") (handler "B" "x * 10"))
        let image = compileImage "ClosureIdentity" source
        let proven = provenHandlerClasses baseline pair image

        let result =
            emitMethodBodyDelta
                {
                    Baseline = baseline
                    UpdatedMethods = [ methodKey image "register" ]
                    Image = image.Assembly
                    Pdb = Some image.Pdb
                    ProvenClosureClasses = proven
                }

        proven, assembly, appliedOrRefused assembly source result

    // A new type moves the rows of the fresh classes. register also reads the count on the line of B, and A
    // changes in place, so each class keeps its place.
    let shifted first (second: string) =
        handlersSourceWith "type Shift() = member _.Value = 1" first (second + "; ignore handlers.Count")

    let proven, assembly, next =
        emitProven id (shifted (handler "A" "x + 2") (handler "B" "x * 10"))

    Assert.True(proven |> Map.exists (<>))
    Assert.True(next.IsSome)
    Assert.Equal("7,50", runHandlers assembly)

    // The proof kept both places, so the next edit of B applies without one.
    let edited = shifted (handler "A" "x + 2") (handler "B" "x * 20")
    apply assembly (emitted next.Value (compileImage "ClosureIdentity" edited) [ "register" ])
    Assert.Equal(fullBuild edited, runHandlers assembly)

    // In the reviewed reorder each running class has its lambda in the other fresh class. The emitter pairs
    // a fresh class with the running class of its name, so it cannot apply that proof.
    let _, _, _ =
        emitProven List.rev (handlersSource (handler "B" "x + 2") (handler "A" "x * 10"))

    ()
#endif

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A body edit pairs static data with the baseline field that holds the same bytes`` () =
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

#if NETCOREAPP
[<FactForNETCOREAPP>]
let ``A runtime-async method takes body edits through the runtime and keeps its last update when its flag would change`` () =
    requireRuntimeUpdates ()

    let source (body: string) =
        $"""
module Sample

open System.Runtime.CompilerServices
open System.Threading.Tasks
open Microsoft.FSharp.Core.CompilerServices

let getValue () : Task<int> =
{body}
"""

    let runtimeAsync (added: int) =
        source
            $"    StateMachineHelpers.__runtimeAsyncReturn (\n        let first = AsyncHelpers.Await(Task.FromResult 40)\n        first + %d{added}\n    )"

    // The runtime-async intrinsics are in the .NETCoreApp build of FSharp.Core.
    let compile =
        compileImageConfigured (withLangVersionPreview >> withFSharpCoreShippedNet) [] "BodyEditRuntimeAsync"

    let isRuntimeAsync (image: Image) =
        withImageReader image.Assembly (fun reader ->
            int (reader.GetMethodDefinition(findMethod reader "getValue").ImplAttributes) &&& 0x2000 <> 0)

    let original = compile (runtimeAsync 2)
    Assert.True(isRuntimeAsync original)
    let assembly = Assembly.Load original.Assembly

    let value () =
        (invoke assembly "getValue" :?> System.Threading.Tasks.Task<int>).GetAwaiter().GetResult()

    Assert.Equal(42, value ())

    let first = emitted (baselineOf original) (compile (runtimeAsync 3)) [ "getValue" ]
    apply assembly first
    Assert.Equal(43, value ())

    // An ordinary task method has the same signature but returns its task through the other convention.
    let ordinary = compile (source "    Task.FromResult 44")
    Assert.False(isRuntimeAsync ordinary)

    match refused first.NextBaseline ordinary [ "getValue" ] with
    | BodyEditRefusal.MetadataChanged(definition, "its runtime-async implementation flag") ->
        Assert.Equal("Sample::getValue", definition)
    | refusal -> failwith refusal.Message

    Assert.Equal(43, value ())

    // The refusal leaves the baseline of the first update in use.
    apply assembly (emitted first.NextBaseline (compile (runtimeAsync 5)) [ "getValue" ])
    Assert.Equal(45, value ())
#endif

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

/// `mixed` has points in Sample.fs and B.fs. Generations 1 and 2 move its third point to AAA.fs, a document
/// that sorts before the others, so the fresh PDB's Document rows are not the delta's.
let private multiDocumentSource (directory: string) (generation: int) =
    let sample = Path.Combine(directory, "Sample.fs")
    let other = Path.Combine(directory, "B.fs")

    let third =
        if generation = 0 then
            sample
        else
            Path.Combine(directory, "AAA.fs")

    $"""
module Sample

let mixed (x: int) =
#line 20 "{sample}"
    let a = x + 1
#line 30 "{other}"
    let b = a * 2
#line 40 "{third}"
    let c = b - %d{3 + generation}
#line 23 "{sample}"
    c
"""

[<Fact>]
let ``A body edit of a method with points in several documents resolves them in the delta's Document table`` () =
    let directory = TestFramework.createTemporaryDirectory().FullName

    let compileGeneration generation =
        compileImage "BodyEditDocuments" (multiDocumentSource directory generation)

    // A document row that the PDB's own Document table lacks reads as "<no row N>".
    let sequencePoints (reader: MetadataReader) (handle: MethodDefinitionHandle) =
        reader.GetMethodDebugInformation(handle).GetSequencePoints()
        |> Seq.map (fun point ->
            let handle: EntityHandle = DocumentHandle.op_Implicit point.Document
            let row = MetadataTokens.GetRowNumber handle

            let document =
                if row >= 1 && row <= reader.Documents.Count then
                    reader.GetString(reader.GetDocument(point.Document).Name)
                else
                    $"<no row {row}>"

            document, point.Offset, point.IsHidden, point.StartLine, point.StartColumn, point.EndLine, point.EndColumn)
        |> Seq.toList

    let original = compileGeneration 0

    (baselineOf original, [ 1; 2 ])
    ||> List.fold (fun baseline generation ->
        let updated = compileGeneration generation
        let delta = emitted baseline updated [ "mixed" ]

        let expected =
            use provider =
                MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.Create<byte>(updated.Pdb))

            sequencePoints (provider.GetMetadataReader()) (withImageReader updated.Assembly (fun reader -> findMethod reader "mixed"))

        use provider =
            MetadataReaderProvider.FromPortablePdbImage(ImmutableArray.Create<byte>(Option.get delta.Pdb))

        Assert.NotEmpty expected
        Assert.Equal<_ list>(expected, sequencePoints (provider.GetMetadataReader()) (MetadataTokens.MethodDefinitionHandle 1))
        delta.NextBaseline)
    |> ignore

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
                Image = image.Assembly
                Pdb = Some image.Pdb
                ProvenClosureClasses = Map.empty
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
