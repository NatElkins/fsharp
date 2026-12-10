// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

module HotReload.HotReloadCompileTests

open System
open System.Collections.Immutable
open System.IO
open System.Reflection.Metadata
open System.Reflection.PortableExecutable
open System.Text.RegularExpressions
open Xunit

open FSharp.Compiler
open FSharp.Compiler.AbstractIL
open FSharp.Test
open FSharp.Test.Compiler

let private sample =
    """
module Sample

let transform (values: int list) =
    let offset = 1
    values
    |> List.filter (fun v -> v > 0)
    |> List.map (fun v -> List.map (fun u -> u + offset + v) [ v ] |> List.sum)

let computeAsync (input: int) =
    task {
        let! x = System.Threading.Tasks.Task.FromResult(input + 1)
        let! y = System.Threading.Tasks.Task.FromResult(x * 2)
        return x + y
    }
"""

let private hotReloadOptions = [ "--test:HotReloadDeltas"; "--debug:portable"; "--optimize-" ]

let private compileIn (directory: DirectoryInfo) (options: string list) (source: string) =
    FSharp source
    |> withName "Sample"
    |> asLibrary
    |> withOptions options
    |> withOutputDirectory (Some directory)
    |> compile

let private hotReloadCompile (options: string list) (source: string) =
    FSharp source
    |> asLibrary
    |> withOptions [ yield! hotReloadOptions; yield! options ]
    |> compile

type private Output = { Image: byte[]; Pdb: byte[] }

let private outputOf (result: CompilationResult) =
    let path = result |> shouldSucceed |> _.OutputPath |> Option.get

    {
        Image = File.ReadAllBytes path
        Pdb = File.ReadAllBytes(Path.ChangeExtension(path, ".pdb"))
    }

let private typeNames (image: byte[]) =
    use pe = new PEReader(ImmutableArray.Create<byte>(image))
    let reader = pe.GetMetadataReader()

    [
        for handle in reader.TypeDefinitions do
            reader.GetString(reader.GetTypeDefinition(handle).Name)
    ]

/// The names of the image that contain a text, with the path of the types that hold them, as
/// Outer/Inner/Name.
let private typePathsWith (text: string) (image: byte[]) =
    use pe = new PEReader(ImmutableArray.Create<byte>(image))
    let reader = pe.GetMetadataReader()

    let rec path (handle: TypeDefinitionHandle) =
        let definition = reader.GetTypeDefinition handle
        let name = reader.GetString definition.Name
        let declaring = definition.GetDeclaringType()

        if declaring.IsNil then name else path declaring + "/" + name

    [
        for handle in reader.TypeDefinitions do
            let name = reader.GetString(reader.GetTypeDefinition(handle).Name)

            if name.IndexOf(text, StringComparison.Ordinal) >= 0 then
                path handle
    ]
    |> List.sort

let private lambdaMapCount (pdb: byte[]) =
    EncMethodDebugInformation.readEncMethodDebugInfoFromPortablePdb pdb
    |> Map.filter (fun _ info -> not info.Lambdas.IsEmpty)
    |> Map.count

let private stateMapCount (pdb: byte[]) =
    EncMethodDebugInformation.readEncMethodDebugInfoFromPortablePdb pdb
    |> Map.filter (fun _ info -> not info.StateMachineStates.IsEmpty)
    |> Map.count

let private hasLineNumberedName (names: string list) =
    names |> List.exists (fun name -> Regex.IsMatch(name, "@[0-9]"))

/// The closure-name tables that a session started from disk reads, by method name.
let private closureNamesFromDisk (output: Output) =
    let baseline =
        HotReloadBaseline.readFromAssemblyAndPdbBytes output.Image (Some output.Pdb)

    let methodNames =
        baseline.TokenMaps.MethodTokens
        |> Seq.map (fun (KeyValue(key, token)) -> token, key.Name)
        |> Map.ofSeq

    baseline.EncClosureNames
    |> Seq.map (fun (KeyValue(token, names)) -> methodNames[token], names)
    |> Map.ofSeq

[<Theory>]
[<InlineData("--debug-", 2031)>]
[<InlineData("--optimize+", 2032)>]
[<InlineData("--debug:embedded", 2033)>]
let ``The hot reload flag rejects options it cannot work with`` (option: string, errorCode: int) =
    hotReloadCompile [ option ] "module M\nlet f () = 1"
    |> shouldFail
    |> withErrorCode errorCode
    |> ignore

[<Fact>]
let ``Closures take occurrence names without source lines`` () =
    let output = hotReloadCompile [] sample |> outputOf
    let names = typeNames output.Image

    Assert.False(hasLineNumberedName names, $"%A{names}")
    Assert.Contains("transform@hotreload#g0_o0", names)
    Assert.Contains(names, (fun name -> Regex.IsMatch(name, "^transform@hotreload#g0_o[0-9]+_[0-9]+$")))

[<Fact>]
let ``A compile without the flag keeps line names and writes no lambda maps`` () =
    let output =
        FSharp sample
        |> asLibrary
        |> withOptions [ "--debug:portable"; "--optimize-" ]
        |> compile
        |> outputOf

    let names = typeNames output.Image

    Assert.True(hasLineNumberedName names, $"%A{names}")
    Assert.DoesNotContain(names, (fun name -> name.IndexOf("@hotreload", StringComparison.Ordinal) >= 0))
    Assert.Equal(0, lambdaMapCount output.Pdb)
    Assert.Equal(0, stateMapCount output.Pdb)

[<Fact>]
let ``The same source gives the same image and PDB`` () =
    let directory = TestFramework.createTemporaryDirectory ()
    let first = compileIn directory hotReloadOptions sample |> outputOf
    let second = compileIn directory hotReloadOptions sample |> outputOf

    Assert.True((first.Image = second.Image), "The images differ.")
    Assert.True((first.Pdb = second.Pdb), "The PDBs differ.")

[<Fact>]
let ``The PDB maps every occurrence-named closure of the image`` () =
    let output = hotReloadCompile [] sample |> outputOf
    let mapped = closureNamesFromDisk output

    let occurrenceNamed =
        typeNames output.Image
        |> List.filter (fun name -> name.IndexOf("@hotreload#", StringComparison.Ordinal) >= 0)
        |> Set.ofList

    Assert.Contains(mapped["transform"].Keys, (fun chain -> chain.Length = 2))
    Assert.Equal<Set<string>>(occurrenceNamed, set [ for KeyValue(_, names) in mapped do yield! names.Values ])
    Assert.Equal(mapped.Count, lambdaMapCount output.Pdb)

[<Fact>]
let ``Generated type names and EnC debug information stay when lines move`` () =
    let moved = sample.Replace("let transform", "// A comment and a blank line move every line below.\n\nlet transform")
    let before = hotReloadCompile [] sample |> outputOf
    let after = hotReloadCompile [] moved |> outputOf
    let encInfo output = EncMethodDebugInformation.readEncMethodDebugInfoFromPortablePdb output.Pdb

    Assert.Equal<string list>(typeNames before.Image, typeNames after.Image)
    Assert.True((encInfo before = encInfo after), $"%A{encInfo before}\n%A{encInfo after}")

[<Fact>]
let ``A task method carries the state map of its resume points`` () =
    let output = hotReloadCompile [] sample |> outputOf

    let baseline =
        HotReloadBaseline.readFromAssemblyAndPdbBytes output.Image (Some output.Pdb)

    let token =
        baseline.TokenMaps.MethodTokens
        |> Seq.pick (fun (KeyValue(key, token)) -> if key.Name = "computeAsync" then Some token else None)

    let states =
        baseline.EncMethodDebugInfos[token].StateMachineStates
        |> List.map (fun state -> state.StateNumber, state.SyntaxOffset)

    Assert.Equal<(int * int) list>([ 1, 0; 2, 1 ], states)
    Assert.Equal(1, stateMapCount output.Pdb)

let private membersOfTypes =
    """
module Sample

type Customer() =
    member _.Total(values: int list) = values |> List.map (fun v -> v + 1) |> List.sum

type First() =
    member _.Apply(x: int) = [ x ] |> List.map (fun v -> v + 1) |> List.head

type Second() =
    member _.Apply(x: int) = [ x ] |> List.map (fun v -> v * 2) |> List.head

let Apply (x: int) = [ x ] |> List.map (fun v -> v * 10) |> List.head

type Writer() =
    inherit System.IO.StringWriter()
    member this.Width(x: int) = [ x ] |> List.map (fun v -> v + this.CoreNewLine.Length) |> List.head
"""

// IlxGen nests the closures of a member in the module under --realsig-, unless the body reads a
// protected field, and in the member's type under --realsig+. The three Apply closures share the
// module under --realsig-, so they keep replay names there.
[<Theory>]
[<InlineData("--realsig-", "Sample/Total@hotreload#g0_o0 Sample/Writer/Width@hotreload#g0_o0")>]
[<InlineData("--realsig+",
             "Sample/Apply@hotreload#g0_o0 Sample/Customer/Total@hotreload#g0_o0 Sample/First/Apply@hotreload#g0_o0 Sample/Second/Apply@hotreload#g0_o0 Sample/Writer/Width@hotreload#g0_o0")>]
let ``Closures of members take occurrence names in the type that holds them`` (realsig: string, expected: string) =
    let output = hotReloadCompile [ realsig ] membersOfTypes |> outputOf

    Assert.Equal<string list>(expected.Split(' ') |> List.ofArray, typePathsWith "@hotreload#" output.Image)
    Assert.Equal(5, (typePathsWith "@hotreload" output.Image).Length)

let private shadowedNames =
    """
module Sample

type ``f@hotreload#g0_o0``() =
    member _.Value = 1

type Shape =
    | ``Scale@hotreload#g0_o0`` of int
    | Empty

    member _.Scale(x: int) = [ x ] |> List.map (fun v -> v * 2) |> List.head

let f (k: int) = id (fun (v: int) -> v + k)

let g (k: int) = id (fun (v: int) -> v - k)
"""

// A compile without the flag gives f and Scale closures named by line, so this source compiles. The
// type f@hotreload#g0_o0 and, under --realsig+, the case class of Shape take the occurrence names
// of the closures of f and Scale, so those members keep replay names and no lambda map.
[<Theory>]
[<InlineData("--realsig-",
             "Sample/Scale@hotreload#g0_o0 Sample/Shape/Scale@hotreload#g0_o0 Sample/Shape/Scale@hotreload#g0_o0@DebugTypeProxy Sample/f@hotreload#g0_o0 Sample/g@hotreload#g0_o0")>]
[<InlineData("--realsig+",
             "Sample/Shape/Scale@hotreload#g0_o0 Sample/Shape/Scale@hotreload#g0_o0@DebugTypeProxy Sample/f@hotreload#g0_o0 Sample/g@hotreload#g0_o0")>]
let ``A type of the source with the form of an occurrence name keeps the closures of its member on replay names``
    (realsig: string, expected: string)
    =
    // FS1104 warns that names with '@' are reserved for code generation.
    let output = hotReloadCompile [ realsig; "--nowarn:1104" ] shadowedNames |> outputOf
    let mapped = closureNamesFromDisk output

    Assert.Equal<string list>(expected.Split(' ') |> List.ofArray, typePathsWith "@hotreload#" output.Image)
    Assert.Contains("Sample/f@hotreload", typePathsWith "@hotreload" output.Image)
    Assert.False(mapped.ContainsKey "f", $"%A{mapped}")
    Assert.True(mapped.ContainsKey "g", $"%A{mapped}")
