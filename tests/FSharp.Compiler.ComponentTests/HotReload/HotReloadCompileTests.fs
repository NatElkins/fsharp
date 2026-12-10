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

/// The types of the image, with the path of the types that hold them, as Outer/Inner/Name.
let private typePaths (image: byte[]) =
    use pe = new PEReader(ImmutableArray.Create<byte>(image))
    let reader = pe.GetMetadataReader()

    let rec path (handle: TypeDefinitionHandle) =
        let definition = reader.GetTypeDefinition handle
        let name = reader.GetString definition.Name
        let declaring = definition.GetDeclaringType()

        if declaring.IsNil then name else path declaring + "/" + name

    [ for handle in reader.TypeDefinitions -> path handle ]

let private replayNamedTypes =
    """
module Sample

type ``Make@hotreload``() =
    member _.Value = 7

[<CompiledName("Make@hotreload-1")>]
type Taken() =
    member _.Value = 8

type Customer() =
    member _.Make(k: int) = System.Func<int, int>(fun v -> v + k)

type Shape =
    | ``Scale@hotreload`` of int
    | Empty

    member _.Scale(k: int) = System.Func<int, int>(fun v -> v * k)

module Other =
    type ``Build@hotreload``() =
        member _.Value = 9

let Build (k: int) = System.Func<int, int>(fun v -> v * 2 + k)

module Elsewhere =
    let Make (k: int) = System.Func<int, int>(fun v -> v - k)
"""

// The class of a delegate takes a replay name. Under --realsig- the classes of Customer.Make and
// Shape.Scale nest in Sample, where the source declares the first two replay names of Make. Under
// --realsig+ they nest in their own types, and the class of a case of Shape has the first replay
// name of Scale. Sample.Other declares the replay name of Build, but the class of Build nests in Sample.
[<Theory>]
[<InlineData("--realsig-",
             "Sample/Make@hotreload-2 Sample/Scale@hotreload Sample/Build@hotreload Sample/Elsewhere/Make@hotreload-3")>]
[<InlineData("--realsig+",
             "Sample/Customer/Make@hotreload Sample/Shape/Scale@hotreload-1 Sample/Build@hotreload Sample/Elsewhere/Make@hotreload-1")>]
let ``A closure skips the replay names of the types that the source declares where it nests``
    (realsig: string, closures: string)
    =
    // FS1104 warns that names with '@' are reserved for code generation.
    let output = hotReloadCompile [ realsig; "--nowarn:1104" ] replayNamedTypes |> outputOf
    let paths = typePaths output.Image

    for closure in closures.Split(' ') do
        Assert.Contains(closure, paths)
