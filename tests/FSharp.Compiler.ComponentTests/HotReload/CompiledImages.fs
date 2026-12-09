// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Compiles F# source to the PE image and portable PDB that the hot reload tests read, and finds
/// definitions and delta rows in them.
module internal HotReload.CompiledImages

open System
open System.Collections.Immutable
open System.IO
open System.Reflection.Metadata
open System.Reflection.PortableExecutable

open FSharp.Compiler
open FSharp.Test
open FSharp.Test.Compiler

type Image = { Assembly: byte[]; Pdb: byte[] }

let private compileImageFor
    (target: CompilationUnit -> CompilationUnit)
    (references: CompilationUnit list)
    (assemblyName: string)
    (source: string)
    =
    let output =
        FSharp source
        |> target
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

let compileImageWith references assemblyName source =
    compileImageFor id references assemblyName source

let compileImage = compileImageWith []

/// Compiles against the netstandard2.0 reference assemblies, which lack DynamicDependencyAttribute,
/// so the compiler embeds it in a module that needs it.
let compileNetStandard20Image assemblyName source =
    compileImageFor asNetStandard20 [] assemblyName source

let baselineOf (image: Image) =
    HotReloadBaseline.readFromAssemblyAndPdbBytes image.Assembly (Some image.Pdb)

let withImageReader (assembly: byte[]) (read: MetadataReader -> 'T) =
    use pe = new PEReader(ImmutableArray.Create<byte>(assembly))
    read (pe.GetMetadataReader())

let withDeltaReader (metadata: byte[]) (read: MetadataReader -> 'T) =
    use provider =
        MetadataReaderProvider.FromMetadataImage(ImmutableArray.Create<byte>(metadata))

    read (provider.GetMetadataReader())

let findMethod (reader: MetadataReader) (name: string) =
    reader.MethodDefinitions
    |> Seq.filter (fun handle -> reader.GetString(reader.GetMethodDefinition(handle).Name) = name)
    |> Seq.exactlyOne

let methodKey (image: Image) (name: string) =
    withImageReader image.Assembly (fun reader -> HotReloadMetadataIdentity.methodDefinitionKey reader (findMethod reader name))

let fieldKey (image: Image) (name: string) =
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
