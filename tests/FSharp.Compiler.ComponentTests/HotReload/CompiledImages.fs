// Copyright (c) Microsoft Corporation.  All Rights Reserved.  See License.txt in the project root for license information.

/// Compiles F# source to the PE image and portable PDB that the hot reload tests read, and finds
/// definitions and delta rows in them.
module internal HotReload.CompiledImages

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
open FSharp.Compiler.IlxDeltaEmitter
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

/// The EncLog of the emitted metadata bytes as (table, row, operation), and the EncMap as (table, row).
let encTables (delta: IlxDelta) =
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

/// The mdv dump of the original image and its deltas. Skips the test when mdv is not on PATH.
let mdvDump (assemblyName: string) (original: Image) (deltas: IlxDelta list) =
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

#if NETCOREAPP
/// Clears the reflection caches of the types that an update changed, as the hot reload agent does
/// after an update with the handlers that System.Private.CoreLib names.
let clearReflectionCaches (assembly: Assembly) (updatedTypeTokens: int list) =
    let updatedTypes =
        updatedTypeTokens |> List.map assembly.ManifestModule.ResolveType |> List.toArray

    for handler in typeof<obj>.Assembly.GetCustomAttributes<MetadataUpdateHandlerAttribute>() do
        let flags = BindingFlags.Public ||| BindingFlags.NonPublic ||| BindingFlags.Static

        match handler.HandlerType.GetMethod("ClearCache", flags, null, [| typeof<Type[]> |], null) with
        | null -> ()
        | clearCache -> clearCache.Invoke(null, [| box updatedTypes |]) |> ignore

/// Applies the delta, then clears the reflection caches of the updated types.
let applyWithHandlers (assembly: Assembly) (delta: IlxDelta) =
    MetadataUpdater.ApplyUpdate(assembly, ReadOnlySpan delta.Metadata, ReadOnlySpan delta.IL, ReadOnlySpan(Option.defaultValue [||] delta.Pdb))
    clearReflectionCaches assembly delta.UpdatedTypeTokens
#endif
