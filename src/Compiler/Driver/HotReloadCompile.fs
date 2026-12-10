// Copyright (c) Microsoft Corporation. All Rights Reserved.

/// The parts of a compile under --test:HotReloadDeltas that differ from an ordinary compile.
module internal FSharp.Compiler.HotReloadCompile

open System
open System.Collections.Generic

open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.CompilerGeneratedNameMapState
open FSharp.Compiler.HotReloadClosureNames
open FSharp.Compiler.SynthesizedTypeMaps
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeOps

/// The naming state of a hot reload compile, from code generation to output.
[<NoEquality; NoComparison>]
type HotReloadCodegen =
    {
        Members: NamedMember list
        Names: ClosureNameAllocationState.ClosureNameStateHolder
    }

/// The qualified IL names of the types that the source declares, with the classes of union cases.
let private declaredTypeNames (implFiles: CheckedImplFileAfterOptimization list) =
    let names = HashSet<string>(StringComparer.Ordinal)

    for implFile in implFiles do
        for entity in allEntitiesOfModDef implFile.ImplFile.Contents do
            // A namespace, an abbreviation or an erased type emits no class. An erased provided type
            // or a provided namespace has no compiled representation to read.
            if not (entity.IsNamespace || entity.IsTypeAbbrev || entity.IsErased) then
                match entity.CompiledRepresentation with
                | CompiledTypeRepr.ILAsmNamed(typeRef, _, _) ->
                    names.Add typeRef.BasicQualifiedName |> ignore

                    if entity.IsUnionTycon then
                        // The class of a case without fields has a "_" before the name of the case.
                        for unionCase in entity.UnionCasesArray do
                            for caseClassName in [ unionCase.CompiledName; "_" + unionCase.CompiledName ] do
                                names.Add (mkILTyRefInTyRef (typeRef, caseClassName)).BasicQualifiedName
                                |> ignore
                | CompiledTypeRepr.ILAsmOpen _ -> ()

    names

/// Installs the names that code generation gives generated types: occurrence names for the
/// closures of named members, and names without source lines for every other generated type.
let prepareCodegen (g: TcGlobals) (placement: LambdaOccurrences.ClosurePlacement) (CheckedAssemblyAfterOptimization implFiles) =
    let compilerGlobalState = g.CompilerGlobalState.Value :> obj

    let members =
        implFiles
        |> List.collect (_.ImplFile >> LambdaOccurrences.collectMemberLambdaOccurrences g placement false)
        |> namedMembers

    setCompilerGeneratedNameMap compilerGlobalState (FSharpSynthesizedTypeMaps())

    {
        Members = members
        Names =
            ClosureNameAllocationState.installClosureNameState
                compilerGlobalState
                (assignedClosureNames members)
                (declaredTypeNames implFiles)
    }

/// The EnC lambda maps of the closures that took occurrence names and the EnC state maps of the
/// state machines, by method name, for the portable PDB.
let methodDebugInfoRows (codegen: HotReloadCodegen) (ilModule: ILModuleDef) =
    let isUniqueMethodName = uniqueMethodNames ilModule

    let lambdaMaps =
        emittedClosures codegen.Members (codegen.Names.EmittedNames()) isUniqueMethodName
        |> lambdaMapRows

    (lambdaMaps, stateMapRows (codegen.Names.StateMachines()) isUniqueMethodName)
    ||> Map.fold (fun rows methodName stateMap ->
        Map.add methodName [ yield! Map.tryFind methodName rows |> Option.defaultValue []; stateMap ] rows)
