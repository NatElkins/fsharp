/// Runtime signature identities of checked members. A changed member resolves to the one method
/// of the running module whose parameter and return types match.
module internal FSharp.Compiler.HotReload.MemberSignatures

open Internal.Utilities.Library
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeBasics
open FSharp.Compiler.TypedTreeOps

[<RequireQualifiedAccess>]
[<StructuralEquality; StructuralComparison>]
type RuntimeTypeIdentity =
    | NamedType of fullName: string * genericArguments: RuntimeTypeIdentity list
    | ArrayType of rank: int * elementType: RuntimeTypeIdentity
    | ByRefType of elementType: RuntimeTypeIdentity
    | PointerType of elementType: RuntimeTypeIdentity
    | FunctionPointerType of returnType: RuntimeTypeIdentity * argumentTypes: RuntimeTypeIdentity list
    | TypeVariable of ordinal: int
    | VoidType

type MemberSignature =
    {
        ParameterTypes: RuntimeTypeIdentity list
        ReturnType: RuntimeTypeIdentity
    }

let private runtimeNamedTypeIdentity (typeName: string) (args: RuntimeTypeIdentity list) =
    RuntimeTypeIdentity.NamedType(typeName, args)

/// Encodes typed-tree parameter types into a typed runtime identity model that mirrors
/// IL signature structure closely enough for structural token matching in DeltaBuilder.
let rec private tryTypeIdentityFromTType (g: TcGlobals) (typarOrdinals: Map<Stamp, int>) (ty: TType) : RuntimeTypeIdentity option =
    let ty = stripTyEqnsAndMeasureEqns g ty

    let tryEncodeGenericArgs (args: TType list) =
        let encoded = args |> List.map (tryTypeIdentityFromTType g typarOrdinals)

        if encoded |> List.exists Option.isNone then
            None
        else
            Some(encoded |> List.choose id)

    match ty with
    | TType_forall(_, bodyTy) -> tryTypeIdentityFromTType g typarOrdinals bodyTy
    | _ when isVoidTy g ty -> Some RuntimeTypeIdentity.VoidType
    | _ when isArrayTy g ty ->
        let rank = rankOfArrayTy g ty
        let elementType = destArrayTy g ty

        tryTypeIdentityFromTType g typarOrdinals elementType
        |> Option.map (fun elementIdentity -> RuntimeTypeIdentity.ArrayType(rank, elementIdentity))
    | _ when isByrefTy g ty ->
        let elementType = destByrefTy g ty

        tryTypeIdentityFromTType g typarOrdinals elementType
        |> Option.map RuntimeTypeIdentity.ByRefType
    | _ when isNativePtrTy g ty ->
        let elementType = destNativePtrTy g ty

        tryTypeIdentityFromTType g typarOrdinals elementType
        |> Option.map RuntimeTypeIdentity.PointerType
    | TType_app(tcref, tinst, _) ->
        // Independent compilations have distinct intrinsic type references. Their IL representation stays stable.
        match tcref.CompiledRepresentation, tinst with
        | CompiledTypeRepr.ILAsmOpen(ILType.Array(shape, ILType.TypeVar 0us)), [ elementType ] ->
            tryTypeIdentityFromTType g typarOrdinals elementType
            |> Option.map (fun elementIdentity -> RuntimeTypeIdentity.ArrayType(shape.Rank, elementIdentity))
        | CompiledTypeRepr.ILAsmOpen(ILType.Byref(ILType.TypeVar 0us)), elementType :: _ ->
            tryTypeIdentityFromTType g typarOrdinals elementType
            |> Option.map RuntimeTypeIdentity.ByRefType
        | CompiledTypeRepr.ILAsmOpen(ILType.Value typeSpec), [ elementType ] when
            typeSpec.TypeRef.FullName = "System.IntPtr"
            && tcref.LogicalName = g.nativeptr_tcr.LogicalName
            ->
            // nativeptr stores a native-int representation, while emitted method signatures retain the element type.
            tryTypeIdentityFromTType g typarOrdinals elementType
            |> Option.map RuntimeTypeIdentity.PointerType
        | _ ->
            let fullName =
                try
                    tcref.CompiledRepresentationForNamedType.FullName
                with RecoverableException _ ->
                    tcref.CompiledName

            tryEncodeGenericArgs tinst |> Option.map (runtimeNamedTypeIdentity fullName)
    | TType_anon(anonInfo, tys) ->
        tryEncodeGenericArgs tys
        |> Option.map (runtimeNamedTypeIdentity anonInfo.ILTypeRef.FullName)
    | TType_tuple(tupInfo, tys) ->
        let tupleName =
            if evalTupInfoIsStruct tupInfo then
                $"System.ValueTuple`{List.length tys}"
            else
                $"System.Tuple`{List.length tys}"

        tryEncodeGenericArgs tys |> Option.map (runtimeNamedTypeIdentity tupleName)
    | TType_fun(domainTy, rangeTy, _) ->
        match tryTypeIdentityFromTType g typarOrdinals domainTy, tryTypeIdentityFromTType g typarOrdinals rangeTy with
        | Some domainIdentity, Some rangeIdentity ->
            Some(runtimeNamedTypeIdentity "Microsoft.FSharp.Core.FSharpFunc`2" [ domainIdentity; rangeIdentity ])
        | _ -> None
    | TType_ucase(ucref, tinst) ->
        let fullName =
            try
                ucref.TyconRef.CompiledRepresentationForNamedType.FullName
            with RecoverableException _ ->
                ucref.TyconRef.CompiledName

        tryEncodeGenericArgs tinst |> Option.map (runtimeNamedTypeIdentity fullName)
    | TType_var(typar, _) ->
        Map.tryFind typar.Stamp typarOrdinals
        |> Option.map RuntimeTypeIdentity.TypeVariable
    | TType_measure _ -> None

let private tryGetMethodTyparOrdinalsAndGenericArity (g: TcGlobals) (var: Val) =
    match var.ValReprInfo with
    | None -> None
    | Some valReprInfo ->
        let numEnclosingTypars = CountEnclosingTyparsOfActualParentOfVal var

        let tps, _, _, _, _ =
            GetValReprTypeInCompiledForm g valReprInfo numEnclosingTypars var.Type var.Range

        let nonErasedTypars = tps |> List.filter (fun typar -> not typar.IsErased)

        // Keep typar ordinals aligned with IL generation (TypeReprEnv.Add drops erased typars).
        let typarOrdinals =
            nonErasedTypars
            |> List.mapi (fun ordinal typar -> typar.Stamp, ordinal)
            |> Map.ofList

        // Split method typars using the compiled-form enclosing count (same partition used by IlxGen).
        let methodTypars, enclosingTypars =
            if numEnclosingTypars <= tps.Length then
                tps |> List.skip numEnclosingTypars, tps |> List.truncate numEnclosingTypars
            else
                [], tps

        let methodGenericArity =
            methodTypars |> List.filter (fun typar -> not typar.IsErased) |> List.length

        // Non-erased enclosing typars: > 0 when the member is declared in a generic type
        // (in IL terms its signatures may reference VAR elements). Measure-only generic
        // enclosing types erase to non-generic IL and do not count.
        let enclosingGenericArity =
            enclosingTypars |> List.filter (fun typar -> not typar.IsErased) |> List.length

        Some(typarOrdinals, methodGenericArity, enclosingGenericArity)

let private tryGetParameterTypeIdentities (g: TcGlobals) (typarOrdinals: Map<Stamp, int>) (var: Val) =
    let parameterTypes =
        match var.MemberInfo, var.ValReprInfo with
        | Some _, Some valReprInfo when var.IsExtensionMember ->
            let numEnclosingTypars = CountEnclosingTyparsOfActualParentOfVal var

            let _, _, argInfos, _, _ =
                GetValReprTypeInCompiledForm g valReprInfo numEnclosingTypars var.Type var.Range

            argInfos |> List.concat |> List.map fst
        | Some _, _ -> ArgInfosOfMember g (mkLocalValRef var) |> List.concat |> List.map fst
        | None, Some valReprInfo ->
            let _, argInfos, _, _ = GetValReprTypeInFSharpForm g valReprInfo var.Type var.Range
            argInfos |> List.concat |> List.map fst
        | None, None -> []

    let encoded = parameterTypes |> List.map (tryTypeIdentityFromTType g typarOrdinals)

    if encoded |> List.forall Option.isSome then
        Some(encoded |> List.choose id)
    else
        None

let private tryGetReturnTypeIdentity (g: TcGlobals) (typarOrdinals: Map<Stamp, int>) (var: Val) =
    // Constructors are typed as returning the constructed type in the typed tree, but the
    // emitted .ctor/.cctor MethodDef returns void — use the IL truth so constructor body
    // updates resolve against baseline method tokens (instance-field ctor pairing).
    if var.IsConstructor || var.IsClassConstructor then
        Some RuntimeTypeIdentity.VoidType
    else
        match var.ValReprInfo with
        | Some valReprInfo ->
            let numEnclosingTypars = CountEnclosingTyparsOfActualParentOfVal var

            let _, _, _, returnTy, _ =
                GetValReprTypeInCompiledForm g valReprInfo numEnclosingTypars var.Type var.Range

            match returnTy with
            | None -> Some RuntimeTypeIdentity.VoidType
            | Some ty ->
                // A unit-returning F# method compiles to a void-returning IL method, so its
                // runtime return identity is void. GetValReprTypeInCompiledForm already folds a
                // unit return to None (-> void above), but it does so via `isUnitTy g`, which
                // compares the type's tycon to g.unit_tcr_canon by reference. diffImplementationFile
                // snapshots BOTH the baseline and the updated tree with a single TcGlobals, so for
                // whichever tree is not g-native the unit tycon is not reference-equal to
                // g.unit_tcr_canon, isUnitTy returns false, and the unit return leaks through here as
                // `Some unit`. Resolve the identity (tryTypeIdentityFromTType keys on the
                // compilation-independent compiled FQN) and fold that residual unit back to void so an
                // unchanged unit-returning member yields the same return identity on both sides.
                match tryTypeIdentityFromTType g typarOrdinals ty with
                | Some(RuntimeTypeIdentity.NamedType(unitName, [])) when unitName = "Microsoft.FSharp.Core.Unit" ->
                    Some RuntimeTypeIdentity.VoidType
                | other -> other
        | None -> None

let rec ilTypeIdentity (ilType: ILType) : RuntimeTypeIdentity =
    match ilType with
    | ILType.Void -> RuntimeTypeIdentity.VoidType
    | ILType.Array(ILArrayShape shape, elementType) -> RuntimeTypeIdentity.ArrayType(shape.Length, ilTypeIdentity elementType)
    | ILType.Value typeSpec
    | ILType.Boxed typeSpec -> RuntimeTypeIdentity.NamedType(typeSpec.TypeRef.FullName, typeSpec.GenericArgs |> List.map ilTypeIdentity)
    | ILType.Ptr elementType -> RuntimeTypeIdentity.PointerType(ilTypeIdentity elementType)
    | ILType.Byref elementType -> RuntimeTypeIdentity.ByRefType(ilTypeIdentity elementType)
    | ILType.FunctionPointer signature ->
        RuntimeTypeIdentity.FunctionPointerType(ilTypeIdentity signature.ReturnType, signature.ArgTypes |> List.map ilTypeIdentity)
    | ILType.TypeVar index -> RuntimeTypeIdentity.TypeVariable(int index)
    | ILType.Modified(_, _, innerType) -> ilTypeIdentity innerType

/// The signature of a member as the emitted method declares it, or ValueNone when a type has no
/// runtime identity (a unit of measure, a type variable outside the member).
let tryMemberSignature (g: TcGlobals) (var: Val) =
    let typarOrdinals =
        tryGetMethodTyparOrdinalsAndGenericArity g var
        |> Option.map (fun (ordinals, _, _) -> ordinals)
        |> Option.defaultValue Map.empty

    match tryGetParameterTypeIdentities g typarOrdinals var, tryGetReturnTypeIdentity g typarOrdinals var with
    | Some parameterTypes, Some returnType ->
        ValueSome
            {
                ParameterTypes = parameterTypes
                ReturnType = returnType
            }
    | _ -> ValueNone

/// The values that the implementation files define, by stamp.
let valsByStamp (CheckedAssemblyAfterOptimization files) =
    files
    |> Seq.collect (fun file ->
        let (CheckedImplFile(contents = contents)) = file.ImplFile
        allValsOfModDef contents)
    |> Seq.map (fun var -> var.Stamp, var)
    |> Map.ofSeq

/// The compiled name of the type that declares a member, the name the classifier gives the
/// containing entity of an updated member. None for a module value, whose path names its module.
let tryContainingTypeName (var: Val) =
    match var.MemberInfo with
    | Some memberInfo ->
        let owner =
            if var.IsExtensionMember then
                (mkLocalValRef var).DeclaringEntity
            else
                memberInfo.ApparentEnclosingEntity

        try
            Some owner.CompiledRepresentationForNamedType.FullName
        with RecoverableException _ ->
            None
    | None -> None

/// The stamp of the type or module that declares a value.
let declaringEntityStamp (var: Val) =
    match var.TryDeclaringEntity with
    | Parent entity -> Some entity.Stamp
    | ParentNone -> None

let rec private entitiesOfModDef (contents: ModuleOrNamespaceContents) =
    seq {
        match contents with
        | TMDefRec(tycons = tycons; bindings = bindings) ->
            yield! tycons

            for binding in bindings do
                match binding with
                | ModuleOrNamespaceBinding.Module(entity, nested) ->
                    yield entity
                    yield! entitiesOfModDef nested
                | ModuleOrNamespaceBinding.Binding _ -> ()
        | TMDefs defs ->
            for def in defs do
                yield! entitiesOfModDef def
        | TMDefOpens _
        | TMDefLet _
        | TMDefDo _ -> ()
    }

/// The types and modules that the implementation files define, by stamp, as the classifier walks them.
let entitiesByStamp (CheckedAssemblyAfterOptimization files) =
    files
    |> Seq.collect (fun file ->
        let (CheckedImplFile(contents = contents)) = file.ImplFile
        entitiesOfModDef contents)
    |> Seq.map (fun entity -> entity.Stamp, entity)
    |> Map.ofSeq

/// The compiled name of the type that an entity compiles to. None for an abbreviation, which
/// compiles to no type.
let tryEntityTypeName (entity: Entity) =
    if entity.IsTypeAbbrev then
        None
    else
        try
            Some entity.CompiledRepresentationForNamedType.FullName
        with RecoverableException _ ->
            None

/// The runtime type of an instance field of a class, with the type parameters of the class as the
/// field signature numbers them. None when the class has no such field or the type has no runtime
/// identity.
let tryFieldTypeIdentity (g: TcGlobals) (entity: Entity) (fieldName: string) =
    match entity.GetFieldByName fieldName with
    | None -> None
    | Some field ->
        let typarOrdinals =
            entity.Typars
            |> List.filter (fun typar -> not typar.IsErased)
            |> List.mapi (fun ordinal typar -> typar.Stamp, ordinal)
            |> Map.ofList

        tryTypeIdentityFromTType g typarOrdinals field.FormalType
