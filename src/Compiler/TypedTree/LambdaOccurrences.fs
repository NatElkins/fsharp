// Copyright (c) Microsoft Corporation. All Rights Reserved.

/// Summarizes each member body as the ordered sequence of its lambda occurrences. A hot reload
/// compile names closures and writes EnC debug information from these occurrences, and a session
/// aligns them across edits to prove which closure an edited lambda continues.
module internal FSharp.Compiler.LambdaOccurrences

open System
open System.Collections.Generic

open Internal.Utilities.Collections
open Internal.Utilities.Library

open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.DiagnosticsLogger
open FSharp.Compiler.Features
open FSharp.Compiler.Syntax
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.Text
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeBasics
open FSharp.Compiler.TypedTreeOps

/// A type as the runtime sees it, so that independent compilations compare equal.
[<RequireQualifiedAccess; StructuralEquality; StructuralComparison>]
type RuntimeTypeIdentity =
    | NamedType of fullName: string * genericArguments: RuntimeTypeIdentity list
    | ArrayType of rank: int * elementType: RuntimeTypeIdentity
    | ByRefType of elementType: RuntimeTypeIdentity
    | PointerType of elementType: RuntimeTypeIdentity
    | TypeVariable of ordinal: int
    | VoidType

/// The position of a lambda occurrence in its member body. Source ranges are not part of it, so
/// line edits elsewhere never change it.
type LambdaOccurrenceId =
    {
        /// Pre-order index among the member's occurrences. A curried lambda chain is one occurrence.
        Ordinal: int
        /// Ordinals of the enclosing occurrences, nearest first.
        ParentChain: int list
    }

/// A value that a lambda captures from an enclosing scope.
type CaptureIdentity =
    {
        LogicalName: string
        Type: RuntimeTypeIdentity
    }

/// A lambda occurrence. IlxGen lowers each one to its own closure class.
type LambdaOccurrence =
    {
        Id: LambdaOccurrenceId
        CurriedArity: int
        ParameterTypes: RuntimeTypeIdentity list list
        Captures: CaptureIdentity list
        ReturnType: RuntimeTypeIdentity
        /// A hash of the lambda's expression identity. Present when the extraction asked for
        /// identities and the body is shallow enough to compare.
        BodyHash: int64 voption
        /// A hash of what receives the lambda: the callee and other arguments of a call, or the name
        /// of a let binding. Present when the extraction asked for identities and the receiver is
        /// not positional. A pattern can rebind a tuple or union element to any name. A lambda that
        /// no receiver names takes the name of the innermost let binding that holds it, when the
        /// expression of that binding holds no other lambda: no other lambda can trade places with it.
        /// A site includes the names of the let bindings whose expressions hold the receiver, so a
        /// local name that moves to another outer binding names another receiver.
        Site: int64 voption
        /// The stamp of the outermost lambda of the curried chain, which IlxGen's closure naming
        /// sees for the same tree. Meaningless outside the compilation that produced it.
        RootExprStamp: int64
        /// For diagnostics only.
        Range: range
    }

[<RequireQualifiedAccess>]
type LambdaOccurrenceExtraction =
    | Extracted of LambdaOccurrence list
    /// The body has a construct that forms closure classes outside this model.
    | Unsupported of reason: string

/// The lambda occurrences of one member binding, keyed by the IL name of its method.
type MemberLambdaOccurrences =
    {
        /// The IL full name of the type in which IlxGen nests the member's closure classes. ValueNone
        /// for an extension member, and when the type has no compiled representation.
        EnclosingType: string voption
        /// The name bases whose occurrence names a type that the source declares in EnclosingType
        /// can have: the types, exceptions and modules of a module, and the case classes of a union.
        ShadowedNameBases: Set<string>
        CompiledName: string
        Extraction: LambdaOccurrenceExtraction
    }

/// What IlxGen reads besides the tree to choose the type that holds the closures of a member.
[<NoEquality; NoComparison>]
type ClosurePlacement =
    {
        /// The IL full name of the class that holds the initialization code of a file.
        StartupClassName: QualifiedNameOfFile -> string
        /// Whether an expression reads or writes a protected field of an imported type.
        ReferencesProtectedILField: Expr -> bool
    }

/// The occurrence's ordinal chain from the outermost enclosing occurrence to itself.
let occurrenceChain (occurrence: LambdaOccurrence) =
    List.rev (occurrence.Id.Ordinal :: occurrence.Id.ParentChain)

let rec private tryTypeIdentity (g: TcGlobals) (typarOrdinals: Map<Stamp, int>) (ty: TType) : RuntimeTypeIdentity option =
    let ty = stripTyEqnsAndMeasureEqns g ty

    let tryArgs (args: TType list) =
        let encoded = args |> List.map (tryTypeIdentity g typarOrdinals)

        if encoded |> List.exists Option.isNone then
            None
        else
            Some(List.choose id encoded)

    let named name args =
        tryArgs args
        |> Option.map (fun args -> RuntimeTypeIdentity.NamedType(name, args))

    let compiledName (tcref: TyconRef) =
        try
            tcref.CompiledRepresentationForNamedType.FullName
        with RecoverableException _ ->
            tcref.CompiledName

    match ty with
    | TType_forall(_, bodyTy) -> tryTypeIdentity g typarOrdinals bodyTy
    | _ when isVoidTy g ty -> Some RuntimeTypeIdentity.VoidType
    | _ when isArrayTy g ty ->
        tryTypeIdentity g typarOrdinals (destArrayTy g ty)
        |> Option.map (fun element -> RuntimeTypeIdentity.ArrayType(rankOfArrayTy g ty, element))
    | _ when isByrefTy g ty ->
        tryTypeIdentity g typarOrdinals (destByrefTy g ty)
        |> Option.map RuntimeTypeIdentity.ByRefType
    | _ when isNativePtrTy g ty ->
        tryTypeIdentity g typarOrdinals (destNativePtrTy g ty)
        |> Option.map RuntimeTypeIdentity.PointerType
    | TType_app(tcref, tinst, _) ->
        // Each compilation has its own intrinsic type references, so compare their IL representation.
        match tcref.CompiledRepresentation, tinst with
        | CompiledTypeRepr.ILAsmOpen(ILType.Array(shape, ILType.TypeVar 0us)), [ element ] ->
            tryTypeIdentity g typarOrdinals element
            |> Option.map (fun element -> RuntimeTypeIdentity.ArrayType(shape.Rank, element))
        | CompiledTypeRepr.ILAsmOpen(ILType.Byref(ILType.TypeVar 0us)), element :: _ ->
            tryTypeIdentity g typarOrdinals element
            |> Option.map RuntimeTypeIdentity.ByRefType
        | CompiledTypeRepr.ILAsmOpen(ILType.Value typeSpec), [ element ] when
            typeSpec.TypeRef.FullName = "System.IntPtr"
            && tcref.LogicalName = g.nativeptr_tcr.LogicalName
            ->
            tryTypeIdentity g typarOrdinals element
            |> Option.map RuntimeTypeIdentity.PointerType
        | _ -> named (compiledName tcref) tinst
    | TType_anon(anonInfo, tys) -> named anonInfo.ILTypeRef.FullName tys
    | TType_tuple(tupInfo, tys) ->
        let arity = List.length tys

        named
            (if evalTupInfoIsStruct tupInfo then
                 $"System.ValueTuple`{arity}"
             else
                 $"System.Tuple`{arity}")
            tys
    | TType_fun(domainTy, rangeTy, _) -> named "Microsoft.FSharp.Core.FSharpFunc`2" [ domainTy; rangeTy ]
    | TType_ucase(ucref, tinst) -> named (compiledName ucref.TyconRef) tinst
    | TType_var(typar, _) ->
        Map.tryFind typar.Stamp typarOrdinals
        |> Option.map RuntimeTypeIdentity.TypeVariable
    | TType_measure _ -> None

/// Numbers the non-erased type parameters of a member's compiled form as IlxGen does.
let private compiledTyparOrdinals (g: TcGlobals) (var: Val) =
    match var.ValReprInfo with
    | None -> Map.empty
    | Some valReprInfo ->
        let tps, _, _, _, _ =
            GetValReprTypeInCompiledForm g valReprInfo (CountEnclosingTyparsOfActualParentOfVal var) var.Type var.Range

        tps
        |> List.filter (fun typar -> not typar.IsErased)
        |> List.mapi (fun ordinal typar -> typar.Stamp, ordinal)
        |> Map.ofList

let rec private stripDebugPointsAndLinks (expr: Expr) =
    match expr with
    | Expr.DebugPoint(_, inner) -> stripDebugPointsAndLinks inner
    | Expr.Link eref -> stripDebugPointsAndLinks eref.Value
    | _ -> expr

/// IlxGen strips the member's own type and argument lambdas before it forms closures.
let private stripMemberTopLambdas (valReprInfo: ValReprInfo option) (expr: Expr) =
    let rec stripTyLambdas expr =
        match stripDebugPointsAndLinks expr with
        | Expr.TyLambda(_, _, body, _, _) -> stripTyLambdas body
        | stripped -> stripped

    let rec stripLambdas remaining expr =
        if remaining = 0 then
            expr
        else
            match stripDebugPointsAndLinks expr with
            | Expr.Lambda(_, _, _, _, body, _, _) -> stripLambdas (remaining - 1) body
            | stripped -> stripped

    match valReprInfo with
    | Some info -> stripLambdas info.NumCurriedArgs (stripTyLambdas expr)
    | None -> expr

/// FNV-1a over the identity text. 64 bits keep accidental equality of two closure bodies negligible.
let private hashIdentity (text: string) =
    let mutable hash = 14695981039346656037UL

    for ch in text do
        hash <- (hash ^^^ uint64 ch) * 1099511628211UL

    int64 hash

let private extractLambdaOccurrences (g: TcGlobals) (withIdentities: bool) (var: Val) (expr: Expr) =
    let typarOrdinals = compiledTyparOrdinals g var
    let occurrences = ResizeArray<LambdaOccurrence>()
    let mutable unsupported = None
    let mutable nextOrdinal = 0

    let markUnsupported reason =
        if unsupported.IsNone then
            unsupported <- Some reason

    let tryTypeIdentity ty =
        match tryTypeIdentity g typarOrdinals ty with
        | Some identity -> Some identity
        | None ->
            markUnsupported "a type without a runtime identity"
            None

    // A computation expression nests each continuation in the previous one, so the free variable
    // walk needs the stack guard.
    let freeVarOptions = CollectTyparsAndLocalsWithStackGuard()

    // Module and member values are reached through static paths, never through closure fields.
    let captures (lambdaExpr: Expr) =
        (freeInExpr freeVarOptions lambdaExpr).FreeLocals
        |> Zset.elements
        |> List.choose (fun (v: Val) ->
            if v.IsCompiledAsTopLevel || v.IsMemberOrModuleBinding then
                None
            else
                let logicalName =
                    if v.IsMemberThisVal || v.IsCtorThisVal then "this"
                    elif v.IsBaseVal then "base"
                    else v.LogicalName

                tryTypeIdentity v.Type
                |> Option.map (fun ty -> { LogicalName = logicalName; Type = ty }))
        |> List.distinct
        |> List.sortBy (fun capture -> capture.LogicalName, capture.Type)

    let bodyHash lambdaExpr =
        if withIdentities then
            TypedTreeDiff.tryExprIdentity g lambdaExpr |> ValueOption.map hashIdentity
        else
            ValueNone

    let noSite: int64 voption = ValueNone

    // Each named let binding that a walk with identities enters gets an index: its name, the index of
    // the binding whose expression holds it (-1 for none), the lambda depth where the walk entered it,
    // and the number of lambdas in its expression outside nested lambdas. A node carries the index of
    // the innermost binding whose expression holds it.
    let bindingNames = ResizeArray<string>()
    let bindingParents = ResizeArray<int>()
    let bindingDepths = ResizeArray<int>()
    let bindingLambdaCounts = ResizeArray<int>()
    let occurrenceBindings = ResizeArray<int>()

    let enterBinding (var: Val) (parentChain: int list) (binding: int) =
        if withIdentities && not var.IsCompilerGenerated then
            bindingNames.Add var.LogicalName
            bindingParents.Add binding
            bindingDepths.Add parentChain.Length
            bindingLambdaCounts.Add 0
            bindingNames.Count - 1
        else
            binding

    // The names of a binding and of the bindings that hold it, outermost first.
    let bindingPath (binding: int) =
        let mutable path = []
        let mutable index = binding

        while index >= 0 do
            path <- bindingNames[index] :: path
            index <- bindingParents[index]

        path

    // A local name receives a lambda only within the bindings that hold it: the same name in another
    // outer binding is another receiver.
    let site (binding: int) (parts: string list) =
        if withIdentities then
            let parts =
                if binding < 0 then
                    parts
                else
                    [ yield! parts; "in"; yield! bindingPath binding ]

            ValueSome(hashIdentity (String.concat "\n" parts))
        else
            noSite

    let isLambda expr =
        match stripDebugPointsAndLinks expr with
        | Expr.Lambda _ -> true
        | _ -> false

    // The callee and the other arguments name the receiver of a lambda argument. A lambda in
    // another argument counts only as a lambda, so editing it leaves the site unchanged.
    let argumentSites (binding: int) (callee: string voption) (args: Expr list) =
        if withIdentities && args |> List.exists isLambda then
            let identities =
                args
                |> List.map (fun arg ->
                    if isLambda arg then
                        ValueSome "<lambda>"
                    else
                        TypedTreeDiff.tryExprIdentity g arg)

            match callee with
            | ValueSome callee when identities |> List.forall _.IsSome ->
                let parts = callee :: (identities |> List.map _.Value)

                ValueSome(
                    args
                    |> List.mapi (fun index _ -> site binding ("call" :: string index :: parts))
                )
            | _ -> ValueNone
        else
            ValueNone

    let rec gatherCurriedGroups acc expr =
        match stripDebugPointsAndLinks expr with
        | Expr.Lambda(_, _, _, valParams, bodyExpr, _, bodyTy) -> gatherCurriedGroups ((valParams, bodyTy) :: acc) bodyExpr
        | _ -> List.rev acc, expr

    // The walk keeps pending nodes on a heap stack: statement sequences, list literals and
    // computation expressions nest the rest of a body in its last child. Children are pushed in
    // reverse so the walk visits them in source order.
    let pending = Stack<struct (int list * int64 voption * int * Expr)>()

    let push parentChain site binding expr =
        pending.Push(struct (parentChain, site, binding, expr))

    let pushAll parentChain site binding (exprs: Expr list) =
        for expr in List.rev exprs do
            push parentChain site binding expr

    let pushArguments parentChain (sites: int64 voption list voption) binding (args: Expr list) =
        match sites with
        | ValueSome sites ->
            for arg, argSite in List.rev (List.zip args sites) do
                push parentChain argSite binding arg
        | ValueNone -> pushAll parentChain noSite binding args

    // Loop and try operands are wrapped in delay lambdas that IlxGen always eliminates.
    let throughOperandLambda expr =
        match stripDebugPointsAndLinks expr with
        | Expr.Lambda(_, _, _, _, bodyExpr, _, _) -> bodyExpr
        | other -> other

    let visitLambda parentChain lambdaSite binding (lambdaExpr: Expr) =
        let groups, innerBody = gatherCurriedGroups [] lambdaExpr
        let m = lambdaExpr.Range

        if m.StartLine = 1 && m.StartColumn = 0 && m.EndLine = 1 && m.EndColumn = 0 then
            push parentChain lambdaSite binding innerBody
        else
            let ordinal = nextOrdinal
            nextOrdinal <- nextOrdinal + 1

            match groups with
            | [] -> push parentChain lambdaSite binding innerBody
            | _ ->
                let parameterTypes =
                    groups
                    |> List.map (fun (valParams, _) -> valParams |> List.choose (fun (v: Val) -> tryTypeIdentity v.Type))

                let returnType = tryTypeIdentity (snd (List.last groups))

                match returnType with
                | Some returnType when unsupported.IsNone ->
                    if withIdentities then
                        let depth = parentChain.Length
                        let mutable index = binding

                        while index >= 0 && bindingDepths[index] = depth do
                            bindingLambdaCounts[index] <- bindingLambdaCounts[index] + 1
                            index <- bindingParents[index]

                        occurrenceBindings.Add binding

                    occurrences.Add
                        {
                            Id =
                                {
                                    Ordinal = ordinal
                                    ParentChain = parentChain
                                }
                            CurriedArity = groups.Length
                            ParameterTypes = parameterTypes
                            Captures = captures lambdaExpr
                            ReturnType = returnType
                            BodyHash = bodyHash lambdaExpr
                            Site = lambdaSite
                            RootExprStamp =
                                match stripDebugPointsAndLinks lambdaExpr with
                                | Expr.Lambda(uniq, _, _, _, _, _, _) -> uniq
                                | _ -> 0L
                            Range = m
                        }
                | _ -> ()

                // The bindings that hold the lambda hold the receivers in its body too. The depth tells
                // that its lambdas are not in their expressions.
                push (ordinal :: parentChain) noSite binding innerBody

    let bindingSite (binding: int) (var: Val) =
        if var.IsCompilerGenerated then
            noSite
        else
            site binding [ "let"; var.LogicalName ]

    // The result of a let, sequence or match is what the enclosing receiver gets, so it keeps the
    // site. Two match targets then share it, and a shared site anchors neither lambda.
    let visit (parentChain: int list) (exprSite: int64 voption) (binding: int) (expr: Expr) =
        match expr with
        | Expr.Lambda _ -> visitLambda parentChain exprSite binding expr
        | Expr.TyLambda _ -> markUnsupported "a local type function"
        | Expr.Obj _ -> markUnsupported "an object expression"
        | Expr.Quote _ -> markUnsupported "a quotation"
        | Expr.Const _
        | Expr.Val _
        | Expr.WitnessArg _ -> ()
        | Expr.App(funcExpr, _, _, args, _) ->
            let callee =
                if withIdentities then
                    TypedTreeDiff.tryExprIdentity g funcExpr
                else
                    ValueNone

            pushArguments parentChain (argumentSites binding callee args) binding args
            push parentChain noSite binding funcExpr
        | Expr.Sequential(expr1, expr2, _, _) ->
            push parentChain exprSite binding expr2
            push parentChain noSite binding expr1
        | Expr.Let(TBind(boundVar, bindingExpr, _), bodyExpr, _, _) ->
            push parentChain exprSite binding bodyExpr
            push parentChain (bindingSite binding boundVar) (enterBinding boundVar parentChain binding) bindingExpr
        | Expr.LetRec(bindingList, bodyExpr, _, _) ->
            push parentChain exprSite binding bodyExpr

            for recBinding in List.rev bindingList do
                push parentChain (bindingSite binding recBinding.Var) (enterBinding recBinding.Var parentChain binding) recBinding.Expr
        | Expr.Match(_, _, _, targets, _, _) ->
            for index in targets.Length - 1 .. -1 .. 0 do
                let (TTarget(_, targetExpr, _)) = targets[index]
                push parentChain exprSite binding targetExpr
        | Expr.Op((TOp.While _ | TOp.IntegerForLoop _ | TOp.TryWith _ | TOp.TryFinally _), _, args, _) ->
            pushAll parentChain noSite binding (args |> List.map throughOperandLambda)
        | Expr.Op(TOp.Coerce, _, args, _) -> pushAll parentChain exprSite binding args
        | Expr.Op(TOp.ILCall(ilMethRef = ilMethRef), _, args, _) ->
            let callee =
                ValueSome $"{ilMethRef.DeclaringTypeRef.FullName}::{ilMethRef.Name}/{ilMethRef.ArgCount}"

            pushArguments parentChain (argumentSites binding callee args) binding args
        | Expr.Op(TOp.LValueOp(LSet, vref), _, args, _) -> pushAll parentChain (site binding [ "set"; vref.LogicalName ]) binding args
        | Expr.Op(TOp.ValFieldSet rfref, _, args, _) ->
            pushArguments parentChain (argumentSites binding (ValueSome rfref.FieldName) args) binding args
        | Expr.Op(TOp.Recd(_, tcref), _, args, _) ->
            pushArguments parentChain (argumentSites binding (ValueSome tcref.CompiledName) args) binding args
        | Expr.Op(_, _, args, _) -> pushAll parentChain noSite binding args
        | Expr.DebugPoint(_, body) -> push parentChain exprSite binding body
        | Expr.Link eref -> push parentChain exprSite binding eref.Value
        | Expr.TyChoose(_, bodyExpr, _) -> push parentChain exprSite binding bodyExpr
        | Expr.StaticOptimization(_, onExpr, elseExpr, _) ->
            push parentChain exprSite binding elseExpr
            push parentChain exprSite binding onExpr

    push [] (site -1 [ "member" ]) -1 (stripMemberTopLambdas var.ValReprInfo expr)

    while pending.Count > 0 do
        let struct (parentChain, exprSite, binding, expr) = pending.Pop()
        visit parentChain exprSite binding expr

    // A count includes the lambdas of the bindings nested in the expression, so only the innermost
    // binding of a lambda can hold no other.
    if withIdentities then
        for index in 0 .. occurrences.Count - 1 do
            let occurrence = occurrences[index]
            let binding = occurrenceBindings[index]

            if
                occurrence.Site.IsNone
                && binding >= 0
                && bindingDepths[binding] = occurrence.Id.ParentChain.Length
                && bindingLambdaCounts[binding] = 1
            then
                occurrences[index] <-
                    { occurrence with
                        Site = site binding [ "sole" ]
                    }

    match unsupported with
    | Some reason -> LambdaOccurrenceExtraction.Unsupported reason
    | None -> LambdaOccurrenceExtraction.Extracted(List.ofSeq occurrences)

let private compiledTypeName (tcref: TyconRef) =
    try
        ValueSome tcref.CompiledRepresentationForNamedType.FullName
    with RecoverableException _ ->
        ValueNone

/// The type in which IlxGen nests the closures of a binding, and the name bases whose occurrence
/// names a type that the source declares in it can have.
[<Struct; NoEquality; NoComparison>]
type private ClosureLocation =
    {
        TypeName: string voption
        ShadowedNameBases: Set<string>
    }

/// The name bases whose occurrence names one of the type names can be: each part of a name before
/// the infix of occurrence names. Most sources declare no such name.
let private shadowedNameBases (typeNames: seq<string>) =
    let infix = GeneratedNames.HotReloadGenerationSuffixedNameInfix

    (Set.empty, typeNames)
    ||> Seq.fold (fun bases name ->
        let rec addFrom (bases: Set<string>) start =
            match name.IndexOf(infix, start, StringComparison.Ordinal) with
            | -1 -> bases
            | index -> addFrom (Set.add (name.Substring(0, index)) bases) (index + 1)

        addFrom bases 0)

/// Visits each binding with the location of the closures that the binding's code makes, unless the
/// binding is a member whose own type holds them. That is the type of the innermost module, or the
/// startup class of the file for a binding of a namespace. No type of the source nests in a startup
/// class.
let rec private iterBindings (visit: ClosureLocation -> Binding -> unit) location contents =
    match contents with
    | TMDefs definitions -> definitions |> List.iter (iterBindings visit location)
    | TMDefLet(binding, _) -> visit location binding
    | TMDefRec(_, _, _, bindings, _) ->
        for binding in bindings do
            match binding with
            | ModuleOrNamespaceBinding.Binding binding -> visit location binding
            | ModuleOrNamespaceBinding.Module(mspec, nested) when mspec.IsNamespace -> iterBindings visit location nested
            | ModuleOrNamespaceBinding.Module(mspec, nested) ->
                let moduleLocation =
                    {
                        TypeName = compiledTypeName (mkLocalEntityRef mspec)
                        ShadowedNameBases =
                            mspec.ModuleOrNamespaceType.AllEntities
                            |> Seq.map _.CompiledName
                            |> shadowedNameBases
                    }

                iterBindings visit moduleLocation nested
    | TMDefDo _
    | TMDefOpens _ -> ()

/// The shadowed name bases of a type. Its nested classes are those of a union, named by its cases,
/// with a "_" before the name of a case without fields. No other type of the source nests in a type.
let private caseClassNameBases (tcref: TyconRef) =
    if tcref.IsUnionTycon then
        let bases = tcref.UnionCasesArray |> Seq.map _.CompiledName |> shadowedNameBases
        Set.union bases (Set.map (fun nameBase -> "_" + nameBase) bases)
    else
        Set.empty

/// The lambda occurrences of every member binding of the file, in declaration order.
/// withIdentities adds the body and site hashes that a session compares; code generation does
/// not need them.
let collectMemberLambdaOccurrences
    (g: TcGlobals)
    (placement: ClosurePlacement)
    (withIdentities: bool)
    (CheckedImplFile(qualifiedNameOfFile = fileName; contents = contents))
    =
    let members = ResizeArray<MemberLambdaOccurrences>()

    let visit location (TBind(var, expr, _)) =
        let compiledName =
            try
                ValueSome((mkLocalValRef var).CompiledName None)
            with RecoverableException _ ->
                ValueNone

        // IlxGen's GenMethodForBinding nests the closures of a member in the member's own type
        // under --realsig+, and under --realsig- only when the body reads a protected field of an
        // imported type. Every other closure nests where the binding is.
        let enclosing =
            match var.TryDeclaringEntity with
            | _ when var.IsExtensionMember ->
                {
                    TypeName = ValueNone
                    ShadowedNameBases = Set.empty
                }
            | Parent tcref when
                var.IsMember
                && (g.realsig
                    || (g.langVersion.SupportsFeature LanguageFeature.AccessProtectedBaseFieldFromClosure
                        && placement.ReferencesProtectedILField expr))
                ->
                {
                    TypeName = compiledTypeName tcref
                    ShadowedNameBases = caseClassNameBases tcref
                }
            | _ -> location

        match compiledName with
        | ValueSome compiledName ->
            members.Add
                {
                    EnclosingType = enclosing.TypeName
                    ShadowedNameBases = enclosing.ShadowedNameBases
                    CompiledName = compiledName
                    Extraction = extractLambdaOccurrences g withIdentities var expr
                }
        | ValueNone -> ()

    let startupClass =
        {
            TypeName = ValueSome(placement.StartupClassName fileName)
            ShadowedNameBases = Set.empty
        }

    iterBindings visit startupClass contents

    List.ofSeq members

/// Longest-common-subsequence pairing of two sequences under the given equality.
let private lcsMatchIndexes (isEqual: int -> int -> bool) (oldCount: int) (newCount: int) =
    let table = Array2D.zeroCreate (oldCount + 1) (newCount + 1)

    for i in oldCount - 1 .. -1 .. 0 do
        for j in newCount - 1 .. -1 .. 0 do
            table[i, j] <-
                if isEqual i j then
                    table[i + 1, j + 1] + 1
                else
                    max table[i + 1, j] table[i, j + 1]

    let pairs = ResizeArray()
    let mutable i = 0
    let mutable j = 0

    while i < oldCount && j < newCount do
        if isEqual i j then
            pairs.Add(i, j)
            i <- i + 1
            j <- j + 1
        elif table[i + 1, j] >= table[i, j + 1] then
            i <- i + 1
        else
            j <- j + 1

    List.ofSeq pairs

let private signatureKey (occurrence: LambdaOccurrence) =
    occurrence.CurriedArity, occurrence.ParameterTypes, occurrence.ReturnType

let private shapeKey (occurrence: LambdaOccurrence) =
    occurrence.Id.ParentChain, signatureKey occurrence

let private structuralKey (occurrence: LambdaOccurrence) =
    shapeKey occurrence, occurrence.Captures

/// Whether two occurrences compile to closures with the same code, wherever they are. An
/// occurrence without a body hash has the same code as no other.
let sameCode (occurrence1: LambdaOccurrence) (occurrence2: LambdaOccurrence) =
    signatureKey occurrence1 = signatureKey occurrence2
    && occurrence1.Captures = occurrence2.Captures
    && match occurrence1.BodyHash, occurrence2.BodyHash with
       | ValueSome hash1, ValueSome hash2 -> hash1 = hash2
       | _ -> false

/// Whether two occurrences compile to closure classes of the same type shape in the same parent.
let sameShape (occurrence1: LambdaOccurrence) (occurrence2: LambdaOccurrence) =
    structuralKey occurrence1 = structuralKey occurrence2

/// Pairs the occurrences of a member across two compilations as (baseline index, fresh index).
/// Each pass runs a longest common subsequence over the occurrences that earlier passes left:
/// equal bodies first, then equal captures, then equal shape. An unpaired fresh occurrence is
/// new, an unpaired baseline occurrence is gone. Pairs can cross: two same-shaped closures that
/// trade places keep their bodies, so a reorder is not mistaken for two body edits.
let alignOccurrences (baseline: LambdaOccurrence[]) (fresh: LambdaOccurrence[]) : (int * int) list =
    let alignPass (same: LambdaOccurrence -> LambdaOccurrence -> bool) (pairs: (int * int) list) =
        let pairedOld = HashSet(pairs |> List.map fst)
        let pairedNew = HashSet(pairs |> List.map snd)

        let leftoverOld =
            [| 0 .. baseline.Length - 1 |] |> Array.filter (pairedOld.Contains >> not)

        let leftoverNew =
            [| 0 .. fresh.Length - 1 |] |> Array.filter (pairedNew.Contains >> not)

        let matched =
            lcsMatchIndexes (fun i j -> same baseline[leftoverOld[i]] fresh[leftoverNew[j]]) leftoverOld.Length leftoverNew.Length
            |> List.map (fun (i, j) -> leftoverOld[i], leftoverNew[j])

        [ yield! pairs; yield! matched ]

    let sameKey key occurrence1 occurrence2 = key occurrence1 = key occurrence2

    let exact (occurrence1: LambdaOccurrence) (occurrence2: LambdaOccurrence) =
        occurrence1.Id.ParentChain = occurrence2.Id.ParentChain
        && sameCode occurrence1 occurrence2

    // A common prefix or suffix of equal occurrences belongs to a longest common subsequence, so
    // pairing it first leaves the table only the edited stretch.
    let mutable prefix = 0

    while prefix < baseline.Length
          && prefix < fresh.Length
          && exact baseline[prefix] fresh[prefix] do
        prefix <- prefix + 1

    let mutable suffix = 0

    while suffix < baseline.Length - prefix
          && suffix < fresh.Length - prefix
          && exact baseline[baseline.Length - 1 - suffix] fresh[fresh.Length - 1 - suffix] do
        suffix <- suffix + 1

    [
        for index in 0 .. prefix - 1 -> index, index
        for index in 1..suffix -> baseline.Length - index, fresh.Length - index
    ]
    |> alignPass exact
    |> alignPass sameShape
    |> alignPass (sameKey shapeKey)
    |> List.sort
