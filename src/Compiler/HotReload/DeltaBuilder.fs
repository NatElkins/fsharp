/// Maps the classifier's edits of a project to the methods of its running module.
module internal FSharp.Compiler.HotReload.DeltaBuilder

open System

open FSharp.Compiler.AbstractIL.DeltaMetadataTypes
open FSharp.Compiler.HotReload.MemberSignatures
open FSharp.Compiler.HotReloadMetadataIdentity
open FSharp.Compiler.TcGlobals
open FSharp.Compiler.TypedTree
open FSharp.Compiler.TypedTreeDiff

let private fileName (CheckedImplFile(qualifiedNameOfFile = name)) = name.Text

let private implementationFiles (CheckedAssemblyAfterOptimization files) = files |> List.map _.ImplFile

let private fileRudeEdit message =
    {
        SemanticEdits = []
        RudeEdits =
            [
                {
                    Symbol = None
                    Kind = RudeEditKind.Unsupported
                    Message = message
                }
            ]
    }

/// Diffs every implementation file of the fresh compile against the committed one. A file that
/// only one side has needs a rebuild.
let diffImplementations (g: TcGlobals) (committed: CheckedAssemblyAfterOptimization) (fresh: CheckedAssemblyAfterOptimization) =
    let committedFiles =
        implementationFiles committed
        |> List.map (fun file -> fileName file, file)
        |> Map.ofList

    let freshFiles = implementationFiles fresh
    let freshNames = freshFiles |> List.map fileName |> Set.ofList

    let results =
        [
            for file in freshFiles do
                match Map.tryFind (fileName file) committedFiles with
                | Some committedFile -> diffImplementationFile g committedFile file
                | None -> fileRudeEdit $"File '{fileName file}' is new or renamed; full rebuild required."

            for KeyValue(name, _) in committedFiles do
                if not (freshNames.Contains name) then
                    fileRudeEdit $"File '{name}' was removed or renamed; full rebuild required."
        ]

    {
        SemanticEdits = results |> List.collect _.SemanticEdits
        RudeEdits = results |> List.collect _.RudeEdits
    }

// Nested types appear as "Outer+Nested" or "Outer.Nested" depending on the source of the name.
let private typePath (typeName: string) =
    typeName.Split([| '.'; '+' |], StringSplitOptions.RemoveEmptyEntries)
    |> Array.toList

let private methodName (symbol: SymbolId) =
    symbol.CompiledName |> Option.defaultValue symbol.LogicalName

let private describeSymbol (symbol: SymbolId) =
    let path =
        match symbol.Path with
        | [] -> "<global>"
        | path -> String.concat "." path

    $"{path}::{methodName symbol}"

let private describeMethod (key: MethodDefinitionKey) =
    $"{key.DeclaringType}::{key.Name}/{key.ParameterTypes.Length}`{key.GenericArity}"

[<RequireQualifiedAccess>]
type private TypeResolution =
    | Resolved of string
    | Missing
    | Ambiguous of string list

let private resolveTypeName (definitions: DefinitionTokens) (name: string) =
    let candidates =
        if definitions.Types.ContainsKey name then
            [ name ]
        else
            let path = typePath name

            definitions.Types.Keys
            |> Seq.filter (fun candidate -> typePath candidate = path)
            |> Seq.toList

    match candidates with
    | [] -> TypeResolution.Missing
    | [ resolved ] -> TypeResolution.Resolved resolved
    | ambiguous -> TypeResolution.Ambiguous ambiguous

/// The declaring type of a member: its containing entity when the classifier names one, otherwise
/// the one suffix of its path that names a type of the module.
let private resolveDeclaringType (definitions: DefinitionTokens) (symbol: SymbolId) (containingEntity: string option) =
    match containingEntity with
    | Some entity ->
        match resolveTypeName definitions entity with
        | TypeResolution.Resolved name -> Ok name
        | TypeResolution.Ambiguous matches ->
            Error $"Ambiguous containing entity '{entity}' for '{describeSymbol symbol}' (matches={matches}); full rebuild required."
        | TypeResolution.Missing ->
            Error $"Unable to resolve containing entity '{entity}' for '{describeSymbol symbol}'; full rebuild required."
    | None ->
        let suffixes =
            List.init symbol.Path.Length (fun skip -> symbol.Path |> List.skip skip |> String.concat ".")

        let resolved =
            suffixes
            |> List.choose (fun candidate ->
                match resolveTypeName definitions candidate with
                | TypeResolution.Resolved name -> Some name
                | _ -> None)
            |> List.distinct

        match resolved with
        | [ name ] -> Ok name
        | [] -> Error $"Unable to resolve the containing type of '{describeSymbol symbol}' (candidates={suffixes}); full rebuild required."
        | matches ->
            Error
                $"Ambiguous containing type for '{describeSymbol symbol}' (candidates={suffixes}, matches={matches}); full rebuild required."

let private fsharpUnit =
    RuntimeTypeIdentity.NamedType("Microsoft.FSharp.Core.Unit", [])

let private matchesSignature (symbol: SymbolId) (signature: MemberSignature) (key: MethodDefinitionKey) =
    // A member that takes unit compiles to a method without parameters.
    let parameterTypes =
        match symbol.TotalArgCount, signature.ParameterTypes with
        | Some 0, [ unitType ] when unitType = fsharpUnit -> []
        | _, parameterTypes -> parameterTypes

    String.Equals(key.Name, methodName symbol, StringComparison.Ordinal)
    && Option.forall (fun arity -> key.GenericArity = arity) symbol.GenericArity
    && (key.ParameterTypes |> List.map ilTypeIdentity) = parameterTypes
    && ilTypeIdentity key.ReturnType = signature.ReturnType

let private resolveMethod
    (definitions: DefinitionTokens)
    (moduleName: string)
    (signatureOf: Stamp -> MemberSignature voption)
    (symbol: SymbolId)
    (containingEntity: string option)
    =
    match resolveDeclaringType definitions symbol containingEntity, signatureOf symbol.Stamp with
    | Error message, _ -> Error message
    | Ok _, ValueNone ->
        Error $"Unable to resolve '{describeSymbol symbol}' because its runtime signature is unknown; full rebuild required."
    | Ok declaringType, ValueSome signature ->
        let declaringPath = typePath declaringType

        let candidates =
            definitions.Methods.Keys
            |> Seq.filter (fun key ->
                typePath key.DeclaringType = declaringPath
                && matchesSignature symbol signature key)
            |> Seq.toList

        match candidates with
        | [ key ] -> Ok key
        | [] ->
            Error
                $"Unable to resolve '{describeSymbol symbol}' to a unique method of {moduleName} (type={declaringType}); full rebuild required."
        | ambiguous ->
            let matches = ambiguous |> List.map describeMethod |> String.concat "; "

            Error
                $"Ambiguous method mapping for '{describeSymbol symbol}' (type={declaringType}, matches=[{matches}]); full rebuild required."

/// The running module's methods whose bodies the edits change. Fails closed: an edit that does not
/// resolve to exactly one method returns its reason instead of being dropped.
let resolveUpdatedMethods (definitions: DefinitionTokens) (signatureOf: Stamp -> MemberSignature voption) (edits: SemanticEdit list) =
    let resolved =
        edits
        |> List.map (fun edit ->
            match edit.Kind, edit.Symbol.Kind with
            | SemanticEditKind.MethodBody, SymbolKind.Value ->
                resolveMethod definitions "the running module" signatureOf edit.Symbol edit.ContainingEntity
            | kind, _ -> Error $"The {kind} edit of '{describeSymbol edit.Symbol}' needs a rebuild.")

    let errors =
        resolved
        |> List.collect (function
            | Error message -> [ message ]
            | Ok _ -> [])

    match errors with
    | [] -> resolved |> List.choose Result.toOption |> List.distinct |> Ok
    | errors -> Error(List.distinct errors)

/// True for a value that the edit adds. Its methods can go into a delta; an added type cannot.
let isAddedValue (edit: RudeEdit) =
    edit.Kind = RudeEditKind.DeclarationAdded
    && edit.Symbol |> Option.exists (fun symbol -> symbol.Kind = SymbolKind.Value)

/// True for an instance field that the edit adds to a class of the running module.
let isAddedField (edit: RudeEdit) =
    edit.Kind = RudeEditKind.DeclarationAdded
    && edit.Symbol |> Option.exists (fun symbol -> symbol.Kind = SymbolKind.Field)

let private collectResolved (resolved: Result<'T, RudeEdit> list) =
    match
        resolved
        |> List.choose (fun result ->
            match result with
            | Error edit -> Some edit
            | Ok _ -> None)
    with
    | [] -> resolved |> List.choose Result.toOption |> Ok
    | refused -> Error refused

/// The methods of the fresh image that added values compile to, resolved by runtime signature like
/// updated members, so each accessor of an overloaded indexer gets its own key. A rude edit does
/// not carry the containing entity, so the caller reads it from the added value. A value that does
/// not resolve to exactly one fresh method comes back as its rude edit with the reason.
let resolveAddedMethods
    (fresh: DefinitionTokens)
    (signatureOf: Stamp -> MemberSignature voption)
    (containingTypeOf: Stamp -> string option)
    (added: RudeEdit list)
    =
    added
    |> List.map (fun edit ->
        match edit.Symbol with
        | Some symbol when isAddedValue edit ->
            resolveMethod fresh "the fresh image" signatureOf symbol (containingTypeOf symbol.Stamp)
            |> Result.mapError (fun reason -> { edit with Message = reason })
        | _ -> Error edit)
    |> collectResolved
    |> Result.map List.distinct

/// The fields of the fresh image that instance fields added to classes of the running module
/// compile to, by the declaring type, compiled name and runtime type of each field.
let resolveAddedFields
    (running: DefinitionTokens)
    (fresh: DefinitionTokens)
    (typeNameOf: Stamp -> string option)
    (fieldTypeOf: Stamp -> string -> RuntimeTypeIdentity option)
    (added: RudeEdit list)
    =
    added
    |> List.map (fun edit ->
        match edit.Symbol with
        | Some({ CompiledName = Some name } as symbol) when isAddedField edit ->
            let fieldType = fieldTypeOf symbol.Stamp symbol.LogicalName

            match typeNameOf symbol.Stamp |> Option.map (resolveTypeName fresh) with
            | Some(TypeResolution.Resolved declaringType) when running.Types.ContainsKey declaringType ->
                let candidates =
                    fresh.Fields.Keys
                    |> Seq.filter (fun key ->
                        key.DeclaringType = declaringType
                        && String.Equals(key.Name, name, StringComparison.Ordinal))
                    |> Seq.toList

                match candidates with
                | [ key ] when
                    Some(ilTypeIdentity key.FieldType) = fieldType
                    && not (running.Fields.ContainsKey key)
                    ->
                    Ok key
                | _ ->
                    Error
                        { edit with
                            Message = $"The fresh image has no single field '{name}' of '{declaringType}' that the edit adds."
                        }
            | _ ->
                Error
                    { edit with
                        Message = $"The class of the added field '{symbol.QualifiedName}' is not a type of the running module."
                    }
        | _ -> Error edit)
    |> collectResolved
    |> Result.map List.distinct

/// True for a type or module that the edit adds.
let isAddedEntity (edit: RudeEdit) =
    edit.Kind = RudeEditKind.DeclarationAdded
    && edit.Symbol |> Option.exists (fun symbol -> symbol.Kind = SymbolKind.Entity)

/// The fresh types that added entities compile to, by typeDefinitionName. An added type comes with
/// its nested types, so a type nested in another added type is left out. An entity that does not
/// compile to one fresh type that the running module lacks, such as an abbreviation, comes back as
/// its rude edit with the reason.
let resolveAddedTypes (running: DefinitionTokens) (fresh: DefinitionTokens) (typeNameOf: Stamp -> string option) (added: RudeEdit list) =
    let resolved =
        added
        |> List.map (fun edit ->
            match edit.Symbol |> Option.bind (fun symbol -> typeNameOf symbol.Stamp) with
            | None ->
                Error
                    { edit with
                        Message = "The added declaration compiles to no type that a delta can add."
                    }
            | Some name ->
                match resolveTypeName fresh name with
                | TypeResolution.Resolved resolved when not (running.Types.ContainsKey resolved) -> Ok resolved
                | TypeResolution.Resolved resolved ->
                    Error
                        { edit with
                            Message = $"The added declaration compiles to '{resolved}', which the running module holds."
                        }
                | TypeResolution.Missing ->
                    Error
                        { edit with
                            Message = $"The fresh image has no type '{name}'."
                        }
                | TypeResolution.Ambiguous names ->
                    Error
                        { edit with
                            Message = $"""The added declaration '{name}' matches the types {String.concat ", " names}."""
                        })

    resolved
    |> collectResolved
    |> Result.map (fun names ->
        let names = List.distinct names

        names
        |> List.filter (fun name ->
            names
            |> List.forall (fun outer -> not (name.StartsWith(outer + ".", StringComparison.Ordinal)))))
