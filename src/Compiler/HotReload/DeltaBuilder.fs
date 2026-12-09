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

/// The events that [<CLIEvent>] properties compile to. Such a property compiles to an event and no
/// method of its own: the type checker generates the add and remove methods of the event as members
/// of their own, which carry the code of the property and get edits of their own.
type CompiledEvents =
    {
        /// The name of the event that a value compiles to, or ValueNone for any other value.
        NameOf: Stamp -> string voption
        /// The accessors that the fresh image declares for the event of a type with a name, or
        /// ValueNone unless the type has exactly one such event.
        AccessorsOf: string -> string -> MethodDefinitionKey list voption
    }

    /// No value compiles to an event.
    static member None =
        {
            NameOf = fun _ -> ValueNone
            AccessorsOf = fun _ _ -> ValueNone
        }

/// The accessors of the event that a [<CLIEvent>] property compiles to, as the fresh image declares
/// them. Each one must be a method of the given definitions.
let private resolveEvent (definitions: DefinitionTokens) moduleName (events: CompiledEvents) (symbol: SymbolId) containingEntity name =
    resolveDeclaringType definitions symbol containingEntity
    |> Result.bind (fun declaringType ->
        match events.AccessorsOf declaringType name with
        | ValueSome(_ :: _ as accessors) when accessors |> List.forall definitions.Methods.ContainsKey -> Ok accessors
        | _ ->
            Error
                $"Unable to resolve '{describeSymbol symbol}' to the accessors of one event '{name}' of {moduleName} (type={declaringType}); full rebuild required.")

/// The running module's methods whose bodies the edits change. A [<CLIEvent>] property updates the
/// accessors of its event. Fails closed: an edit that does not resolve to exactly one method, or
/// to the accessors of one event, returns its reason instead of being dropped.
let resolveUpdatedMethods
    (definitions: DefinitionTokens)
    (signatureOf: Stamp -> MemberSignature voption)
    (events: CompiledEvents)
    (edits: SemanticEdit list)
    =
    let resolved =
        edits
        |> List.map (fun edit ->
            match edit.Kind, edit.Symbol.Kind with
            | SemanticEditKind.MethodBody, SymbolKind.Value ->
                match events.NameOf edit.Symbol.Stamp with
                | ValueSome name -> resolveEvent definitions "the running module" events edit.Symbol edit.ContainingEntity name
                | ValueNone ->
                    resolveMethod definitions "the running module" signatureOf edit.Symbol edit.ContainingEntity
                    |> Result.map List.singleton
            | kind, _ -> Error $"The {kind} edit of '{describeSymbol edit.Symbol}' needs a rebuild.")

    let errors =
        resolved
        |> List.collect (function
            | Error message -> [ message ]
            | Ok _ -> [])

    match errors with
    | [] ->
        resolved
        |> List.collect (function
            | Ok keys -> keys
            | Error _ -> [])
        |> List.distinct
        |> Ok
    | errors -> Error(List.distinct errors)

/// True for a value that the edit adds. Its methods can go into a delta; an added type cannot.
let isAddedValue (edit: RudeEdit) =
    edit.Kind = RudeEditKind.DeclarationAdded
    && edit.Symbol |> Option.exists (fun symbol -> symbol.Kind = SymbolKind.Value)

/// True for an instance field that the edit adds to a class of the running module.
let isAddedField (edit: RudeEdit) =
    edit.Kind = RudeEditKind.DeclarationAdded
    && edit.Symbol |> Option.exists (fun symbol -> symbol.Kind = SymbolKind.Field)

/// How an added value compiles.
[<RequireQualifiedAccess>]
type AddedValueShape =
    /// A function or a member: one method.
    | Method
    /// A module value: a static property, and the static field that its getter reads unless the
    /// getter returns a constant.
    | ModuleValue of isMutable: bool

/// The methods and fields of the fresh image that added declarations compile to, outside added types.
type AddedMembers =
    {
        Methods: MethodDefinitionKey list
        Fields: FieldDefinitionKey list
        /// The type initializers of the running module that set the added fields. The runtime runs
        /// one only if its class has not initialized yet.
        UpdatedInitializers: MethodDefinitionKey list
    }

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

let private resolveAccessor (fresh: DefinitionTokens) declaringType name parameterTypes returnType =
    let declaringPath = typePath declaringType

    let candidates =
        fresh.Methods.Keys
        |> Seq.filter (fun key ->
            typePath key.DeclaringType = declaringPath
            && String.Equals(key.Name, name, StringComparison.Ordinal)
            && key.GenericArity = 0
            && (key.ParameterTypes |> List.map ilTypeIdentity) = parameterTypes
            && ilTypeIdentity key.ReturnType = returnType)
        |> Seq.toList

    match candidates with
    | [ key ] -> Ok key
    | _ -> Error $"The fresh image has no single accessor '{declaringType}::{name}'."

let private int32Type = RuntimeTypeIdentity.NamedType("System.Int32", [])

/// The rows of an added module value: its accessors, and the static field that its getter reads.
/// The type initializer of the field's class must set the field. A new initializer comes with the
/// value, with the 'init@' field that triggers it. An initializer of the running module is updated
/// instead. The runtime does not run it again, so in a class that has initialized, the value
/// starts with its default value. A class without a type initializer counts as initialized once
/// anything in the process loads it, so a new initializer runs only if nothing has loaded the class.
let private resolveModuleValue
    (running: DefinitionTokens)
    (fresh: DefinitionTokens)
    (staticFieldReadBy: MethodDefinitionKey -> FieldDefinitionKey voption)
    (storesStaticField: MethodDefinitionKey -> FieldDefinitionKey -> bool)
    (symbol: SymbolId)
    (signature: MemberSignature)
    declaringType
    isMutable
    =
    let name = methodName symbol
    let valueType = signature.ReturnType

    let setter =
        if isMutable then
            resolveAccessor fresh declaringType $"set_{name}" [ valueType ] RuntimeTypeIdentity.VoidType
            |> Result.map List.singleton
        else
            Ok []

    match resolveAccessor fresh declaringType $"get_{name}" [] valueType, setter with
    | Error reason, _
    | _, Error reason -> Error reason
    | Ok getter, Ok setter ->
        let accessors = getter :: setter

        match staticFieldReadBy getter with
        | ValueNone ->
            Ok
                {
                    Methods = accessors
                    Fields = []
                    UpdatedInitializers = []
                }
        | ValueSome field when ilTypeIdentity field.FieldType <> valueType || running.Fields.ContainsKey field ->
            Error $"The getter of '{describeSymbol symbol}' reads a field that the value does not add."
        | ValueSome field ->
            let initializerOf (definitions: DefinitionTokens) =
                definitions.Methods.Keys
                |> Seq.filter (fun key ->
                    key.DeclaringType = field.DeclaringType
                    && String.Equals(key.Name, ".cctor", StringComparison.Ordinal))
                |> Seq.toList

            match initializerOf running, initializerOf fresh with
            | _, [ initializer ] when not (storesStaticField initializer field) ->
                Error $"The type initializer of '{field.DeclaringType}' does not set the field of '{describeSymbol symbol}'."
            | [ _ ], [ initializer ] ->
                Ok
                    {
                        Methods = accessors
                        Fields = [ field ]
                        UpdatedInitializers = [ initializer ]
                    }
            | [], [ initializer ] ->
                let trigger =
                    fresh.Fields.Keys
                    |> Seq.filter (fun key ->
                        key.DeclaringType = field.DeclaringType
                        && String.Equals(key.Name, "init@", StringComparison.Ordinal)
                        && ilTypeIdentity key.FieldType = int32Type
                        && not (running.Fields.ContainsKey key))
                    |> Seq.toList

                Ok
                    {
                        Methods = [ yield! accessors; initializer ]
                        Fields = [ field; yield! trigger ]
                        UpdatedInitializers = []
                    }
            | _ -> Error $"The fresh image has no single initializer of '{field.DeclaringType}' for '{describeSymbol symbol}'."

/// The methods and fields of the fresh image that added values compile to. A function or member
/// resolves by runtime signature like an updated member, so each accessor of an overloaded indexer
/// gets its own key. A [<CLIEvent>] property resolves to the accessors of its new event. A module
/// value resolves to its accessors and the field that its getter reads. A rude edit does not carry
/// the containing entity, so the caller reads it from the added value. A value that does not
/// resolve comes back as its rude edit with the reason.
let resolveAddedValues
    (running: DefinitionTokens)
    (fresh: DefinitionTokens)
    (signatureOf: Stamp -> MemberSignature voption)
    (containingTypeOf: Stamp -> string option)
    (shapeOf: Stamp -> AddedValueShape)
    (events: CompiledEvents)
    (staticFieldReadBy: MethodDefinitionKey -> FieldDefinitionKey voption)
    (storesStaticField: MethodDefinitionKey -> FieldDefinitionKey -> bool)
    (added: RudeEdit list)
    =
    added
    |> List.map (fun edit ->
        match edit.Symbol with
        | Some symbol when isAddedValue edit ->
            match events.NameOf symbol.Stamp, shapeOf symbol.Stamp, signatureOf symbol.Stamp with
            | ValueSome name, _, _ ->
                resolveEvent fresh "the fresh image" events symbol (containingTypeOf symbol.Stamp) name
                |> Result.bind (fun accessors ->
                    if accessors |> List.exists running.Methods.ContainsKey then
                        Error $"The running module already holds an accessor of the event '{name}' of '{describeSymbol symbol}'."
                    else
                        Ok
                            {
                                Methods = accessors
                                Fields = []
                                UpdatedInitializers = []
                            })
            | ValueNone, AddedValueShape.Method, _ ->
                resolveMethod fresh "the fresh image" signatureOf symbol (containingTypeOf symbol.Stamp)
                |> Result.map (fun key ->
                    {
                        Methods = [ key ]
                        Fields = []
                        UpdatedInitializers = []
                    })
            | ValueNone, AddedValueShape.ModuleValue isMutable, ValueSome signature ->
                resolveDeclaringType fresh symbol None
                |> Result.bind (fun declaringType ->
                    resolveModuleValue running fresh staticFieldReadBy storesStaticField symbol signature declaringType isMutable)
            | ValueNone, AddedValueShape.ModuleValue _, ValueNone ->
                Error $"Unable to resolve '{describeSymbol symbol}' because its runtime type is unknown."
            |> Result.mapError (fun reason -> { edit with Message = reason })
        | _ -> Error edit)
    |> collectResolved
    |> Result.map (fun members ->
        {
            Methods = members |> List.collect _.Methods |> List.distinct
            Fields = members |> List.collect _.Fields |> List.distinct
            UpdatedInitializers = members |> List.collect _.UpdatedInitializers |> List.distinct
        })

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
