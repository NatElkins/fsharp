namespace FSharp.Compiler.Service.Tests.HotReload

open Xunit

open FSharp.Compiler.AbstractIL.DeltaMetadataTypes
open FSharp.Compiler.AbstractIL.IL
open FSharp.Compiler.HotReload
open FSharp.Compiler.HotReload.MemberSignatures
open FSharp.Compiler.HotReloadMetadataIdentity
open FSharp.Compiler.TypedTreeDiff

/// The mapping from classified edits to methods of the running module. Every edit must resolve to
/// exactly one method, or the whole update fails with the reason.
module DeltaBuilderTests =

    let private ilType name =
        mkILNonGenericBoxedTy (mkILTyRef (ILScopeRef.Local, name))

    let private identity name = RuntimeTypeIdentity.NamedType(name, [])

    let private methodKey declaringType name parameterType returnType =
        {
            DeclaringType = declaringType
            Name = name
            GenericArity = 0
            ParameterTypes = [ ilType parameterType ]
            ReturnType = ilType returnType
        }

    let private definitions (types: string list) (methods: MethodDefinitionKey list) =
        {
            Types = types |> List.mapi (fun index name -> name, 0x02000002 + index) |> Map.ofList
            Methods = methods |> List.mapi (fun index key -> key, 0x06000001 + index) |> Map.ofList
            Fields = Map.empty
        }

    let private body (path: string list) (name: string) (containingEntity: string option) (stamp: int64) =
        {
            Symbol =
                {
                    Path = path
                    LogicalName = name
                    Stamp = stamp
                    Kind = SymbolKind.Value
                    MemberKind = Some SymbolMemberKind.Method
                    IsSynthesized = false
                    CompiledName = None
                    TotalArgCount = Some 1
                    GenericArity = Some 0
                }
            Kind = SemanticEditKind.MethodBody
            BaselineHash = None
            UpdatedHash = None
            IsSynthesized = false
            ContainingEntity = containingEntity
        }

    let private intToString =
        ValueSome
            {
                ParameterTypes = [ identity "System.Int32" ]
                ReturnType = identity "System.String"
            }

    let private format = methodKey "Sample.Outer+Nested" "format" "System.Int32" "System.String"

    let private running =
        definitions
            [ "Sample.Outer"; "Sample.Outer.Nested" ]
            [ format; methodKey "Sample.Outer" "format" "System.Double" "System.String" ]

    [<Theory>]
    [<InlineData("Sample.Outer+Nested")>]
    [<InlineData("Sample.Outer.Nested")>]
    [<InlineData(null)>]
    let ``A body edit resolves its nested declaring type whichever separator names it`` (containingEntity: string) =
        let edit =
            body [ "Sample"; "Outer"; "Nested" ] "format" (Option.ofObj containingEntity) 1L

        Assert.Equal(Ok [ format ], DeltaBuilder.resolveUpdatedMethods running (fun _ -> intToString) DeltaBuilder.CompiledEvents.None [ edit ])

    /// Stamp 1 has the signature of the nested method, stamp 2 has none, and stamp 3 returns int.
    let private signatureOf stamp =
        match stamp with
        | 1L -> intToString
        | 3L ->
            ValueSome
                {
                    ParameterTypes = [ identity "System.Int32" ]
                    ReturnType = identity "System.Int32"
                }
        | _ -> ValueNone

    let private refusedEdits =
        Map.ofList
            [
                "unknown containing entity", (body [ "Sample"; "Outer" ] "format" (Some "Sample.Other") 1L, "Unable to resolve containing entity")
                "unknown inferred type", (body [ "Sample"; "Other" ] "format" None 1L, "Unable to resolve the containing type")
                "unknown runtime signature", (body [ "Sample"; "Outer" ] "format" (Some "Sample.Outer") 2L, "runtime signature is unknown")
                "parameter mismatch", (body [ "Sample"; "Outer" ] "format" (Some "Sample.Outer") 1L, "to a unique method")
                "return mismatch", (body [ "Sample"; "Outer"; "Nested" ] "format" None 3L, "to a unique method")
                "non-body edit",
                ({ body [ "Sample"; "Outer" ] "format" (Some "Sample.Outer") 1L with
                    Kind = SemanticEditKind.Insert
                 },
                 "needs a rebuild")
            ]

    [<Theory>]
    [<InlineData("unknown containing entity")>]
    [<InlineData("unknown inferred type")>]
    [<InlineData("unknown runtime signature")>]
    [<InlineData("parameter mismatch")>]
    [<InlineData("return mismatch")>]
    [<InlineData("non-body edit")>]
    let ``An edit that does not resolve to one running method fails the whole update`` (case: string) =
        let edit, reason = refusedEdits[case]
        let resolvable = body [ "Sample"; "Outer"; "Nested" ] "format" None 1L

        match DeltaBuilder.resolveUpdatedMethods running signatureOf DeltaBuilder.CompiledEvents.None [ resolvable; edit ] with
        | Error [ message ] -> Assert.Contains(reason, message)
        | result -> failwith $"Expected one refusal, got %A{result}"

    [<Fact>]
    let ``Two running types with the same path make the declaring type ambiguous`` () =
        let ambiguous =
            definitions [ "Sample.Outer+Nested"; "Sample+Outer.Nested" ] [ format ]

        let edit =
            body [ "Sample"; "Outer"; "Nested" ] "format" (Some "Sample.Outer.Nested") 1L

        match DeltaBuilder.resolveUpdatedMethods ambiguous signatureOf DeltaBuilder.CompiledEvents.None [ edit ] with
        | Error [ message ] -> Assert.Contains("Ambiguous", message)
        | result -> failwith $"Expected an ambiguity refusal, got %A{result}"

    let private fieldKey declaringType name fieldType : FieldDefinitionKey =
        {
            DeclaringType = declaringType
            Name = name
            FieldType = ilType fieldType
        }

    let private added kind (path: string list) (name: string) =
        {
            Symbol =
                Some
                    {
                        Path = path
                        LogicalName = name
                        Stamp = 7L
                        Kind = kind
                        MemberKind = None
                        IsSynthesized = false
                        CompiledName = Some name
                        TotalArgCount = None
                        GenericArity = None
                    }
            Kind = RudeEditKind.DeclarationAdded
            Message = "added"
        }

    let private withFields (fields: FieldDefinitionKey list) (tokens: DefinitionTokens) =
        { tokens with
            Fields = fields |> List.mapi (fun index key -> key, 0x04000001 + index) |> Map.ofList
        }

    [<Fact>]
    let ``An added class field declares only the field of its class with its name and runtime type`` () =
        let total = fieldKey "Sample.Counter" "total" "System.Int32"

        let fresh =
            definitions [ "Sample.Counter"; "Sample.Other" ] []
            |> withFields [ total; fieldKey "Sample.Counter" "extra" "System.Int32"; fieldKey "Sample.Other" "total" "System.Int32" ]

        let resolve fieldType =
            DeltaBuilder.resolveAddedFields
                (definitions [ "Sample.Counter"; "Sample.Other" ] [])
                fresh
                (fun _ -> Some "Sample.Counter")
                (fun _ _ -> Some(identity fieldType))
                [ added SymbolKind.Field [ "Sample"; "Counter" ] "total" ]

        Assert.Equal(Ok [ total ], resolve "System.Int32")

        match resolve "System.String" with
        | Error [ refused ] -> Assert.Contains("'total'", refused.Message)
        | result -> failwith $"Expected a refusal for the type mismatch, got %A{result}"

    let private accessor name parameterTypes returnType =
        {
            DeclaringType = "Sample.Counter"
            Name = name
            GenericArity = 0
            ParameterTypes = parameterTypes |> List.map ilType
            ReturnType = returnType
        }

    let private startup = "<StartupCode$Sample>.$Sample.Counter"
    let private getter = accessor "get_total" [] (ilType "System.Int32")
    let private setter = accessor "set_total" [ "System.Int32" ] ILType.Void

    let private initializer =
        { accessor ".cctor" [] ILType.Void with
            DeclaringType = startup
        }

    let private backingField = fieldKey startup "total@4" "System.Int32"
    let private trigger = fieldKey startup "init@" "System.Int32"

    /// Resolves the added value 'total'. The fresh initializer sets its field when initializerSetsField.
    let private resolveModuleValue initializerSetsField (running: DefinitionTokens) =
        let fresh =
            definitions [ "Sample.Counter"; startup ] [ getter; setter; initializer ]
            |> withFields [ backingField; fieldKey startup "other@9" "System.Int32"; trigger ]

        DeltaBuilder.resolveAddedValues
            running
            fresh
            (fun _ ->
                ValueSome
                    {
                        ParameterTypes = []
                        ReturnType = identity "System.Int32"
                    })
            (fun _ -> None)
            (fun _ -> DeltaBuilder.AddedValueShape.ModuleValue true)
            DeltaBuilder.CompiledEvents.None
            (fun key -> if key = getter then ValueSome backingField else ValueNone)
            (fun method field -> initializerSetsField && method = initializer && field = backingField)
            [ added SymbolKind.Value [ "Sample"; "Counter" ] "total" ]

    [<Fact>]
    let ``An added module value declares its accessors, the field its getter reads and the new initializer of that field`` () =
        match resolveModuleValue true (definitions [ "Sample.Counter"; startup ] []) with
        | Ok members ->
            Assert.Equal<MethodDefinitionKey list>([ getter; setter; initializer ], members.Methods)
            // The other new field of the startup class is not this value's, so it stays undeclared.
            Assert.Equal<FieldDefinitionKey list>([ backingField; trigger ], members.Fields)
            Assert.Empty(members.UpdatedInitializers)
        | Error refused -> failwith $"Expected the value to resolve, got %A{refused}"

    [<Fact>]
    let ``An added module value updates the running initializer of its field's class`` () =
        match resolveModuleValue true (definitions [ "Sample.Counter"; startup ] [ initializer ] |> withFields [ trigger ]) with
        | Ok members ->
            Assert.Equal<MethodDefinitionKey list>([ getter; setter ], members.Methods)
            Assert.Equal<FieldDefinitionKey list>([ backingField ], members.Fields)
            Assert.Equal<MethodDefinitionKey list>([ initializer ], members.UpdatedInitializers)
        | Error refused -> failwith $"Expected the value to resolve, got %A{refused}"

    [<Fact>]
    let ``An added module value is refused when the initializer of its field's class does not set the field`` () =
        // Under --realsig+ the field is on the module class, and its initializer calls a method that sets it.
        for running in [ definitions [ "Sample.Counter"; startup ] []; definitions [ "Sample.Counter"; startup ] [ initializer ] ] do
            match resolveModuleValue false running with
            | Error [ refused ] -> Assert.Contains("does not set the field", refused.Message)
            | result -> failwith $"Expected a refusal, got %A{result}"

    let private eventAccessor declaringType name =
        {
            DeclaringType = declaringType
            Name = name
            GenericArity = 0
            ParameterTypes = [ ilType "System.EventHandler" ]
            ReturnType = ILType.Void
        }

    let private adder = eventAccessor "Sample.Source" "add_OnUpdated"
    let private remover = eventAccessor "Sample.Source" "remove_OnUpdated"
    let private otherAdder = eventAccessor "Sample.Other" "add_OnUpdated"

    /// The value with stamp 7 compiles to the event 'OnUpdated'. Another type has an event of the same name.
    let private events: DeltaBuilder.CompiledEvents =
        {
            NameOf = fun stamp -> if stamp = 7L then ValueSome "OnUpdated" else ValueNone
            AccessorsOf =
                fun declaringType name ->
                    match declaringType, name with
                    | "Sample.Source", "OnUpdated" -> ValueSome [ adder; remover ]
                    | "Sample.Other", "OnUpdated" -> ValueSome [ otherAdder ]
                    | _ -> ValueNone
        }

    [<Fact>]
    let ``A CLIEvent property resolves to the accessors of the event of its own type`` () =
        let types = [ "Sample.Source"; "Sample.Other" ]
        let fresh = definitions types [ adder; remover; otherAdder ]

        let resolve running events =
            DeltaBuilder.resolveAddedValues
                running
                fresh
                (fun _ -> ValueNone)
                (fun _ -> Some "Sample.Source")
                (fun _ -> DeltaBuilder.AddedValueShape.Method)
                events
                (fun _ -> ValueNone)
                (fun _ _ -> false)
                [ added SymbolKind.Value [ "Sample"; "Source" ] "get_OnUpdated" ]

        match resolve (definitions types [ otherAdder ]) events with
        | Ok members -> Assert.Equal<MethodDefinitionKey list>([ adder; remover ], members.Methods)
        | Error refused -> failwith $"Expected the event to resolve, got %A{refused}"

        // An edit of the property updates the accessors that the running module holds.
        let edit =
            body [ "Sample"; "Source" ] "get_OnUpdated" (Some "Sample.Source") 7L

        Assert.Equal(Ok [ adder; remover ], DeltaBuilder.resolveUpdatedMethods fresh (fun _ -> ValueNone) events [ edit ])

        for running, events, reason in
            [
                definitions types [ adder ], events, "already holds"
                definitions types [], { events with AccessorsOf = fun _ _ -> ValueNone }, "one event 'OnUpdated'"
            ] do
            match resolve running events with
            | Error [ refused ] -> Assert.Contains(reason, refused.Message)
            | result -> failwith $"Expected a refusal with '{reason}', got %A{result}"
