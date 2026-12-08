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

        Assert.Equal(Ok [ format ], DeltaBuilder.resolveUpdatedMethods running (fun _ -> intToString) [ edit ])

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

        match DeltaBuilder.resolveUpdatedMethods running signatureOf [ resolvable; edit ] with
        | Error [ message ] -> Assert.Contains(reason, message)
        | result -> failwith $"Expected one refusal, got %A{result}"

    [<Fact>]
    let ``Two running types with the same path make the declaring type ambiguous`` () =
        let ambiguous =
            definitions [ "Sample.Outer+Nested"; "Sample+Outer.Nested" ] [ format ]

        let edit =
            body [ "Sample"; "Outer"; "Nested" ] "format" (Some "Sample.Outer.Nested") 1L

        match DeltaBuilder.resolveUpdatedMethods ambiguous signatureOf [ edit ] with
        | Error [ message ] -> Assert.Contains("Ambiguous", message)
        | result -> failwith $"Expected an ambiguity refusal, got %A{result}"
