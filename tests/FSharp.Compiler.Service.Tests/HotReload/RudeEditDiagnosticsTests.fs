namespace FSharp.Compiler.Service.Tests.HotReload

open Microsoft.FSharp.Reflection
open Xunit

open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.HotReload
open FSharp.Compiler.TypedTreeDiff

module RudeEditDiagnosticsTests =

    let private rudeEdit kind =
        {
            Symbol = None
            Kind = kind
            Message = "the classifier's detail"
        }

    [<Fact>]
    let ``Each rude edit kind has its own host diagnostic id and message`` () =
        let cases =
            [
                RudeEditKind.SignatureChange, "FSHRDL001", "Changing the signature of 'the declaration'"
                RudeEditKind.InlineChange, "FSHRDL002", "Changing inline annotations"
                RudeEditKind.TypeLayoutChange, "FSHRDL003", "Changing the representation"
                RudeEditKind.DeclarationAdded, "FSHRDL004", "Adding a new declaration"
                RudeEditKind.DeclarationRemoved, "FSHRDL005", "Removing the declaration"
                RudeEditKind.StateMachineShapeChange, "FSHRDL013", "steps of the state machine"
                RudeEditKind.Unsupported, "FSHRDL099", "the classifier's detail"
            ]

        // A kind that the classifier adds must get a case here, so a host never sees a reused id.
        Assert.Equal(FSharpType.GetUnionCases(typeof<RudeEditKind>, true).Length, cases.Length)

        for kind, id, messagePart in cases do
            let diagnostic = RudeEditDiagnostics.ofRudeEdit (rudeEdit kind)
            Assert.Equal(id, diagnostic.Id)
            Assert.Contains(messagePart, diagnostic.Message)

        Assert.Equal(cases.Length, cases |> List.map (fun (_, id, _) -> id) |> List.distinct |> List.length)

    [<Fact>]
    let ``A missing runtime capability names every capability that the edit needs`` () =
        let diagnostic =
            RudeEditDiagnostics.notSupportedByRuntime
                [
                    EditAndContinueCapability.AddMethodToExistingType
                    EditAndContinueCapability.GenericUpdateMethod
                ]

        Assert.Equal("FSHRDL016", diagnostic.Id)
        Assert.Contains("AddMethodToExistingType, GenericUpdateMethod", diagnostic.Message)
