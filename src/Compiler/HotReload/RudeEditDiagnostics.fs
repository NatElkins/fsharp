namespace FSharp.Compiler.HotReload

open FSharp.Compiler.Diagnostics
open FSharp.Compiler.EditAndContinue
open FSharp.Compiler.TypedTreeDiff

/// Preserves diagnostic details across the F# host boundary.
type internal RudeEditDiagnostic =
    {
        Id: string
        Severity: FSharpDiagnosticSeverity
        Message: string
        SymbolName: string option
    }

module internal RudeEditDiagnostics =

    let private formatMessage (kind: RudeEditKind) (symbolName: string option) fallback =
        let name = symbolName |> Option.defaultValue "the declaration"

        match kind with
        | RudeEditKind.SignatureChange -> $"Changing the signature of '{name}' is not supported during hot reload."
        | RudeEditKind.InlineChange -> $"Changing inline annotations for '{name}' requires a rebuild."
        | RudeEditKind.TypeLayoutChange -> $"Changing the representation of '{name}' requires a rebuild."
        | RudeEditKind.DeclarationAdded -> $"Adding a new declaration '{name}' requires a rebuild. {fallback}"
        | RudeEditKind.DeclarationRemoved -> $"Removing the declaration '{name}' requires a rebuild."
        | RudeEditKind.StateMachineShapeChange ->
            $"Adding, removing or reordering the awaits and other steps of the state machine in '{name}' requires a rebuild: a suspended run would resume at another step. {fallback}"
        | RudeEditKind.Unsupported -> fallback

    // FSHRDL identifiers belong to the F# host contract.
    let private diagnosticId kind =
        match kind with
        | RudeEditKind.SignatureChange -> "FSHRDL001"
        | RudeEditKind.InlineChange -> "FSHRDL002"
        | RudeEditKind.TypeLayoutChange -> "FSHRDL003"
        | RudeEditKind.DeclarationAdded -> "FSHRDL004"
        | RudeEditKind.DeclarationRemoved -> "FSHRDL005"
        | RudeEditKind.StateMachineShapeChange -> "FSHRDL013"
        | RudeEditKind.Unsupported -> "FSHRDL099"

    let private error id message symbolName =
        {
            Id = id
            Severity = FSharpDiagnosticSeverity.Error
            Message = message
            SymbolName = symbolName
        }

    let ofRudeEdit (edit: RudeEdit) =
        let symbolName = edit.Symbol |> Option.map _.QualifiedName
        error (diagnosticId edit.Kind) (formatMessage edit.Kind symbolName edit.Message) symbolName

    let ofRudeEdits edits =
        edits |> Seq.map ofRudeEdit |> Seq.toList

    /// An edit that the running process cannot apply because it lacks a runtime capability.
    let notSupportedByRuntime (missing: EditAndContinueCapability list) =
        let names = missing |> List.map _.Name |> String.concat ", "
        error "FSHRDL016" $"Applying this edit requires the runtime capabilities {names}, which the running process does not have." None

    /// An edit that needs a rebuild for a reason no rude edit kind describes.
    let unsupported (message: string) = error "FSHRDL099" message None
