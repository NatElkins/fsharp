# F# hot reload rude-edit diagnostics

F# hot reload reports an `FSHRDL` diagnostic when it cannot apply an edit safely to the running process. The host then rebuilds and restarts the application instead of applying a delta that could leave it in an invalid state.

The message names the affected declaration and the reason for the restart. The F# compiler owns these codes. They are separate from Roslyn's `ENC` diagnostics.

| Code | Meaning | What to do |
| --- | --- | --- |
| `FSHRDL001` | A member signature changed. | Undo the signature change to apply the edit in place, or allow the rebuild and restart. |
| `FSHRDL002` | An `inline` annotation changed. | Allow the rebuild and restart. |
| `FSHRDL003` | A type representation or layout changed. | Allow the rebuild and restart. |
| `FSHRDL004` | A declaration was added. | Allow the rebuild and restart. |
| `FSHRDL005` | A declaration was removed. | Allow the rebuild and restart. |
| `FSHRDL016` | The runtime did not advertise a capability that the edit needs. | Update the runtime if a newer version has the capability, or allow the rebuild and restart. |
| `FSHRDL099` | The edit needs a restart for another reason, given in the message. | Follow the message and allow the rebuild and restart. |

The checks fail closed. If the compiler cannot prove that an edit is safe, it requests a restart and leaves the running application unchanged.
