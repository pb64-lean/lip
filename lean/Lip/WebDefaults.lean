import Lean.Data.Json

/-!
Default per-user settings schema accepted by `PATCH /settings` and returned in
initial bootstrap state.
-/

namespace Lip.WebDefaults

open Lean

private def on : Json := toJson true
private def off : Json := toJson false
private def num (value : Nat) : Json := toJson value
private def text (value : String) : Json := toJson value

/-- Supported user preference keys and their default values/JSON types. -/
def userSettings : Json := Json.mkObj [
  ("color_scheme", num 1),
  ("enter_sends", on),
  ("presence_enabled", on),
  ("send_read_receipts", on),
  ("timezone", text "UTC"),
  ("web_home_view", text "recent_topics")
]

end Lip.WebDefaults
