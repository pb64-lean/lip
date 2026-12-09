import LipProto.Avatar
import LipProto.Emoji
import LipProto.Wire

open Lean LipProto LipProto.Wire

private def ensure (cond : Bool) (msg : String) : IO Unit := do
  unless cond do throw (IO.userError s!"LipProto test failed: {msg}")

def main : IO Unit := do
  -- Emoji lookup & aliases
  ensure (Emoji.catalog.size == 30) s!"expected 30 emojis, got {Emoji.catalog.size}"
  ensure (Emoji.lookupByName "thumbs_up" == some ("1f44d", "👍")) "thumbs_up lookup"
  ensure (Emoji.lookupByName "+1" == some ("1f44d", "👍")) "+1 alias lookup"
  ensure (Emoji.lookupByName "party_popper" == some ("1f389", "🎉")) "party_popper alias"
  ensure (Emoji.glyphFor "rocket" "1f680" == "🚀") "glyphFor rocket"
  ensure (Emoji.glyphFor "unknown_code" "1f680" == "🚀") "glyphFor codepoint fallback"

  -- Avatar helpers
  ensure (Avatar.initials "Alice Admin" == "AA") "initials two words"
  ensure (Avatar.initials "Alice" == "AL") "initials single word"
  ensure (Avatar.initials "   " == "?") "initials empty"
  ensure (Avatar.colorForUser 0 == "#0c5988") "palette index 0"
  ensure (Avatar.isImageUrl "/user_uploads/1/abc.PNG") "image extension match"
  ensure (!Avatar.isImageUrl "/user_uploads/1/doc.pdf") "non-image rejected"

  -- Wire JSON roundtrips
  let status : OAuthStatusWire := {
    google_enabled := true
    identities := #[{ provider := "google", issuer := "https://accounts.google.com", email := "a@b.c", linked_at := 123 }]
    grants := #[{ provider := "google", scopes := #["openid", "email"], expires_at := some 999, updated_at := 123 }]
  }
  ensure ((fromJson? (toJson status) : Except String OAuthStatusWire).toOption == some status) "OAuthStatusWire roundtrip"

  let draft : DraftWire := { id := 7, type := "stream", to := #[1], topic := "t", content := "hi", timestamp := 42 }
  ensure ((fromJson? (toJson draft) : Except String DraftWire).toOption == some draft) "DraftWire roundtrip"

  let user : UserWire := { user_id := 1, email := "a@b.c", delivery_email := "a@b.c", full_name := "Alice", role := 100, is_owner := true, is_admin := true }
  ensure ((fromJson? (toJson user) : Except String UserWire).toOption == some user) "UserWire roundtrip"

  let react : ReactionWire := { emoji_name := "tada", emoji_code := "1f389", user_id := 2 }
  ensure ((fromJson? (toJson react) : Except String ReactionWire).toOption == some react) "ReactionWire roundtrip"

  IO.println "LipProto tests passed!"
