import Lean.Data.Json

/-!
Typed JSON wire DTOs shared between the Lip native server (`//lean/Lip:*`) and
the `lean-wasm` frontend (`//web:*`), keeping field names and JSON structure
verified at compile time on both sides.
-/

namespace LipProto.Wire

open Lean

structure ErrorEnvelope where
  result : String := "error"
  msg : String
  code : String := "BAD_REQUEST"
  deriving BEq, Repr, ToJson, FromJson

structure ReactionWire where
  emoji_name : String
  emoji_code : String
  reaction_type : String := "unicode_emoji"
  user_id : Nat
  deriving BEq, Repr, Inhabited, ToJson, FromJson

structure DirectRecipientWire where
  id : Nat
  email : String
  full_name : String
  deriving BEq, Repr, Inhabited, ToJson, FromJson

structure LinkedIdentityWire where
  provider : String
  issuer : String
  email : String
  linked_at : Nat := 0
  deriving BEq, Repr, Inhabited, ToJson, FromJson

structure OAuthGrantSummaryWire where
  provider : String
  scopes : Array String := #[]
  expires_at : Option Nat := none
  updated_at : Nat := 0
  deriving BEq, Repr, Inhabited, ToJson, FromJson

structure OAuthStatusWire where
  result : String := "success"
  msg : String := ""
  google_enabled : Bool := false
  identities : Array LinkedIdentityWire := #[]
  grants : Array OAuthGrantSummaryWire := #[]
  deriving BEq, Repr, Inhabited, ToJson, FromJson

structure DraftWire where
  id : Nat
  type : String
  to : Array Nat
  topic : String := ""
  content : String
  timestamp : Nat := 0
  deriving BEq, Repr, Inhabited, ToJson, FromJson

structure UserWire where
  user_id : Nat
  email : String
  delivery_email : String := ""
  full_name : String
  avatar_url : String := ""
  avatar_source : String := "G"
  avatar_version : Nat := 1
  is_active : Bool := true
  is_bot : Bool := false
  is_owner : Bool := false
  is_admin : Bool := false
  is_moderator : Bool := false
  is_guest : Bool := false
  role : Nat := 400
  timezone : String := "UTC"
  deriving BEq, Repr, Inhabited, ToJson, FromJson

structure ReminderWire where
  reminder_id : Nat
  content : String
  rendered_content : String
  scheduled_delivery_timestamp : Nat
  deriving BEq, Repr, Inhabited, ToJson, FromJson

end LipProto.Wire
