import Lip.Model

namespace Lip
open Lean

abbrev ApiResult := Except ApiError Json

/-- Zulip sends request parameters as URL-encoded scalars, including JSON for compound values. -/
structure Request where
  method : String
  path : List String
  params : Array (String × String) := #[]
  client : String := "API"
  browser : Bool := false
  origin : Option String := none

def Request.param (req : Request) (key : String) : Option String :=
  (req.params.findRev? (·.1 == key)).map Prod.snd

def Request.string (req : Request) (key : String) : String := (req.param key).getD ""

def Request.json (req : Request) (key : String) : Option Json :=
  (req.param key).bind (Json.parse · |>.toOption)

def Request.nat (req : Request) (key : String) : Option Nat :=
  (req.param key).bind String.toNat?

def Request.int (req : Request) (key : String) : Option Int :=
  (req.param key).bind String.toInt?

def Request.bool (req : Request) (key : String) : Bool :=
  ["true", "1", "True"].contains (req.string key)

def Request.get (req : Request) (key : String) [FromJson α] : Option α :=
  (req.json key).bind (fromJson? · |>.toOption)

def ok (fields : List (String × Json) := []) : Json :=
  Json.mkObj ([("result", toJson "success"), ("msg", toJson "")] ++ fields)

def jget (value : Json) (key : String) [FromJson α] : Option α :=
  (value.getObjVal? key).toOption.bind (fromJson? · |>.toOption)

def emptyTopicDisplayName (realmSettings : Json) : String :=
  (jget realmSettings "empty_topic_display_name").getD "general chat"

def normalizeTopic (realmSettings : Json) (value : String) : String :=
  let value := value.trimAscii.toString
  if value == emptyTopicDisplayName realmSettings then "" else value

def settingsValue (req : Request) (key : String) : Json :=
  (req.json key).getD (toJson (req.string key))

def setField (object : Json) (key : String) (value : Json) : Json :=
  match object with
  | .obj _ => object.setObjVal! key value
  | _ => Json.mkObj [(key, value)]

end Lip
