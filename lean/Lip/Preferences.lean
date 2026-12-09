import Lip.Api
import Lip.Store

namespace Lip.Preferences

open Lean Std.Async

private def readList (user : User) (key : String) [FromJson α] : Array α :=
  (jget user.settings key).getD #[]

def initialJson (user : User) : List (String × Json) :=
  ["navigation_views", "alert_words", "muted_users", "saved_snippets"].map fun key =>
    (key, toJson (readList (α := Json) user key))

private def listPreference (store : Store) (user : User) (key : String) : IO ApiResult :=
  store.withRead fun db => do
    let some live := (← Db.getUserById db user.id).filter (·.active)
      | return .error ApiError.unauthorized
    return .ok (ok [(key, toJson (readList (α := Json) live key))])

private def scopedEvent (user : User) (name : String) (fields : List (String × Json)) : PendingEvent :=
  { data := Json.mkObj (("type", toJson name) :: fields), audience := some #[user.id] }

private def putSettings (store : Store) (user : User)
    (action : DbConn → User → Async (Except ApiError (Json × Json × Array PendingEvent))) : IO ApiResult :=
  store.withEventTx fun db => do
    let some live := (← Db.getUserForUpdate db user.id).filter (·.active)
      | return .error ApiError.unauthorized
    match ← action db live with
    | .error err => return .error err
    | .ok (reply, settings, events) =>
      Db.upsertUser db { live with settings }
      return .ok (reply, events)

private def builtinViews : List String :=
  ["inbox", "recent", "feed", "drafts", "narrow/has/reaction/sender/me",
    "narrow/is/mentioned", "narrow/is/starred", "scheduled", "reminders"]

private def nameForView (req : Request) (fragment : String) (creating : Bool) :
    Except ApiError (Option String) := do
  let name := (req.param "name").map (fun raw => raw.trimAscii.toString)
  if builtinViews.contains fragment then
    if name.isSome then throw (ApiError.badRequest "Built-in views cannot have a custom name")
    return none
  if name == some "" || (creating && name.isNone) then
    throw (ApiError.badRequest "Custom views must have a valid name")
  return name

private def pinForView (req : Request) (creating : Bool) : Except ApiError (Option Bool) := do
  if (req.param "is_pinned").isNone && !creating then return none
  let some pinned := req.get (α := Bool) "is_pinned" | throw (ApiError.badRequest "Invalid is_pinned")
  return some pinned

private def view (req : Request) (store : Store) (user : User) (pathFragment : Option String) :
    IO ApiResult :=
  putSettings store user fun _ live => pure do
    let key := "navigation_views"
    let fragment := (pathFragment.getD (req.string "fragment")).trimAscii.toString
    if fragment.isEmpty then throw (ApiError.badRequest "A navigation view requires a fragment")
    let entries := readList (α := Json) live key
    let sameFragment (entry : Json) := jget (α := String) entry "fragment" == some fragment
    let before := entries.find? sameFragment
    let event (op : String) (data : List (String × Json)) :=
      scopedEvent live "navigation_view" (("op", toJson op) :: data)
    if req.method == "DELETE" then
      unless before.isSome do throw (ApiError.badRequest "Navigation view does not exist")
      let next := entries.filter (!sameFragment ·)
      return (ok [], setField live.settings key (toJson next), #[event "remove" [("fragment", toJson fragment)]])
    let creating := req.method == "POST"
    if creating == before.isSome then
      throw (ApiError.badRequest (if creating then "Navigation view already exists" else "Navigation view does not exist"))
    let name ← nameForView req fragment creating
    let pinned ← pinForView req creating
    if name.any (fun value => entries.any (fun entry =>
      !sameFragment entry && jget (α := String) entry "name" == some value)) then
      throw (ApiError.badRequest "Navigation view already exists")
    let details := (name.toList.map (fun value => ("name", toJson value))) ++
      (pinned.toList.map (fun value => ("is_pinned", toJson value)))
    if creating then
      let data := Json.mkObj [("fragment", toJson fragment), ("name", toJson name),
        ("is_pinned", toJson (pinned.getD false))]
      let next := entries.push data
      return (ok [], setField live.settings key (toJson next), #[event "add" [("navigation_view", data)]])
    if details.isEmpty then return (ok [], live.settings, #[])
    let data := Json.mkObj details
    let next := entries.map (fun entry => if sameFragment entry then entry.mergeObj data else entry)
    return (ok [], setField live.settings key (toJson next),
      #[event "update" [("fragment", toJson fragment), ("data", data)]])

private def matchesAlertWord (content : Array Char) (target : String) : Bool := Id.run do
  let word := target.toLower.toList.toArray
  if word.isEmpty || word.size > content.size then return false
  let before := [' ', '\n', '(', '"', '.', ',', '\'', ';', '[', '*', '`', '>']
  let after := [' ', '\n', ')', '"', '?', ':', '.', ',', '\'', ';', ']', '!', '*', '`']
  for start in [:content.size - word.size + 1] do
    let stop := start + word.size
    if (start == 0 || before.contains content[start - 1]!) &&
        (stop == content.size || after.contains content[stop]!) &&
        content.extract start stop == word then
      return true
  return false

def hasAlertWord (user : User) (content : String) : Bool :=
  let content := content.toLower.toList.toArray
  (readList (α := String) user "alert_words").any (matchesAlertWord content)

private def alertWords (req : Request) (store : Store) (user : User) : IO ApiResult :=
  putSettings store user fun _ live => pure do
    let key := "alert_words"
    let some words := req.get (α := Array String) key | throw (ApiError.badRequest "Invalid alert words")
    let old := readList (α := String) live key
    let words ← if req.method == "DELETE" then
        pure (old.filter (fun word => !words.any (fun value => value.toLower == word.toLower)))
      else do
        if words.any (·.length > 100) then throw (ApiError.badRequest "Alert words cannot exceed 100 characters")
        let mut additions : Array String := #[]
        for raw in words do
          let word := raw.trimAscii.toString
          let lower := word.toLower
          unless word.isEmpty || old.any (fun entry => entry.toLower == lower) do
            if let some position := additions.findIdx? (fun entry => entry.toLower == lower) then
              additions := additions.set! position word
            else
              additions := additions.push word
        pure (old ++ additions)
    let data := [(key, toJson words)]
    return (ok data, setField live.settings key (toJson words), #[scopedEvent live key data])

def mutes (user : User) (senderId : Nat) : Bool :=
  (readList (α := Json) user "muted_users").any (fun entry => jget (α := Nat) entry "id" == some senderId)

private def mute (req : Request) (store : Store) (user : User) (rawId : String) : IO ApiResult := do
  let now ← unixSeconds
  putSettings store user fun db live => do
    let some targetId := rawId.toNat? | return .error (ApiError.notFound "User not found")
    let some target ← Db.getUserById db targetId | return .error (ApiError.notFound "User not found")
    let key := "muted_users"
    let existing := readList (α := Json) live key
    if req.method == "POST" then
      if target.id == live.id then return .error (ApiError.badRequest "Cannot mute self")
      if mutes live target.id then return .error (ApiError.badRequest "User already muted")
      let changed := existing.push (Json.mkObj [("id", toJson target.id), ("timestamp", toJson now)])
      return .ok (ok [], setField live.settings key (toJson changed), #[scopedEvent live key [(key, toJson changed)]])
    else
      unless mutes live target.id do return .error (ApiError.badRequest "User is not muted")
      let changed := existing.filter (fun entry => jget (α := Nat) entry "id" != some target.id)
      return .ok (ok [], setField live.settings key (toJson changed), #[scopedEvent live key [(key, toJson changed)]])

private def snippetField (req : Request) (key : String) (maxLength : Nat) (creating : Bool) :
    Except ApiError (Option String) := do
  match req.param key with
  | none => if creating then throw (ApiError.badRequest s!"Missing {key}") else return none
  | some raw =>
    let value := raw.trimAscii.toString
    if value.isEmpty || value.length > maxLength then
      throw (ApiError.badRequest s!"Invalid {key}")
    return some value

private def snippetCounter (live : User) : Nat :=
  let current := readList (α := Json) live "saved_snippets"
  let maxId := current.foldl (fun latest entry => max latest ((jget (α := Nat) entry "id").getD 0)) 0
  max (maxId + 1) ((jget (α := Nat) live.settings "next_saved_snippet_id").getD 1)

private def snippet (req : Request) (store : Store) (user : User) (rawId : Option String) :
    IO ApiResult := do
  let now ← unixSeconds
  putSettings store user fun db live => do
    let key := "saved_snippets"
    let current := readList (α := Json) live key
    let event (op : String) (fields : List (String × Json)) :=
      scopedEvent live key (("op", toJson op) :: fields)
    let creating := req.method == "POST"
    if creating then
      let title ← match snippetField req "title" 60 true with
        | .ok v => pure v | .error err => return .error err
      let content ← match snippetField req "content" 10000 true with
        | .ok v => pure v | .error err => return .error err
      let keyId := "next_saved_snippet_id"
      let users ← Db.listUsers db
      let id := users.foldl (fun sequence owner => max sequence (snippetCounter owner)) 1
      let data := Json.mkObj [("id", toJson id), ("title", toJson (title.getD "")),
        ("content", toJson (content.getD "")), ("date_created", toJson now)]
      let settings := setField (setField live.settings key (toJson (current.push data))) keyId (toJson (id + 1))
      return .ok (ok [("saved_snippet_id", toJson id)], settings, #[event "add" [("saved_snippet", data)]])
    let missing := ApiError.badRequest "Saved snippet does not exist"
    let some id := rawId.bind String.toNat? | return .error missing
    let sameId (entry : Json) := jget (α := Nat) entry "id" == some id
    let some before := current.find? sameId | return .error missing
    if req.method == "DELETE" then
      let settings := setField live.settings key (toJson (current.filter (!sameId ·)))
      return .ok (ok [], settings, #[event "remove" [("saved_snippet_id", toJson id)]])
    let title ← match snippetField req "title" 60 false with
      | .ok v => pure v | .error err => return .error err
    let content ← match snippetField req "content" 10000 false with
      | .ok v => pure v | .error err => return .error err
    let details := title.toList.map (fun value => ("title", toJson value)) ++
      content.toList.map (fun value => ("content", toJson value))
    if details.isEmpty then return .ok (ok [], live.settings, #[])
    let updated := before.mergeObj (Json.mkObj details)
    let next := current.map (fun entry => if sameId entry then updated else entry)
    return .ok (ok [], setField live.settings key (toJson next), #[event "update" [("saved_snippet", updated)]])

def dispatch (req : Request) (store : Store) (user : User) : IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["navigation_views"] => return some (← listPreference store user "navigation_views")
  | "POST", ["navigation_views"] => return some (← view req store user none)
  | "PATCH", "navigation_views" :: part :: parts | "DELETE", "navigation_views" :: part :: parts =>
    return some (← view req store user (some (String.intercalate "/" (part :: parts))))
  | "GET", ["users", "me", "alert_words"] => return some (← listPreference store user "alert_words")
  | "POST", ["users", "me", "alert_words"] | "DELETE", ["users", "me", "alert_words"] =>
    return some (← alertWords req store user)
  | "GET", ["users", "me", "muted_users"] => return some (← listPreference store user "muted_users")
  | "POST", ["users", "me", "muted_users", id] | "DELETE", ["users", "me", "muted_users", id] =>
    return some (← mute req store user id)
  | "GET", ["saved_snippets"] => return some (← listPreference store user "saved_snippets")
  | "POST", ["saved_snippets"] => return some (← snippet req store user none)
  | "PATCH", ["saved_snippets", id] | "DELETE", ["saved_snippets", id] =>
    return some (← snippet req store user (some id))
  | _, _ => return none

end Lip.Preferences
