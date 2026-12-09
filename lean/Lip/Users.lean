import Lip.Auth
import LipProto.Wire
import Std.Sync.Mutex

namespace Lip.Users

open Lean

structure PresenceEntry where
  email : String
  active : Nat
  connected : Nat
  updateId : Nat

abbrev Presence := Std.Mutex (Nat × Std.HashMap Nat PresenceEntry)

private def presenceJson (entry : PresenceEntry) : Json := Json.mkObj [
  ("active_timestamp", toJson entry.active), ("idle_timestamp", toJson entry.connected)
]

private def presenceStatus (entry : PresenceEntry) : String :=
  if entry.active + 70 ≥ entry.connected then "active" else "idle"

private def legacyPresenceClient (entry : PresenceEntry) : Json := Json.mkObj [
  ("client", toJson "website"), ("status", toJson (presenceStatus entry)),
  ("timestamp", toJson (if presenceStatus entry == "active" then entry.active else entry.connected)),
  ("pushable", toJson false)
]

private def legacyPresenceJson (entry : PresenceEntry) : Json :=
  let client := legacyPresenceClient entry
  let aggregate := match client with
    | .obj object => Json.obj (object.erase "pushable")
    | other => other
  Json.mkObj [("website", client), ("aggregated", aggregate)]

def presenceSnapshot (presence : Presence) (slim : Bool := true) (lastUpdateId : Option Int := none)
    (historyDays : Option Nat := none) : IO (List (String × Json)) := do
  let (cursor, entries) ← presence.atomically get
  let now ← unixSeconds
  let previous := lastUpdateId.filter (fun id => id ≥ 0 && id ≤ Int.ofNat cursor)
  let entries := entries.toList.filter fun (_, entry) =>
    previous.all (· < Int.ofNat entry.updateId) &&
      historyDays.all (fun days => entry.connected + days * 86400 ≥ now)
  let snapshot := entries.map fun (id, entry) =>
    if slim then (toString id, presenceJson entry) else (entry.email, legacyPresenceJson entry)
  return [
    ("presences", Json.mkObj snapshot), ("server_timestamp", toJson now), ("presence_last_update_id", toJson cursor)
  ]

private def setPresence (store : Store) (presence : Presence) (req : Request) (user : User) : IO ApiResult := do
  let status := req.string "status"
  unless ["active", "idle"].contains status do
    return .error (ApiError.badRequest "Invalid presence status")
  if user.isBot then return .error (ApiError.badRequest "Presence is not supported for bot users")
  if (jget user.settings "presence_enabled" : Option Bool).getD true then
    let now ← unixSeconds
    let update ← presence.atomically do
      let (cursor, entries) ← get
      let previous := entries[user.id]?
      let active := if status == "active" then now else previous.map PresenceEntry.active |>.getD user.joinedAt
      let connected := max now (previous.map PresenceEntry.connected |>.getD 0)
      let active := max active (previous.map PresenceEntry.active |>.getD 0)
      if previous.any (fun entry => entry.email == user.email && entry.active == active && entry.connected == connected) then
        return none
      let updateId := cursor + 1
      let entry := { email := user.email, active, connected, updateId }
      set (updateId, entries.insert user.id entry)
      return some entry
    if let some entry := update then
      let fields := [
        ("type", toJson "presence"), ("presences", Json.mkObj [(toString user.id, presenceJson entry)]),
        ("user_id", toJson user.id), ("email", toJson user.email),
        ("presence", Json.mkObj [("website", legacyPresenceClient entry)]),
        ("server_timestamp", toJson now)
      ]
      store.publish #[{ data := Json.mkObj fields }]
  let lastId := req.int "last_update_id"
  let slim := req.browser || req.bool "slim_presence" || lastId.isSome
  let fields ← if req.bool "ping_only" then pure []
    else presenceSnapshot presence slim lastId (req.nat "history_limit_days")
  return .ok (ok fields)

private def getUserPresence (store : Store) (presence : Presence) (user : User) (id : String) :
    IO ApiResult := do
  let state ← store.read
  let selected := if id == "me" then some user else (id.toNat?.bind state.user?).or (state.userByEmail? id)
  let some selected := selected.filter (·.active) | return .error (ApiError.notFound "User not found")
  if selected.isBot then return .error (ApiError.badRequest "Presence is not supported for bot users")
  let (_, entries) ← presence.atomically get
  let some entry := entries[selected.id]? | return .error (ApiError.badRequest s!"No presence data for {id}")
  let now ← unixSeconds
  let status := if entry.connected + 200 < now then "offline" else presenceStatus entry
  let recent := Json.mkObj [
    ("status", toJson (presenceStatus entry)),
    ("timestamp", toJson (if presenceStatus entry == "active" then entry.active else entry.connected))
  ]
  let legacy := Json.mkObj [("website", recent), ("aggregated", setField recent "status" (toJson status))]
  return .ok (ok [("presence", (presenceJson entry).mergeObj legacy), ("server_timestamp", toJson now)])

def statusJson (status : UserStatus) : Json := Json.mkObj [
  ("status_text", toJson status.text), ("emoji_name", toJson status.emojiName),
  ("emoji_code", toJson status.emojiCode), ("reaction_type", toJson status.reactionType)
]

private def setStatus (store : Store) (req : Request) (userId : Nat) : IO ApiResult :=
  store.modify fun state => do
    unless (state.user? userId).any (·.active) do throw (ApiError.notFound "User not found")
    let current := (state.userStatuses.find? (·.userId == userId)).getD { userId }
    let next : UserStatus := {
      current with
      text := (req.param "status_text").getD current.text
      emojiName := (req.param "emoji_name").getD current.emojiName
      emojiCode := (req.param "emoji_code").getD current.emojiCode
      reactionType := (req.param "reaction_type").getD current.reactionType
    }
    unless next.text.length <= 60 do throw (ApiError.badRequest "Status text is too long")
    let statuses := state.userStatuses.filter (·.userId != userId)
    let statuses := if next.text.isEmpty && next.emojiName.isEmpty then statuses else statuses.push next
    let event : PendingEvent := {
      data := setField (setField (statusJson next) "type" (toJson "user_status")) "user_id" (toJson userId)
    }
    return (ok [], { state with userStatuses := statuses }, #[event])

private def updateUser (store : Store) (req : Request) (actor : User) (id : Nat)
    (active : Option Bool := none) : IO ApiResult :=
  store.modify fun state => do
    let some acting := state.user? actor.id | throw (ApiError.unauthorized)
    unless acting.active && (acting.isAdministrator || acting.id == id) do
      throw (ApiError.forbidden "Organization administrator access required")
    let some current := state.user? id | throw (ApiError.notFound "User not found")
    if current.role == 100 && acting.role != 100 then
      throw (ApiError.forbidden "Organization owner access required")
    let fullName := (req.param "full_name").getD current.fullName |>.trimAscii.toString
    let role := (req.nat "role").getD current.role
    unless !fullName.isEmpty && fullName.length <= 100 do
      throw (ApiError.badRequest "Invalid full name")
    unless [100, 200, 300, 400, 600].contains role do throw (ApiError.badRequest "Invalid role")
    if role != current.role && (!acting.isAdministrator || (role == 100 && acting.role != 100)) then
      throw (ApiError.forbidden "Insufficient permission to change role")
    let enabled := active.getD current.active
    if current.role == 100 && (!enabled || role != 100) &&
        !(state.users.any fun user => user.id != id && user.active && user.role == 100) then
      throw (ApiError.badRequest "The organization must have an active owner")
    let next := { current with fullName, role, active := enabled }
    let users := state.users.map (fun user => if user.id == id then next else user)
    let sessions := if enabled then state.sessions else state.sessions.filter (·.userId != id)
    let event : PendingEvent := { data := Json.mkObj [
      ("type", toJson "realm_user"), ("op", toJson "update"), ("person", Auth.person next)
    ] }
    return (ok [], { state with users, sessions }, #[event])

private def updateSettings (store : Store) (defaults : Json) (req : Request) (user : User) : IO ApiResult :=
  store.modify fun state => do
    let some current := state.user? user.id | throw (ApiError.unauthorized)
    let mut settings := current.settings
    let mut fullName := current.fullName
    let mut response := []
    let mut events := #[]
    for (key, string) in req.params do
      if ["csrfmiddlewaretoken", "client"].contains key then continue
      if key == "full_name" then
        let name := string.trimAscii.toString
        unless !name.isEmpty && name.length <= 100 && name.toList.all (·.toNat >= 32) do
          throw (ApiError.badRequest "Invalid full name")
        fullName := name
        response := response ++ [("full_name", toJson name)]
        continue
      let value ← match defaults.getObjVal? key with
        | .ok (.bool _) => do
          let some value := (req.get key : Option Bool) | throw (ApiError.badRequest s!"Expected a boolean for {key}")
          pure (toJson value)
        | .ok (.num _) => do
          let some value := req.nat key | throw (ApiError.badRequest s!"Expected a number for {key}")
          pure (toJson value)
        | .ok (.str _) => pure (toJson string)
        | _ => throw (ApiError.badRequest s!"Unsupported preference: {key}")
      if key == "web_home_view" && !["inbox", "recent", "all_messages"].contains string then
        throw (ApiError.badRequest "Invalid web home view")
      settings := setField settings key value
      response := response ++ [(key, value)]
      events := events.push {
        audience := some #[user.id]
        data := Json.mkObj [("type", toJson "user_settings"), ("op", toJson "update"),
          ("property", toJson key), ("value", value)]
      }
    let updated := { current with settings, fullName }
    let users := state.users.map (fun entry => if entry.id == user.id then updated else entry)
    if current.fullName != fullName then
      events := events.push { data := Json.mkObj [
        ("type", toJson "realm_user"), ("op", toJson "update"), ("person", Auth.person updated)
      ] }
    return (ok response, { state with users }, events)

private def typingPerson (user : User) : Json :=
  Json.mkObj [("email", toJson user.email), ("user_id", toJson user.id)]

private def typing (store : Store) (req : Request) (user : User) : IO ApiResult := do
  let state ← store.read
  let op := req.string "op"
  unless ["start", "stop"].contains op do return .error (ApiError.badRequest "Invalid typing operation")
  let kind := req.string "type"
  let base := [("type", toJson "typing"), ("op", toJson op), ("sender", typingPerson user)]
  if kind == "stream" || kind == "channel" then
    let stream := (req.nat "stream_id").or (req.nat "channel_id")
    let some channel := stream.bind state.channel? | return .error (ApiError.notFound "Channel not found")
    unless state.canReadChannel user.id channel && !channel.isArchived do
      return .error (ApiError.notFound "Channel not found")
    store.publish #[{
      audience := some channel.subscribers
      data := Json.mkObj (base ++ [("message_type", toJson "stream"),
        ("stream_id", toJson channel.id), ("topic", toJson (req.string "topic"))])
    }]
  else
    let some ids := (req.get "to" : Option (Array Nat)) | return .error (ApiError.badRequest "Invalid recipients")
    let ids := if ids.contains user.id then ids else ids.push user.id
    let people := ids.filterMap state.user?
    unless ids.size == people.size && people.all (·.active) do
      return .error (ApiError.badRequest "Invalid recipients")
    store.publish #[{
      audience := some ids
      data := Json.mkObj (base ++ [("message_type", toJson "direct"), ("recipients", toJson (people.map typingPerson))])
    }]
  return .ok (ok [])

def draftJson (draft : Draft) : Json :=
  let (kind, recipients) := match draft.recipient with
    | .channel id => ("stream", #[id])
    | .direct users => (if users.isEmpty then "" else "private", users)
  let wire : LipProto.Wire.DraftWire := {
    id := draft.id, type := kind, to := recipients,
    topic := draft.topic, content := draft.content, timestamp := draft.timestamp
  }
  toJson wire

private def parseDraft (state : ChatState) (user : User) (id now : Nat) (data : Json) :
    Except ApiError Draft := do
  let some content := (jget data "content" : Option String) | throw (ApiError.badRequest "Missing draft content")
  let kind : String := (jget data "type").getD ""
  let to : Array Nat := (jget data "to").getD #[]
  let recipient ← match kind, to.toList with
    | "stream", [channelId] =>
      if (state.channel? channelId).any (state.canReadChannel user.id) then pure (.channel channelId)
      else throw (ApiError.notFound "Channel not found")
    | "private", _ => pure (.direct to)
    | "", [] => pure (.direct #[])
    | _, _ => throw (ApiError.badRequest "Invalid draft recipient")
  return {
    id, userId := user.id, recipient, content, timestamp := (jget data "timestamp").getD now
    topic := (jget data "topic").getD ""
  }

private def drafts (store : Store) (req : Request) (user : User) (id : Option Nat) : IO ApiResult := do
  if req.method == "GET" then
    let state ← store.read
    return .ok (ok [("drafts", toJson ((state.drafts.filter (·.userId == user.id)).map draftJson))])
  let now ← unixSeconds
  store.modify fun state => do
    let toEvent (op : String) (fields : List (String × Json)) : PendingEvent := {
      audience := some #[user.id], data := Json.mkObj ([("type", toJson "drafts"), ("op", toJson op)] ++ fields)
    }
    match req.method, id with
    | "POST", none =>
      let some input := (req.get "drafts" : Option (Array Json)) | throw (ApiError.badRequest "Missing drafts")
      let mut newDrafts := #[]
      for data in input do
        newDrafts := newDrafts.push (← parseDraft state user (state.nextDraftId + newDrafts.size) now data)
      return (ok [("ids", toJson (newDrafts.map (·.id)))],
        { state with drafts := state.drafts ++ newDrafts, nextDraftId := state.nextDraftId + newDrafts.size },
        #[toEvent "add" [("drafts", toJson (newDrafts.map draftJson))]])
    | method, some id =>
      unless state.drafts.any (fun draft => draft.id == id && draft.userId == user.id) do
        throw (ApiError.notFound "Draft does not exist")
      if method == "DELETE" then
        return (ok [], { state with drafts := state.drafts.filter (·.id != id) },
          #[toEvent "remove" [("draft_id", toJson id)]])
      unless method == "PATCH" do throw (ApiError.notFound "Unknown endpoint")
      let some input := req.json "draft" | throw (ApiError.badRequest "Missing draft")
      let draft ← parseDraft state user id now input
      return (ok [], { state with drafts := state.drafts.map (fun d => if d.id == id then draft else d) },
        #[toEvent "update" [("draft", draftJson draft)]])
    | _, _ => throw (ApiError.notFound "Unknown endpoint")

def dispatch (req : Request) (store : Store) (presence : Presence) (defaults : Json) (user : User) :
    IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["users"] =>
    let state ← store.read
    return some (.ok (ok [("members", toJson ((state.users.filter (·.active)).map Auth.person))]))
  | "GET", ["users", "me"] =>
    let state ← store.read
    let maxId := (state.messages.filter (state.canReadMessage user.id)).foldl (fun id message => max id message.id) 0
    let fields := (Auth.person user).getObj?.toOption.map (·.toList) |>.getD []
    return some (.ok (ok (fields ++ [("max_message_id", toJson maxId), ("short_name", toJson user.fullName)])))
  | "POST", ["users", "me", "api_key", "regenerate"] =>
    let apiKey ← randomToken 16
    return some (← store.modify fun state =>
      let users := state.users.map (fun entry => if entry.id == user.id then { entry with apiKey } else entry)
      .ok (ok [("api_key", toJson apiKey)], { state with users }, #[]))
  | "POST", ["users"] =>
    if !user.isAdministrator then return some (.error (ApiError.forbidden "Organization administrator access required"))
    let created ← Auth.addUser store (some user.id) (req.string "email") (req.string "full_name") (req.string "password")
    return some (created.map fun created => ok [("user_id", toJson created.id)])
  | "GET", ["users", "email", email] =>
    let state ← store.read
    return some (match state.userByEmail? email with
      | some selected => .ok (ok [("user", Auth.person selected)])
      | none => .error (ApiError.notFound "User not found"))
  | "GET", ["users", id] =>
    let state ← store.read
    return some (match id.toNat?.bind state.user? with
      | some selected => .ok (ok [("user", Auth.person selected)])
      | none => .error (ApiError.notFound "User not found"))
  | "PATCH", ["users", id] | "DELETE", ["users", id] =>
    let id := if id == "me" then some user.id else id.toNat?
    let some id := id | return some (.error (ApiError.notFound "User not found"))
    return some (← updateUser store req user id (if req.method == "DELETE" then some false else none))
  | "POST", ["users", id, "reactivate"] =>
    let some id := id.toNat? | return some (.error (ApiError.notFound "User not found"))
    return some (← updateUser store req user id (some true))
  | "PATCH", ["settings"] | "PATCH", ["settings", "display"] | "PATCH", ["settings", "notifications"] =>
    return some (← updateSettings store defaults req user)
  | "POST", ["users", "me", "presence"] => return some (← setPresence store presence req user)
  | "GET", ["realm", "presence"] =>
    let fields ← presenceSnapshot presence (req.browser || req.bool "slim_presence")
    return some (.ok (ok (fields.filter (·.1 != "presence_last_update_id"))))
  | "GET", ["users", id, "presence"] =>
    return some (← getUserPresence store presence user id)
  | "POST", ["users", "me", "status"] => return some (← setStatus store req user.id)
  | "GET", ["users", id, "status"] =>
    let state ← store.read
    let some id := id.toNat? | return some (.error (ApiError.notFound "User not found"))
    return some (.ok (ok [("status", (state.userStatuses.find? (·.userId == id)).map statusJson |>.getD (Json.mkObj []))]))
  | "POST", ["typing"] => return some (← typing store req user)
  | _, ["drafts"] => return some (← drafts store req user none)
  | _, ["drafts", id] =>
    let some id := id.toNat? | return some (.error (ApiError.notFound "Draft does not exist"))
    return some (← drafts store req user (some id))
  | _, _ => return none

end Lip.Users
