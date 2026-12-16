import Lip.Auth
import LipProto.Wire
import Std.Sync.Mutex

namespace Lip.Users

open Lean Std.Async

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
  let selected ← if id == "me" then pure (some user)
    else store.withReadIO fun db => do
      if let some uid := id.toNat? then
        if let some found ← Db.getUserById db uid then return some found
      Db.getUserByEmail db id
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
  store.withEventTx fun db => do
    unless (← Db.getUserById db userId).any (·.active) do return .error (ApiError.notFound "User not found")
    let current := (← Db.getUserStatus db userId).getD { userId }
    let next : UserStatus := {
      current with
      text := (req.param "status_text").getD current.text
      emojiName := (req.param "emoji_name").getD current.emojiName
      emojiCode := (req.param "emoji_code").getD current.emojiCode
      reactionType := (req.param "reaction_type").getD current.reactionType
    }
    unless next.text.length <= 60 do return .error (ApiError.badRequest "Status text is too long")
    if next.text.isEmpty && next.emojiName.isEmpty then
      Db.deleteUserStatus db userId
    else
      Db.upsertUserStatus db next
    let event : PendingEvent := {
      data := setField (setField (statusJson next) "type" (toJson "user_status")) "user_id" (toJson userId)
    }
    return .ok (ok [], #[event])

private def updateUser (store : Store) (req : Request) (actor : User) (id : Nat)
    (active : Option Bool := none) : IO ApiResult :=
  store.withEventTx fun db => do
    let some acting ← Db.getUserById db actor.id | return .error ApiError.unauthorized
    unless acting.active && (acting.isAdministrator || acting.id == id) do
      return .error (ApiError.forbidden "Organization administrator access required")
    let some current ← Db.getUserForUpdate db id | return .error (ApiError.notFound "User not found")
    if current.role == 100 && acting.role != 100 then
      return .error (ApiError.forbidden "Organization owner access required")
    let fullName := (req.param "full_name").getD current.fullName |>.trimAscii.toString
    let role := (req.nat "role").getD current.role
    unless !fullName.isEmpty && fullName.length <= 100 do
      return .error (ApiError.badRequest "Invalid full name")
    unless [100, 200, 300, 400, 600].contains role do return .error (ApiError.badRequest "Invalid role")
    if role != current.role && (!acting.isAdministrator || (role == 100 && acting.role != 100)) then
      return .error (ApiError.forbidden "Insufficient permission to change role")
    let enabled := active.getD current.active
    if current.role == 100 && (!enabled || role != 100) then
      let allUsers ← Db.listUsers db
      unless allUsers.any (fun user => user.id != current.id && user.active && user.role == 100) do
        return .error (ApiError.badRequest "The organization must have an active owner")
    let next := { current with fullName, role, active := enabled }
    Db.upsertUser db next
    unless enabled do
      Db.deleteUserSessions db current.id
    let event : PendingEvent := { data := Json.mkObj [
      ("type", toJson "realm_user"), ("op", toJson "update"), ("person", Auth.person next)
    ] }
    return .ok (ok [], #[event])

private def updateSettings (store : Store) (defaults : Json) (req : Request) (user : User) : IO ApiResult :=
  store.withEventTx fun db => do
    let some current ← Db.getUserForUpdate db user.id | return .error ApiError.unauthorized
    let mut settings := current.settings
    let mut fullName := current.fullName
    let mut response := []
    let mut events := #[]
    for (key, string) in req.params do
      if ["csrfmiddlewaretoken", "client"].contains key then continue
      if key == "full_name" then
        let name := string.trimAscii.toString
        unless !name.isEmpty && name.length <= 100 && name.toList.all (·.toNat >= 32) do
          return .error (ApiError.badRequest "Invalid full name")
        fullName := name
        response := response ++ [("full_name", toJson name)]
        continue
      let value ← match defaults.getObjVal? key with
        | .ok (.bool _) =>
          match (req.get key : Option Bool) with
          | some v => pure (toJson v)
          | none => return .error (ApiError.badRequest s!"Expected a boolean for {key}")
        | .ok (.num _) =>
          match req.nat key with
          | some v => pure (toJson v)
          | none => return .error (ApiError.badRequest s!"Expected a number for {key}")
        | .ok (.str _) => pure (toJson string)
        | _ => return .error (ApiError.badRequest s!"Unsupported preference: {key}")
      if key == "web_home_view" && !["inbox", "recent", "all_messages"].contains string then
        return .error (ApiError.badRequest "Invalid web home view")
      settings := setField settings key value
      response := response ++ [(key, value)]
      events := events.push {
        audience := some #[user.id]
        data := Json.mkObj [("type", toJson "user_settings"), ("op", toJson "update"),
          ("property", toJson key), ("value", value)]
      }
    let updated := { current with settings, fullName }
    Db.upsertUser db updated
    if current.fullName != fullName then
      events := events.push { data := Json.mkObj [
        ("type", toJson "realm_user"), ("op", toJson "update"), ("person", Auth.person updated)
      ] }
    return .ok (ok response, events)

private def typingPerson (user : User) : Json :=
  Json.mkObj [("email", toJson user.email), ("user_id", toJson user.id)]

private def typing (store : Store) (req : Request) (user : User) : IO ApiResult := do
  let op := req.string "op"
  unless ["start", "stop"].contains op do return .error (ApiError.badRequest "Invalid typing operation")
  let kind := req.string "type"
  let base := [("type", toJson "typing"), ("op", toJson op), ("sender", typingPerson user)]
  let event? ← store.withRead fun db => do
    if kind == "stream" || kind == "channel" then
      let some cid := (req.nat "stream_id").or (req.nat "channel_id")
        | return .error (ApiError.notFound "Channel not found")
      let some channel ← Db.getChannelById db cid | return .error (ApiError.notFound "Channel not found")
      unless channel.canReadBy user && !channel.isArchived do
        return .error (ApiError.notFound "Channel not found")
      return .ok {
        audience := some channel.subscribers
        data := Json.mkObj (base ++ [("message_type", toJson "stream"),
          ("stream_id", toJson channel.id), ("topic", toJson (req.string "topic"))])
      }
    else
      let some ids := (req.get "to" : Option (Array Nat))
        | return .error (ApiError.badRequest "Invalid recipients")
      let ids := if ids.contains user.id then ids else ids.push user.id
      let mut people : Array User := #[]
      for id in ids do
        let some p ← Db.getUserById db id | return .error (ApiError.badRequest "Invalid recipients")
        unless p.active do return .error (ApiError.badRequest "Invalid recipients")
        people := people.push p
      return .ok {
        audience := some ids
        data := Json.mkObj (base ++ [("message_type", toJson "direct"), ("recipients", toJson (people.map typingPerson))])
      }
  match event? with
  | .error err => return .error err
  | .ok event =>
    store.publish #[event]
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

private def parseDraftInDb (db : DbConn) (user : User) (id now : Nat) (data : Json) :
    Async (Except ApiError Draft) := do
  let some content := (jget data "content" : Option String)
    | return .error (ApiError.badRequest "Missing draft content")
  let kind : String := (jget data "type").getD ""
  let to : Array Nat := (jget data "to").getD #[]
  let recipient ← match kind, to.toList with
    | "stream", [channelId] =>
      let some ch ← Db.getChannelById db channelId | return .error (ApiError.notFound "Channel not found")
      if ch.canReadBy user then pure (.channel channelId)
      else return .error (ApiError.notFound "Channel not found")
    | "private", _ => pure (.direct to)
    | "", [] => pure (.direct #[])
    | _, _ => return .error (ApiError.badRequest "Invalid draft recipient")
  return .ok {
    id, userId := user.id, recipient, content, timestamp := (jget data "timestamp").getD now
    topic := (jget data "topic").getD ""
  }

private def drafts (store : Store) (req : Request) (user : User) (id : Option Nat) : IO ApiResult := do
  if req.method == "GET" then
    let list ← store.withReadIO (Db.listUserDrafts · user.id)
    return .ok (ok [("drafts", toJson (list.map draftJson))])
  let now ← unixSeconds
  store.withEventTx fun db => do
    let toEvent (op : String) (fields : List (String × Json)) : PendingEvent := {
      audience := some #[user.id], data := Json.mkObj ([("type", toJson "drafts"), ("op", toJson op)] ++ fields)
    }
    match req.method, id with
    | "POST", none =>
      let some input := (req.get "drafts" : Option (Array Json))
        | return .error (ApiError.badRequest "Missing drafts")
      let mut parsed : Array Draft := #[]
      for data in input do
        match ← parseDraftInDb db user 0 now data with
        | .error err => return .error err
        | .ok d => parsed := parsed.push d
      let startId ← if parsed.isEmpty then pure 0 else Db.allocDraftIds db parsed.size
      let mut newDrafts : Array Draft := #[]
      for i in [:parsed.size] do
        let d := { parsed[i]! with id := startId + i }
        Db.upsertDraft db d
        newDrafts := newDrafts.push d
      return .ok (ok [("ids", toJson (newDrafts.map (·.id)))],
        #[toEvent "add" [("drafts", toJson (newDrafts.map draftJson))]])
    | method, some id =>
      let some existing ← Db.getDraftById db id | return .error (ApiError.notFound "Draft does not exist")
      unless existing.userId == user.id do return .error (ApiError.notFound "Draft does not exist")
      if method == "DELETE" then
        Db.deleteDraft db id
        return .ok (ok [], #[toEvent "remove" [("draft_id", toJson id)]])
      unless method == "PATCH" do return .error (ApiError.notFound "Unknown endpoint")
      let some input := req.json "draft" | return .error (ApiError.badRequest "Missing draft")
      match ← parseDraftInDb db user id now input with
      | .error err => return .error err
      | .ok draft =>
        Db.upsertDraft db draft
        return .ok (ok [], #[toEvent "update" [("draft", draftJson draft)]])
    | _, _ => return .error (ApiError.notFound "Unknown endpoint")

def dispatch (req : Request) (store : Store) (presence : Presence) (defaults : Json) (user : User) :
    IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["users"] =>
    let users ← store.withReadIO Db.listUsers
    return some (.ok (ok [("members", toJson ((users.filter (·.active)).map Auth.person))]))
  | "GET", ["users", "me"] =>
    let maxId ← store.withReadIO fun db => do
      let ctx ← Db.loadCoreContext db user.id
      let msgs ← Db.listMessagesForUser db user.id
      return (msgs.filter (ctx.canReadMessage user.id)).foldl (fun id message => max id message.id) 0
    let fields := (Auth.person user).getObj?.toOption.map (·.toList) |>.getD []
    return some (.ok (ok (fields ++ [("max_message_id", toJson maxId), ("short_name", toJson user.fullName)])))
  | "POST", ["users", "me", "api_key", "regenerate"] =>
    let apiKey ← randomToken 16
    return some (← store.withTx fun db => do
      let some current ← Db.getUserForUpdate db user.id | return .error ApiError.unauthorized
      Db.upsertUser db { current with apiKey }
      return .ok (ok [("api_key", toJson apiKey)]))
  | "POST", ["users"] =>
    if !user.isAdministrator then return some (.error (ApiError.forbidden "Organization administrator access required"))
    let created ← Auth.addUser store (some user.id) (req.string "email") (req.string "full_name") (req.string "password")
    return some (created.map fun created => ok [("user_id", toJson created.id)])
  | "GET", ["users", "email", email] =>
    let selected? ← store.withReadIO (Db.getUserByEmail · email)
    return some (match selected? with
      | some selected => .ok (ok [("user", Auth.person selected)])
      | none => .error (ApiError.notFound "User not found"))
  | "GET", ["users", id] =>
    let some uid := id.toNat? | return some (.error (ApiError.notFound "User not found"))
    let selected? ← store.withReadIO (Db.getUserById · uid)
    return some (match selected? with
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
    let some uid := id.toNat? | return some (.error (ApiError.notFound "User not found"))
    let status? ← store.withReadIO (Db.getUserStatus · uid)
    return some (.ok (ok [("status", status?.map statusJson |>.getD (Json.mkObj []))]))
  | "POST", ["typing"] => return some (← typing store req user)
  | _, ["drafts"] => return some (← drafts store req user none)
  | _, ["drafts", id] =>
    let some id := id.toNat? | return some (.error (ApiError.notFound "Draft does not exist"))
    return some (← drafts store req user (some id))
  | _, _ => return none

end Lip.Users
