import Lip.Auth
import Lip.Messages

namespace Lip.Scheduled

open Lean Std.Async

private def scheduledType := "scheduled_messages"
private def reminderType := "reminders"

private def recipientFields (recipient : Recipient) (topic : String) (senderId : Nat) : List (String × Json) :=
  match recipient with
  | .channel channelId => [("type", toJson "stream"), ("to", toJson channelId), ("topic", toJson topic)]
  | .direct ids =>
    let recipients := if ids.size <= 1 then ids else ids.filter (· != senderId)
    [("type", toJson "private"), ("to", toJson recipients)]

private def scheduledJson (state : ChatState) (message : ScheduledMessage) : Json :=
  Json.mkObj <| [
    ("scheduled_message_id", toJson message.id), ("content", toJson message.content),
    ("rendered_content", toJson (Messages.renderedContent state message.content)),
    ("scheduled_delivery_timestamp", toJson message.deliveryAt), ("failed", toJson message.failed)
  ] ++ recipientFields message.recipient message.topic message.userId

private def reminderBody (state : ChatState) (userId messageId : Nat) (note : String) : String :=
  let lead := s!"Reminder about [this message](#narrow/near/{messageId})."
  let body := match (state.message? messageId).filter (state.canReadMessage userId) with
    | some message =>
      let text := (message.content.take 3000).toString
      "\n\n" ++ String.intercalate "\n" ((text.splitOn "\n").map ("> " ++ ·))
    | none => ""
  lead ++ body ++ if note.isEmpty then "" else "\n\n" ++ note

private def reminderJson (state : ChatState) (reminder : Reminder) : Json :=
  let content := reminderBody state reminder.userId reminder.messageId reminder.note
  Json.mkObj [
    ("reminder_id", toJson reminder.id), ("reminder_target_message_id", toJson reminder.messageId),
    ("type", toJson "private"), ("to", toJson #[reminder.userId]), ("content", toJson content),
    ("rendered_content", toJson (Messages.renderedContent state content)),
    ("scheduled_delivery_timestamp", toJson reminder.scheduledAt), ("failed", toJson reminder.failed)
  ]

private def pendingScheduled (state : ChatState) (userId : Nat) : Json :=
  (state.scheduledMessages.filter (·.userId == userId) |>.qsort (·.deliveryAt < ·.deliveryAt)).map
    (scheduledJson state) |> Json.arr

private def pendingReminders (state : ChatState) (userId : Nat) : Json :=
  (state.reminders.filter (·.userId == userId) |>.qsort (·.scheduledAt < ·.scheduledAt)).map
    (reminderJson state) |> Json.arr

def initialJson (state : ChatState) (userId : Nat) : List (String × Json) :=
  [(scheduledType, pendingScheduled state userId), (reminderType, pendingReminders state userId)]

private def event (kind op : String) (userId : Nat) (fields : List (String × Json)) : PendingEvent :=
  { data := Json.mkObj ([("type", toJson kind), ("op", toJson op)] ++ fields), audience := some #[userId] }

private def removeScheduledEvent (message : ScheduledMessage) : PendingEvent :=
  event scheduledType "remove" message.userId [("scheduled_message_id", toJson message.id)]

private def updateScheduledEvent (state : ChatState) (message : ScheduledMessage) : PendingEvent :=
  event scheduledType "update" message.userId [("scheduled_message", scheduledJson state message)]

private def removeReminderEvent (reminder : Reminder) : PendingEvent :=
  event reminderType "remove" reminder.userId [("reminder_id", toJson reminder.id)]

private def future (req : Request) (now : Nat) : Except ApiError Nat := do
  let error := { code := "DELIVERY_TIME_NOT_IN_FUTURE", msg := "Delivery time must be in the future" : ApiError }
  let some dueTime := req.nat "scheduled_delivery_timestamp" | throw error
  unless now < dueTime do throw error
  return dueTime

private def create (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let now ← unixSeconds
  let dueTime ← match future req now with
    | .ok t => pure t | .error err => return .error err
  store.withEventTx fun db => do
    let ctx ← Db.loadCoreContext db user.id
    let (_, recipient, topic, content) ← match ← Messages.validateSubmissionInDb db ctx req user.id now with
      | .ok v => pure v | .error err => return .error err
    let id ← Db.allocScheduledMessageId db
    let item : ScheduledMessage := {
      id, userId := user.id, recipient, topic, content, deliveryAt := dueTime
      client := req.client, origin := req.origin, readBySender := req.bool "read_by_sender"
    }
    Db.upsertScheduledMessage db item
    let notice := event scheduledType "add" user.id [(scheduledType, Json.arr #[scheduledJson ctx item])]
    return .ok (ok [("scheduled_message_id", toJson item.id)], #[notice])

private def requestFor (item : ScheduledMessage) (origin : Option String) : Request :=
  let params := recipientFields item.recipient item.topic item.userId |>.map fun (key, value) =>
    (key, value.getStr?.toOption.getD value.compress)
  { method := "POST", path := ["messages"], params := (("content", item.content) :: params).toArray,
    client := item.client, origin := origin <|> item.origin }

private def update (req : Request) (store : Store) (user : User) (id : Nat) : IO ApiResult := do
  let now ← unixSeconds
  store.withEventTx fun db => do
    let ctx ← Db.loadCoreContext db user.id
    unless (ctx.user? user.id).any (·.active) do return .error ApiError.unauthorized
    let some item ← Db.getScheduledMessageById db id
      | return .error (ApiError.notFound "Scheduled message does not exist")
    unless item.userId == user.id do
      return .error (ApiError.notFound "Scheduled message does not exist")
    let changed := ["type", "to", "topic", "content", "scheduled_delivery_timestamp"].filter
      (fun key => (req.param key).isSome)
    if changed.isEmpty then return .error (ApiError.badRequest "Nothing to change")
    if changed.contains "type" && !changed.contains "to" then
      return .error (ApiError.badRequest "Recipient required when updating type of scheduled message")
    if changed.contains "type" && ["channel", "stream"].contains (req.string "type") && !changed.contains "topic" then
      return .error (ApiError.badRequest "Topic required for a scheduled channel message")
    let deliveryAt ← if changed.contains "scheduled_delivery_timestamp" || item.failed then
        match future req now with
        | .ok t => pure t | .error err => return .error err
      else pure item.deliveryAt
    let contentChanged := (req.param "content").any (· != item.content)
    let original := requestFor item (if contentChanged then req.origin else none)
    let merged := { original with params := original.params ++ req.params }
    let (_, recipient, topic, content) ←
      match ← Messages.validateSubmissionInDb db ctx merged user.id now item.content with
      | .ok v => pure v | .error err => return .error err
    let updated := { item with recipient, topic, content, origin := merged.origin, deliveryAt, failed := false }
    Db.upsertScheduledMessage db updated
    return .ok (ok [], #[updateScheduledEvent ctx updated])

private def deleteScheduled (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  store.withEventTx fun db => do
    unless (← Db.getUserById db user.id).any (·.active) do return .error ApiError.unauthorized
    let some item ← Db.getScheduledMessageById db id
      | return .error (ApiError.notFound "Scheduled message does not exist")
    unless item.userId == user.id do
      return .error (ApiError.notFound "Scheduled message does not exist")
    Db.deleteScheduledMessage db item.id
    return .ok (ok [], #[removeScheduledEvent item])

private def createReminder (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let now ← unixSeconds
  let dueTime ← match future req now with
    | .ok t => pure t | .error err => return .error err
  store.withEventTx fun db => do
    let ctx ← Db.loadCoreContext db user.id
    unless (ctx.user? user.id).any (·.active) do return .error ApiError.unauthorized
    let some mid := req.nat "message_id" | return .error (ApiError.badRequest "Invalid message(s)")
    let some message ← Db.getMessageById db mid | return .error (ApiError.badRequest "Invalid message(s)")
    unless ctx.canReadMessage user.id message do return .error (ApiError.badRequest "Invalid message(s)")
    let note := (req.string "note").trimAscii.toString
    let maxLength : Nat := (jget ctx.realmSettings "max_reminder_note_length").getD 1000
    unless note.length <= maxLength do return .error (ApiError.badRequest "Reminder note is too long")
    let id ← Db.allocReminderId db
    let reminder : Reminder := { id, userId := user.id, messageId := message.id, scheduledAt := dueTime, note }
    Db.upsertReminder db reminder
    let ctxWithMsg := { ctx with messages := #[message] }
    let notice := event reminderType "add" user.id [(reminderType, Json.arr #[reminderJson ctxWithMsg reminder])]
    return .ok (ok [("reminder_id", toJson reminder.id)], #[notice])

private def deleteReminder (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  store.withEventTx fun db => do
    unless (← Db.getUserById db user.id).any (·.active) do return .error ApiError.unauthorized
    let some reminder ← Db.getReminderById db id | return .error (ApiError.notFound "Reminder does not exist")
    unless reminder.userId == user.id do return .error (ApiError.notFound "Reminder does not exist")
    Db.deleteReminder db id
    return .ok (ok [], #[removeReminderEvent reminder])

private def ensureNotificationBotInDb (db : DbConn) (now : Nat) :
    Async (User × Array PendingEvent) := do
  let users ← Db.listUsers db
  match users.find? (fun user => user.isBot &&
      (jget user.settings "is_system_bot" : Option Bool).getD false) with
  | some bot => return (bot, #[])
  | none =>
    let botId ← Db.allocUserId db
    -- The writer lock covers both the candidate check and insertion. There
    -- are more distinct candidates than accounts, even if users took aliases.
    let taken := Std.HashSet.ofArray (users.map (·.email.toLower))
    let mut email := s!"lip-notifications-{botId}@lip.invalid"
    for n in [:users.size] do
      if !taken.contains email then break
      email := s!"lip-notifications-{botId}-{n}@lip.invalid"
    let bot : User := {
      id := botId
      email
      fullName := "Notification Bot"
      isBot := true
      joinedAt := now
      settings := Json.mkObj [("is_system_bot", toJson true), ("send_read_receipts", toJson false)]
    }
    Db.upsertUser db bot
    let announcement : PendingEvent := {
      data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "add"), ("person", Auth.person bot)]
    }
    return (bot, #[announcement])

private def deliverReminderInDb (db : DbConn) (reminder : Reminder) (now : Nat) (origin : Option String) :
    Async (Except ApiError (Array PendingEvent)) := do
  let ctx ← Db.loadCoreContext db reminder.userId
  unless (ctx.user? reminder.userId).any (·.active) do return .error ApiError.unauthorized
  let (bot, announcements) ← ensureNotificationBotInDb db now
  let targetMsg? ← Db.getMessageById db reminder.messageId
  let ctxWithMsg := { ctx with messages := match targetMsg? with | some m => #[m] | none => #[] }
  let content := reminderBody ctxWithMsg reminder.userId reminder.messageId reminder.note
  let req : Request := {
    method := "POST"
    path := ["messages"]
    client := "Lip"
    origin
    params := #[("type", "private"), ("to", (toJson #[reminder.userId]).compress), ("content", content)]
  }
  match ← Messages.submitInDb db req bot.id now with
  | .error err => return .error err
  | .ok (_, sent) =>
    Db.deleteReminder db reminder.id
    return .ok (announcements ++ sent ++ #[removeReminderEvent reminder])

private def deliverScheduled (store : Store) (id now : Nat)
    (origin : Option String) : IO (Except ApiError Unit) :=
  store.withEventTx fun db => do
    -- The owner may have edited or cancelled it since the due query.
    let some item ← Db.getScheduledMessageById db id (quarantineDueAt := some now)
      | return .ok ((), #[])
    if item.failed || item.deliveryAt > now then return .ok ((), #[])
    let sent ← if now <= item.deliveryAt + 600 then
        Messages.submitInDb db (requestFor item origin) item.userId now item.readBySender
      else pure (.error (ApiError.badRequest "Message could not be sent at the scheduled time"))
    match sent with
    | .ok (_, published) =>
      Db.deleteScheduledMessage db item.id
      return .ok ((), published.push (removeScheduledEvent item))
    | .error _ =>
      let failed := { item with failed := true }
      Db.upsertScheduledMessage db failed
      let ctx ← Db.loadCoreContext db item.userId
      return .ok ((), #[updateScheduledEvent ctx failed])

private def deliverReminder (store : Store) (id now : Nat)
    (origin : Option String) : IO (Except ApiError Unit) := do
  let due (db : DbConn) : Async (Option Reminder) := do
    return (← Db.getReminderById db id).filter fun r => !r.failed && r.scheduledAt <= now
  let result ← store.withEventTx fun db => do
    let some item ← due db | return .ok ((), #[])
    return (← deliverReminderInDb db item now origin).map ((), ·)
  if result.isOk then return result
  -- A rejected send also rolls back any newly created bot.
  store.withEventTx fun db => do
    let some item ← due db | return .ok ((), #[])
    let failed := { item with failed := true }
    Db.upsertReminder db failed
    let ctx ← Db.loadCoreContext db item.userId
    let target ← Db.getMessageById db item.messageId
    let json := reminderJson { ctx with messages := target.toList.toArray } failed
    return .ok ((), #[event reminderType "update" item.userId [("reminder", json)]])

/-- Advance past every attempted row, including failures that remain pending
for the next tick. Each delivery still commits independently. -/
def runDue (store : Store) (origin : Option String := none) : IO Unit := do
  let now ← unixSeconds
  let mut failure := none
  for (listDue, deliver) in [(Db.listDueScheduledMessageIds, deliverScheduled),
      (Db.listDueReminderIds, deliverReminder)] do
    let mut cursor : Db.DueCursor := {}
    repeat
      let page ← store.withReadIO (listDue · now cursor)
      if page.isEmpty then break
      for row in page do
        cursor := row
        try
          if let .error err ← deliver store (Db.fromInt64 row.id) now origin then
            failure := some (IO.userError err.msg)
        catch err =>
          failure := some err
  if let some err := failure then throw err

private def routeId (part : String) (action : Nat → IO ApiResult) : IO (Option ApiResult) := do
  match part.toNat? with
  | some id => return some (← action id)
  | none => return none

def dispatch (req : Request) (store : Store) (user : User) : IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["scheduled_messages"] =>
    let result ← store.withReadIO fun db => do
      let ctx ← Db.loadCoreContext db user.id
      let items ← Db.listUserScheduledMessages db user.id
      return ok [(scheduledType, pendingScheduled { ctx with scheduledMessages := items } user.id)]
    return some (.ok result)
  | "POST", ["scheduled_messages"] => return some (← create req store user)
  | "PATCH", ["scheduled_messages", part] => routeId part (update req store user)
  | "DELETE", ["scheduled_messages", part] => routeId part (deleteScheduled store user)
  | "GET", ["reminders"] =>
    let result ← store.withReadIO fun db => do
      let ctx ← Db.loadCoreContext db user.id
      let items ← Db.listUserReminders db user.id
      let targetIds := (items.map (·.messageId)).toList.eraseDups.toArray
      let targetMsgs ← Db.listMessagesByIds db targetIds
      return ok [(reminderType, pendingReminders { ctx with reminders := items, messages := targetMsgs } user.id)]
    return some (.ok result)
  | "POST", ["reminders"] => return some (← createReminder req store user)
  | "DELETE", ["reminders", part] => routeId part (deleteReminder store user)
  | _, _ => return none

end Lip.Scheduled
