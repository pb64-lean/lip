import Lip.Auth
import Lip.Messages

namespace Lip.Scheduled

open Lean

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

private def checkAccount (state : ChatState) (userId : Nat) : Except ApiError Unit := do
  unless (state.user? userId).any (·.active) do
    throw ApiError.unauthorized

private def future (req : Request) (now : Nat) : Except ApiError Nat := do
  let error := { code := "DELIVERY_TIME_NOT_IN_FUTURE", msg := "Delivery time must be in the future" : ApiError }
  let some dueTime := req.nat "scheduled_delivery_timestamp" | throw error
  unless now < dueTime do throw error
  return dueTime

private def findScheduled (state : ChatState) (userId id : Nat) : Except ApiError ScheduledMessage := do
  let some message := state.scheduledMessages.find? (fun item => item.id == id && item.userId == userId) |
    throw (ApiError.notFound "Scheduled message does not exist")
  return message

private def setScheduled (state : ChatState) (item : ScheduledMessage) : ChatState :=
  { state with scheduledMessages := state.scheduledMessages.map (fun old => if old.id == item.id then item else old) }

private def removeScheduled (state : ChatState) (id : Nat) : ChatState :=
  { state with scheduledMessages := state.scheduledMessages.filter (·.id != id) }

private def create (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let now ← unixSeconds
  store.modify fun state => do
    let dueTime ← future req now
    let (_, recipient, topic, content) ← Messages.validateSubmission state req user.id now
    let item : ScheduledMessage := {
      id := state.nextScheduledMessageId
      userId := user.id
      recipient
      topic
      content
      deliveryAt := dueTime
      client := req.client
      readBySender := req.bool "read_by_sender"
    }
    let next := { state with
      scheduledMessages := state.scheduledMessages.push item
      nextScheduledMessageId := item.id + 1 }
    let notice := event scheduledType "add" user.id [(scheduledType, Json.arr #[scheduledJson next item])]
    return (ok [("scheduled_message_id", toJson item.id)], next, #[notice])

private def requestFor (item : ScheduledMessage) : Request :=
  let params := recipientFields item.recipient item.topic item.userId |>.map fun (key, value) =>
    (key, value.getStr?.toOption.getD value.compress)
  { method := "POST", path := ["messages"], params := (("content", item.content) :: params).toArray,
    client := item.client }

private def update (req : Request) (store : Store) (user : User) (id : Nat) : IO ApiResult := do
  let now ← unixSeconds
  store.modify fun state => do
    checkAccount state user.id
    let item ← findScheduled state user.id id
    let changed := ["type", "to", "topic", "content", "scheduled_delivery_timestamp"].filter
      (fun key => (req.param key).isSome)
    if changed.isEmpty then throw (ApiError.badRequest "Nothing to change")
    if changed.contains "type" && !changed.contains "to" then
      throw (ApiError.badRequest "Recipient required when updating type of scheduled message")
    if changed.contains "type" && ["channel", "stream"].contains (req.string "type") && !changed.contains "topic" then
      throw (ApiError.badRequest "Topic required for a scheduled channel message")
    let deliveryAt ← if changed.contains "scheduled_delivery_timestamp" || item.failed then future req now
      else pure item.deliveryAt
    let merged := { requestFor item with params := (requestFor item).params ++ req.params }
    let (_, recipient, topic, content) ← Messages.validateSubmission state merged user.id now
    let item := { item with recipient, topic, content, deliveryAt, failed := false }
    let next := setScheduled state item
    return (ok [], next, #[updateScheduledEvent next item])

private def deleteScheduled (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  store.modify fun state => do
    checkAccount state user.id
    let item ← findScheduled state user.id id
    return (ok [], removeScheduled state item.id, #[removeScheduledEvent item])

private def createReminder (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let now ← unixSeconds
  store.modify fun state => do
    checkAccount state user.id
    let dueTime ← future req now
    let some message := (req.nat "message_id").bind state.message? | throw (ApiError.badRequest "Invalid message(s)")
    unless state.canReadMessage user.id message do throw (ApiError.badRequest "Invalid message(s)")
    let note := (req.string "note").trimAscii.toString
    let maxLength : Nat := (jget state.realmSettings "max_reminder_note_length").getD 1000
    unless note.length <= maxLength do throw (ApiError.badRequest "Reminder note is too long")
    let reminder : Reminder := {
      id := state.nextReminderId
      userId := user.id
      messageId := message.id
      scheduledAt := dueTime
      note
    }
    let next := { state with
      reminders := state.reminders.push reminder
      nextReminderId := reminder.id + 1 }
    let notice := event reminderType "add" user.id [(reminderType, Json.arr #[reminderJson state reminder])]
    return (ok [("reminder_id", toJson reminder.id)], next, #[notice])

private def removeReminder (state : ChatState) (id : Nat) : ChatState :=
  { state with reminders := state.reminders.filter (·.id != id) }

private def deleteReminder (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  store.modify fun state => do
    checkAccount state user.id
    let some reminder := state.reminders.find? (fun item => item.id == id && item.userId == user.id) |
      throw (ApiError.notFound "Reminder does not exist")
    return (ok [], removeReminder state id, #[removeReminderEvent reminder])

private def notificationBot (state : ChatState) (now : Nat) : User × ChatState × Array PendingEvent :=
  match state.users.find? (fun user => user.isBot &&
      (jget user.settings "is_system_bot" : Option Bool).getD false) with
  | some bot => (bot, state, #[])
  | none =>
    let bot : User := {
      id := state.nextUserId
      email := s!"lip-notifications-{state.nextUserId}@lip.invalid"
      fullName := "Notification Bot"
      isBot := true
      joinedAt := now
      settings := Json.mkObj [("is_system_bot", toJson true), ("send_read_receipts", toJson false)]
    }
    let state := { state with users := state.users.push bot, nextUserId := state.nextUserId + 1 }
    let announcement : PendingEvent := {
      data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "add"), ("person", Auth.person bot)]
    }
    (bot, state, #[announcement])

private def deliverReminder (state : ChatState) (reminder : Reminder) (now : Nat) :
    Except ApiError (ChatState × Array PendingEvent) := do
  checkAccount state reminder.userId
  let (bot, state, announcements) := notificationBot state now
  let content := reminderBody state reminder.userId reminder.messageId reminder.note
  let req : Request := {
    method := "POST"
    path := ["messages"]
    client := "Lip"
    params := #[("type", "private"), ("to", (toJson #[reminder.userId]).compress), ("content", content)]
  }
  let (_, state, sent) ← Messages.submit state req bot.id now
  return (removeReminder state reminder.id, announcements ++ sent ++ #[removeReminderEvent reminder])

private def scheduledDue (item : ScheduledMessage) (now : Nat) : Bool :=
  !item.failed && item.deliveryAt <= now

private def reminderDue (item : Reminder) (now : Nat) : Bool := !item.failed && item.scheduledAt <= now

/-- Deliver queued messages and remove completed entries in the same persisted store update. -/
def runDue (store : Store) : IO Unit := do
  let now ← unixSeconds
  let snapshot ← store.read
  if !(snapshot.scheduledMessages.any (scheduledDue · now)) &&
      !(snapshot.reminders.any (reminderDue · now)) then return
  discard <| store.modify fun state => do
    let mut current := state
    let mut events := #[]
    let scheduled := state.scheduledMessages.filter (scheduledDue · now) |>.qsort (·.deliveryAt < ·.deliveryAt)
    for item in scheduled.extract 0 100 do
      let sent := if now <= item.deliveryAt + 600 then
        Messages.submit current (requestFor item) item.userId now item.readBySender
      else .error (ApiError.badRequest "Message could not be sent at the scheduled time")
      match sent with
      | .ok (_, next, published) =>
        current := removeScheduled next item.id
        events := events ++ published ++ #[removeScheduledEvent item]
      | .error _ =>
        let item := { item with failed := true }
        current := setScheduled current item
        events := events.push (updateScheduledEvent current item)
    let reminders := state.reminders.filter (reminderDue · now) |>.qsort (·.scheduledAt < ·.scheduledAt)
    for reminder in reminders.extract 0 100 do
      match deliverReminder current reminder now with
      | .ok (next, published) =>
        current := next
        events := events ++ published
      | .error _ =>
        current := { current with reminders := current.reminders.map (fun item =>
          if item.id == reminder.id then { item with failed := true } else item) }
    return ((), current, events)

private def routeId (part : String) (action : Nat → IO ApiResult) : IO (Option ApiResult) := do
  match part.toNat? with
  | some id => return some (← action id)
  | none => return none

def dispatch (req : Request) (store : Store) (user : User) : IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["scheduled_messages"] => return some (.ok (ok [(scheduledType, pendingScheduled (← store.read) user.id)]))
  | "POST", ["scheduled_messages"] => return some (← create req store user)
  | "PATCH", ["scheduled_messages", part] => routeId part (update req store user)
  | "DELETE", ["scheduled_messages", part] => routeId part (deleteScheduled store user)
  | "GET", ["reminders"] => return some (.ok (ok [(reminderType, pendingReminders (← store.read) user.id)]))
  | "POST", ["reminders"] => return some (← createReminder req store user)
  | "DELETE", ["reminders", part] => routeId part (deleteReminder store user)
  | _, _ => return none

end Lip.Scheduled
