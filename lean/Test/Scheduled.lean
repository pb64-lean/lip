import Lip.Api
import Lip.Realm
import Lip.Scheduled
import Lip.Store
import Test.PgHelper

open Lean Lip

private def alice : User := { id := 1, email := "alice@example.test", fullName := "Alice" }
private def bob : User := { id := 2, email := "lip-notifications-3@lip.invalid", fullName := "Bob" }
private def base : ChatState := {
  users := #[alice, bob]
  nextUserId := 3
  uploads := #[{
    id := 1, ownerId := 1, path := "/user_uploads/1/report.pdf", fileName := "report.pdf"
    contentType := "application/pdf", size := 42, timestamp := 1 }]
  nextUploadId := 2
  channels := #[{ id := 1, name := "General", subscribers := #[1,2], creatorId := 1 }]
}
private def check (condition : Bool) (label : String) : IO Unit :=
  unless condition do throw (IO.userError label)

private def call (store : Store) (user : User) (method : String) (path : List String)
    (params : Array (String × String) := #[]) (origin : Option String := none) : IO Json := do
  match ← Scheduled.dispatch { method, path, params, origin } store user with
  | some (.ok answer) => return answer
  | some (.error error) => throw (IO.userError s!"{error.msg}: {method} {path}")
  | none => throw (IO.userError s!"Missing route: {method} {path}")

private def arrayFor (value : Json) (key : String) : Array Json :=
  (jget value key).getD #[]

private def verifyScheduledUpload (store : Store) : IO Unit := do
  let now ← unixSeconds
  let link := "[report](/user_uploads/1/report.pdf)"
  let origin := "https://chat.example.test"
  let encoded := "[report](/user%5Fuploads//1/%72eport%2Epdf/?download=1#page)"
  let absolute := s!"[report]({origin}/user_uploads/1/report.pdf?download=1#page)"
  let parenthesized := s!"({origin}/user_uploads/1/report.pdf)"
  let dot := "[report](/user_uploads/1/%2e/report.pdf)"
  let dotDot := "[report](/user_uploads/1/a/%2e%2e/report.pdf)"
  let mut expected := #[]
  for target in [link, encoded, absolute, parenthesized, dot, dotDot] do
    let sent ← call store alice "POST" ["scheduled_messages"] #[
      ("type", "stream"), ("to", "1"), ("topic", "Reports"), ("content", target),
      ("scheduled_delivery_timestamp", toString (now + 60))] (some origin)
    let some (id : Nat) := jget sent "scheduled_message_id" | throw (IO.userError "missing scheduled ID")
    expected := expected.push (id, "Edited " ++ target)
  let .ok () ← store.withTx (fun db => do
    Db.markUploadForDeletion db 1
    return .ok ()) | throw (IO.userError "could not mark report for deletion")
  let otherOrigin := some "https://other.example.test"
  for (id, retained) in expected do
    let path := ["scheduled_messages", toString id]
    let _ ← call store alice "PATCH" path #[("content", retained)]
    let _ ← call store alice "PATCH" path #[("content", retained)] otherOrigin
    let _ ← call store alice "PATCH" path #[("scheduled_delivery_timestamp", toString (now + 120))] otherOrigin
  let before ← store.read
  check (before.scheduledMessages.all fun item => item.origin == some origin && item.deliveryAt == now + 120)
    "cross-host PATCH with unchanged content replaced the scheduling origin or failed to reschedule"
  let .ok () ← store.withTx (fun db => do
    for item in ← Db.listScheduledMessages db do
      Db.upsertScheduledMessage db { item with deliveryAt := now }
    return .ok ()) | throw (IO.userError "could not advance report delivery")
  Scheduled.runDue store
  let after ← store.read
  check (after.messages == before.messages && expected.all fun (id, retained) =>
    after.scheduledMessages.any fun item => item.id == id && item.failed && item.content == retained)
    "delivery published a scheduled message with a now-unavailable upload"

private def verifyMalformedDelivery (url : String) (store : Store) : IO Unit := do
  let now ← unixSeconds
  discard <| Lip.Test.queryRawSql url
    "INSERT INTO lip.scheduled_messages (id, user_id, recipient_kind, channel_id, content, delivery_at)
     VALUES (999, 1, 'channel', NULL, 'malformed', 1);
     INSERT INTO lip.scheduled_messages (id, user_id, recipient_kind, direct_user_ids, content, delivery_at)
     SELECT i, 1, 'direct', ARRAY[[1,2]]::bigint[], 'bad array', 1 FROM generate_series(1000,1100) i"
  let .ok () ← store.withTx (fun db => do
    Db.upsertScheduledMessage db {
      id := ← Db.allocScheduledMessageId db, userId := alice.id, recipient := .channel 1
      topic := "Delivery", content := "valid scheduled", deliveryAt := now }
    Db.upsertReminder db {
      id := ← Db.allocReminderId db, userId := bob.id, messageId := 1, scheduledAt := now
      note := "valid reminder" }
    return .ok ()) | throw (IO.userError "could not seed mixed queues")
  let presence ← Std.Mutex.new (0, {})
  let .ok data ← Realm.register store presence "https://chat.example.test"
      { method := "POST", path := ["register"] } alice
    | throw (IO.userError "malformed scheduled row blocked registration")
  for result in [data, ← call store alice "GET" ["scheduled_messages"]] do
    check ((arrayFor result "scheduled_messages").map (jget (α := String) · "content") ==
      #[some "valid scheduled"]) "malformed row hid valid scheduled messages"
  -- The first 100 IDs are all malformed. The same tick must reach the valid row.
  Scheduled.runDue store
  check (← store.read).reminders.isEmpty "full malformed batch blocked reminders"
  check (← store.read).scheduledMessages.isEmpty "valid scheduled message starved behind quarantined rows"
  let #[rows] ← Lip.Test.queryRawSql url
    "SELECT count(*) = 102 AND bool_and(failed) FROM lip.scheduled_messages WHERE id >= 999"
    | throw (IO.userError "missing malformed scheduled rows")
  check ((rows.get (α := Bool) 0 0).toOption == some true) "malformed recipient still due"
  Scheduled.runDue store
  let saved ← store.read
  check (saved.scheduledMessages.isEmpty && saved.reminders.isEmpty &&
    (saved.messages.filter (·.content == "valid scheduled")).size == 1 &&
    (saved.messages.filter (·.content.endsWith "valid reminder")).size == 1)
    "malformed scheduled row stalled or duplicated a valid delivery"

def main (args : List String) : IO Unit := do
  let databaseUrl ← Lip.Test.parseDatabaseUrl args
  let store ← Store.open databaseUrl base
  try
    let _ ← store.register alice.id "alice"
    let _ ← store.register bob.id "bob"
    let now ← unixSeconds
    let sent ← call store alice "POST" ["scheduled_messages"] #[
      ("type", "stream"), ("to", "1"), ("topic", "Thread"), ("content", "Schedule"),
      ("scheduled_delivery_timestamp", toString (now + 60))]
    check (jget sent "scheduled_message_id" == some 1) "scheduled ID"
    let received ← call store alice "GET" ["scheduled_messages"]
    check ((arrayFor received "scheduled_messages").size == 1) "scheduled GET"
    let outside ← call store bob "GET" ["scheduled_messages"]
    check ((arrayFor outside "scheduled_messages").isEmpty) "scheduled entry visible to Bob"
    let _ ← call store alice "PATCH" ["scheduled_messages", "1"] #[("content", "Edited Schedule")]
    let addLater ← call store bob "POST" ["scheduled_messages"] #[
      ("type", "private"), ("to", "[1]"), ("content", "Will delete"),
      ("scheduled_delivery_timestamp", toString (now + 30))]
    check (jget addLater "scheduled_message_id" == some 2) "second scheduled ID"
    let _ ← call store bob "DELETE" ["scheduled_messages", "2"]
    Scheduled.runDue store
    check ((← store.read).messages.isEmpty) "early send"
    let dueTime ← unixSeconds
    let .ok () ← store.withTx (fun db => do
      for item in ← Db.listScheduledMessages db do
        Db.upsertScheduledMessage db { item with deliveryAt := dueTime }
      return .ok ())
      | throw (IO.userError "could not advance scheduled fixture")
    Scheduled.runDue store
    Scheduled.runDue store
    let state ← store.read
    check (state.messages.size == 1 && state.messages[0]!.content == "Edited Schedule") "dispatch exactly once"
    check (state.scheduledMessages.isEmpty) "queue completion"
    let .ok events ← store.poll bob.id "bob" (-1) | throw (IO.userError "bob queue")
    check ((events.map fun entry => (jget entry "type" : Option String)) ==
      #[some "scheduled_messages", some "scheduled_messages", some "message"]) "scheduled event deliveries"
    let now ← unixSeconds
    let addedReminder ← call store bob "POST" ["reminders"] #[
      ("message_id", "1"), ("note", "My note"), ("scheduled_delivery_timestamp", toString (now + 60))]
    check (jget addedReminder "reminder_id" == some 1) "reminder creation"
    let stateBefore ← store.read
    check ((stateBefore.reminders.map (·.userId)) == #[bob.id]) "owner persistence"
    let dueTime ← unixSeconds
    let .ok () ← store.withTx (fun db => do
      for item in ← Db.listReminders db do
        Db.upsertReminder db { item with scheduledAt := dueTime }
      return .ok ())
      | throw (IO.userError "could not advance reminder fixture")
    Scheduled.runDue store
    let state ← store.read
    check ((state.user? 3).any fun bot => bot.isBot && bot.email != "lip-notifications-3@lip.invalid")
      "bot collided with a reserved-looking user email"
    check (state.messages.size == 2 && state.reminders.isEmpty &&
      state.canReadMessage bob.id state.messages[1]! &&
      !state.canReadMessage alice.id state.messages[1]!) "reminder private delivery"
  finally
    store.close

  let reloaded ← Store.open databaseUrl {}
  try
    let state ← reloaded.read
    check (state.messages.size == 2 && state.scheduledMessages.isEmpty && state.reminders.isEmpty)
      "scheduled deliveries did not persist in PostgreSQL"
    verifyMalformedDelivery databaseUrl reloaded
    verifyScheduledUpload reloaded
    let now ← unixSeconds
    let _ ← reloaded.register bob.id "failed-reminder"
    let .ok () ← reloaded.withTx (fun db => do
      for i in [:101] do
        Db.upsertScheduledMessage db {
          id := ← Db.allocScheduledMessageId db, userId := alice.id, recipient := .channel 1
          topic := "Delivery", content := if i < 100 then "blocked" else "deliver me", deliveryAt := now }
        Db.upsertReminder db {
          id := ← Db.allocReminderId db, userId := bob.id, messageId := 1, scheduledAt := now
          note := if i < 100 then "blocked" else "reminder 101" }
      Db.upsertReminder db {
        id := ← Db.allocReminderId db, userId := bob.id, messageId := 1, scheduledAt := now
        note := "[unavailable](/user_uploads/1/missing.txt)" }
      return .ok ()) | throw (IO.userError "failed to seed queue")
    discard <| Lip.Test.queryRawSql databaseUrl
      "ALTER TABLE lip.messages ADD CONSTRAINT reject_one CHECK (content NOT LIKE '%blocked')"
    try
      let .error err ← (Scheduled.runDue reloaded).toBaseIO | throw (IO.userError "delivery error hidden")
      check (err.toString.contains "reject_one") "unexpected queue failure"
      let saved ← reloaded.read
      let .ok events ← reloaded.poll bob.id "failed-reminder" (-1) | throw (IO.userError "missing reminder queue")
      let some update := events.find? fun e => jget e "type" == some "reminders" && jget e "op" == some "update"
        | throw (IO.userError "missing reminder failure notification")
      check ((saved.reminders.filter (·.failed)).size == 1 &&
        jget (update.getObjValD "reminder") "failed" == some true) "failed reminder persisted or published as pending"
      check ((saved.messages.filter (·.content == "deliver me")).size == 1 &&
        (saved.scheduledMessages.filter fun m => !m.failed && m.content == "blocked").size == 100)
        "retryable failures blocked scheduled message 101 or were not left pending"
      check ((saved.messages.filter (·.content.endsWith "reminder 101")).size == 1 &&
        (saved.reminders.filter fun r => !r.failed && r.note == "blocked").size == 100)
        "retryable failures blocked reminder 101 or were not left pending"
    finally
      discard <| Lip.Test.queryRawSql databaseUrl "ALTER TABLE lip.messages DROP CONSTRAINT reject_one"
  finally
    reloaded.close
  IO.println "Lip scheduling and reminders PostgreSQL smoke passed"
