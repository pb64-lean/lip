import Lip.Api
import Lip.Scheduled
import Lip.Store
import Test.PgHelper

open Lean Lip

private def alice : User := { id := 1, email := "alice@example.test", fullName := "Alice" }
private def bob : User := { id := 2, email := "bob@example.test", fullName := "Bob" }
private def base : ChatState := {
  users := #[alice, bob]
  nextUserId := 3
  channels := #[{ id := 1, name := "General", subscribers := #[1,2], creatorId := 1 }]
}
private def check (condition : Bool) (label : String) : IO Unit :=
  unless condition do throw (IO.userError label)

private def call (store : Store) (user : User) (method : String) (path : List String)
    (params : Array (String × String) := #[]) : IO Json := do
  match ← Scheduled.dispatch { method, path, params } store user with
  | some (.ok answer) => return answer
  | some (.error error) => throw (IO.userError s!"{error.msg}: {method} {path}")
  | none => throw (IO.userError s!"Missing route: {method} {path}")

private def arrayFor (value : Json) (key : String) : Array Json :=
  (jget value key).getD #[]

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
  finally
    reloaded.close
  IO.println "Lip scheduling and reminders PostgreSQL smoke passed"
