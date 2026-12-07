import Lip.Api
import Lip.Channels
import Lip.Store

open Lip
open Lean (Json toJson)

private def root : User := { id := 1, email := "owner@example.test", fullName := "Owner", role := 100 }
private def bob : User := { id := 2, email := "bob@example.test", fullName := "Bob" }
private def outsider : User := { id := 3, email := "charlie@example.test", fullName := "Charlie" }
private def otherAdmin : User := { id := 4, email := "dave@example.test", fullName := "Dave", role := 200 }
private def chat : ChatState := { users := #[root, bob, outsider, otherAdmin], nextUserId := 5 }

private def ensure (condition : Bool) (msg : String) : IO Unit := do
  unless condition do throw (IO.userError msg)

private def unwrap (result : Except ApiError α) : IO α :=
  result.mapError (fun error => IO.userError s!"{error.status} {error.msg}") |> IO.ofExcept

private def send (store : Store) (user : User) (method : String) (path : List String)
    (params : Array (String × String) := #[]) : IO (Except ApiError Json) := do
  let some result ← Channels.dispatch {method, path, params} store user
    | throw (IO.userError s!"unhandled route {path}")
  return result

private def verify (file : System.FilePath) : IO Unit := do
  let store ← Store.open (some file) chat
  let secondOpen ← (Store.open (some file) chat).toBaseIO
  ensure (!secondOpen.isOk) "database accepted concurrent owner"
  let (_, cursor) ← store.register root.id "root"
  ensure (cursor == -1) "new queue cursor"
  let (_, _) ← store.register outsider.id "outsider"
  let rootWait ← unwrap (← store.pollReady root.id "root" cursor)
  ensure rootWait.events.isEmpty "unexpected initial events"
  let _ ← unwrap (← send store root "POST" ["users", "me", "subscriptions"] #[
    ("subscriptions", "[{\"name\":\"safer\",\"description\":\"Private workspace\"}]"),
    ("invite_only", "true")])
  ensure (← IO.hasFinished rootWait.changed) "event did not wake reader"
  let rootEvents ← unwrap (← store.poll root.id "root" (-1))
  ensure (rootEvents.size == 2) "private create expected stream then subscription event"
  let rootRetry ← unwrap (← store.poll root.id "root" (-1))
  ensure (rootRetry == rootEvents) "events dropped before acknowledgement"
  let rootAfterAck ← unwrap (← store.poll root.id "root" 1)
  ensure rootAfterAck.isEmpty "acknowledged events replayed"
  let outsiders ← unwrap (← store.poll outsider.id "outsider" (-1))
  ensure outsiders.isEmpty "private stream leaked event"
  let get := send store outsider "GET" ["streams", "1"]
  ensure (!(← get).isOk) "outsider read private stream"
  let join := send store outsider "POST" ["users", "me", "subscriptions"]
    #[("subscriptions", "[{\"name\":\"safer\"}]")]
  ensure (!(← join).isOk) "outsider joined private stream"
  let adminJoin := send store otherAdmin "POST" ["users", "me", "subscriptions"]
    #[("subscriptions", "[{\"name\":\"safer\"}]")]
  ensure (!(← adminJoin).isOk) "an administrator acquired private content access without an invitation"

  let (_, _) ← store.register root.id "second-root" { eventTypes := some #["message"] }
  store.publish #[
    { data := Json.mkObj [("type", toJson "typing")], audience := some #[root.id] },
    { data := Json.mkObj [("type", toJson "message"), ("local_message_id", toJson "7.001")],
      audience := some #[root.id], localQueueId := some "root" }]
  let senderEvents ← unwrap (← store.poll root.id "root" 1)
  let otherEvents ← unwrap (← store.poll root.id "second-root" (-1))
  ensure (senderEvents.size == 2 && (jget (α := String) senderEvents[1]! "local_message_id") == some "7.001")
    "sender's queue did not retain the optimistic message identifier"
  ensure (otherEvents.size == 1 && (jget (α := String) otherEvents[0]! "local_message_id").isNone)
    "event filters or queue-specific message identifiers were not honored"

  let early : Lip.Message := {
    id := 1
    senderId := root.id
    recipient := .channel 1
    topic := "Before Bob"
    content := "before"
    timestamp := 1
    deliveredTo := #[root.id]
  }
  let _ ← unwrap (← store.modify fun state => .ok ((), { state with
    messages := #[early]
    nextMessageId := 2 }, #[]))
  let _ ← unwrap (← send store root "POST" ["users", "me", "subscriptions"]
    #[("subscriptions", "[{\"name\":\"safer\"}]"), ("principals", "[2]")])
  let state ← store.read
  let old := state.messages[0]!
  ensure (!state.canReadMessage bob.id old) "new private subscriber can read earlier history"
  let topics ← unwrap (← send store bob "GET" ["users","me","1","topics"])
  ensure ((jget (α := Array Json) topics "topics").getD #[] |>.isEmpty) "topic list leaked private history"
  let _ ← unwrap (← send store bob "PATCH" ["users", "me", "subscriptions", "1"]
    #[("property", "pin_to_top"), ("value", "true")])
  let _ ← unwrap (← send store bob "POST" ["user_topics"] #[("stream_id", "1"),
    ("topic", "Topic after Bob"), ("visibility_policy", "3")])
  ensure (!(← store.poll outsider.id "root" (-1)).isOk) "queue was readable across users"

  let folderPath := ["channel_folders", "1"]
  let createFolder := fun user => send store user "POST" ["channel_folders", "create"]
    #[("name", "Project channels"), ("description", "Channels for a project")]
  ensure (!(← createFolder bob).isOk) "a member created an organization folder"
  let _ ← unwrap (← createFolder root)
  let _ ← unwrap (← send store root "PATCH" ["streams", "1"] #[("folder_id", "1")])
  let archiveFolder := send store root "PATCH" folderPath #[("is_archived", "true")]
  ensure (!(← archiveFolder).isOk) "an occupied channel folder was archived"
  let _ ← unwrap (← send store root "PATCH" ["streams", "1"] #[("folder_id", "null")])
  let _ ← unwrap (← archiveFolder)
  let folders ← unwrap (← send store bob "GET" ["channel_folders"])
  ensure ((jget (α := Array Json) folders "channel_folders").getD #[] |>.isEmpty)
    "an archived folder appeared in an active folder list"

private def verifyLegacy (file : System.FilePath) (source : String) : IO Unit := do
  let snapshot ← IO.ofExcept ((Json.parse source).mapError IO.userError)
  let messages ← IO.ofExcept ((snapshot.getObjValAs? (Array Json) "messages").mapError IO.userError)
  let messages := messages.map fun message => match message with
    | .obj fields => Json.obj (fields.erase "client" |>.erase "deliveredTo")
    | other => other
  let snapshot := snapshot.setObjVal! "messages" (toJson messages)
  let snapshot := match snapshot with
    | .obj fields =>
      Json.obj (fields.erase "channelFolders" |>.erase "defaultChannelIds" |>.erase "scheduledMessages"
        |>.erase "reminders" |>.erase "nextScheduledMessageId" |>.erase "nextReminderId")
    | other => other
  IO.FS.writeFile file snapshot.compress
  let restored ← Store.open (some file) {}
  let chat ← restored.read
  let m := chat.messages[0]!
  ensure (m.client == "API" && m.deliveredTo == #[root.id]) "legacy message migration was incomplete"
  ensure (!chat.canReadMessage bob.id m) "migration exposed protected private history"
  ensure (chat.scheduledMessages.isEmpty && chat.nextScheduledMessageId == 1)
    "legacy snapshot did not receive new state defaults"

private def verifyConcurrent : IO Unit := do
  let store ← Store.open none chat
  let (snapshot, cursor) ← store.register root.id "root"
  ensure (snapshot.nextMessageId == 1 && cursor == -1) "queue and snapshot did not start together"
  let worker : IO Unit := do
    for _ in [:10] do
      let _ ← unwrap (← store.modify fun state =>
        let data := Json.mkObj [("type", toJson "write"), ("message_id", toJson state.nextMessageId)]
        .ok ((), { state with nextMessageId := state.nextMessageId + 1 }, #[{ data }]))
  let tasks ← (List.range 4).mapM fun _ => IO.asTask worker
  for task in tasks do IO.ofExcept task.get
  let finalState ← store.read
  ensure (finalState.nextMessageId == 41) "concurrent commits lost a state change"
  let events ← unwrap (← store.poll root.id "root" (-1))
  let ids := events.filterMap (fun event => jget (α := Nat) event "message_id")
  ensure (ids == (List.range 40).toArray.map (· + 1)) "transactions and events committed out of order"

def main : IO Unit := IO.FS.withTempDir fun path => do
  let file := path / "state.json"
  verify file
  let restored ← Store.open (some file) {}
  let state ← restored.read
  ensure ((state.channel? 1).any (·.subscribers.contains 2)) "channel membership did not persist"
  let settings := (state.subscription? 2 1).map Subscription.settings
  ensure (settings.any (fun json => (jget (α := Bool) json "pin_to_top").getD false)) "subscription settings did not persist"
  ensure ((state.topicPref? 2 1 "topic after bob").any (·.visibilityPolicy == 3)) "topic preference did not persist"
  ensure ((state.channelFolder? 1).any (·.isArchived)) "folder archive state did not persist"
  ensure (!(← restored.poll root.id "root" (-1)).isOk) "a prior process's queue should require registration"
  let source ← IO.FS.readFile file
  verifyLegacy (path / "legacy.json") source
  verifyConcurrent
  let _ ← unwrap (← send restored root "POST" ["users", "me", "subscriptions"] #[
    ("subscriptions", "[{\"name\":\"default channel\"}]"), ("is_default_stream", "true")])
  let current ← restored.read
  let current := current.subscribeToDefaults outsider
  ensure ((current.channel? 2).any (·.subscribers.contains outsider.id)) "new member missed a default channel"
  ensure (!(current.channel? 1).any (·.subscribers.contains outsider.id)) "subscription included a private channel"
  IO.println "Channel, queue, and restart smoke flows passed"
