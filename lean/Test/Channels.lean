import Lip.Api
import Lip.Auth
import Lip.Channels
import Lip.Realm
import Lip.Store
import LipWeb.State
import Test.PgHelper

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

private def verifyRetention (store : Store) : IO Unit := do
  let before := (← store.read).channels
  let create ← send store root "POST" ["channels", "create"]
    #[("name", "temporary"), ("message_retention_days", "30")]
  let edit ← send store root "PATCH" ["streams", "1"]
    #[("description", "changed"), ("message_retention_days", "0")]
  for result in [create, edit] do
    let .error error := result | throw (IO.userError "accepted finite message retention")
    ensure (error.status == 400 && error.msg == "Finite message retention is not supported")
      "wrong rejection for finite retention"
  ensure ((← store.read).channels == before) "rejected retention setting changed channel state"
  let legacy := { before[0]! with settings := Json.mkObj [("message_retention_days", toJson (30 : Nat))] }
  ensure (((Channels.channelJson chat legacy).getObjVal? "message_retention_days").toOption == some .null)
    "channel advertised unenforced legacy retention"
  for policy in ["unlimited", "realm_default"] do
    let _ ← unwrap (← send store root "PATCH" ["streams", "1"] #[("message_retention_days", policy)])
    let result ← unwrap (← send store root "GET" ["streams", "1"])
    let some (stream : Json) := jget result "stream" | throw (IO.userError "missing stream")
    let expected := if policy == "unlimited" then toJson (-1 : Int) else Json.null
    ensure ((stream.getObjVal? "message_retention_days").toOption == some expected)
      s!"invalid retention response for {policy}"

private def verify (databaseUrl : String) : IO Unit := do
  let store ← Store.open databaseUrl chat
  try
    let secondOpen ← (Store.open databaseUrl chat).toBaseIO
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
    let _ ← unwrap (← store.withTx fun db => do
      let id ← Db.allocMessageId db
      Db.upsertMessage db { early with id, renderedContent := "<p>before</p>" }
      return .ok ())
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
    let _ ← unwrap (← store.withTx fun db => do
      for topic in ["Été", "été", "ÉTé"] do
        let id ← Db.allocMessageId db
        Db.upsertMessage db { early with id, topic }
      return .ok ())
    for topic in ["Été", "été"] do
      let _ ← unwrap (← send store bob "POST" ["user_topics"]
        #[("stream_id", "1"), ("topic", topic), ("visibility_policy", "3")])
    let _ ← unwrap (← send store root "POST" ["streams", "1", "delete_topic"] #[("topic_name", "Été")])
    let after ← store.read
    ensure (after.messages.map (·.topic) == #["Before Bob", "été"] &&
      (after.topicPref? 2 1 "été").isSome && (after.topicPref? 2 1 "Été").isNone)
      "topic deletion must fold ASCII case only, including preferences"
    ensure (!(← store.withReadIO fun db => Db.checkTopicExists db 1 "Été" true root.id none))
      "topic existence folded non-ASCII characters"
    verifyRetention store
  finally
    store.close

private def verifyTopicAlias (databaseUrl aliasName : String) (fromList : Bool := false) : IO Unit := do
  Lip.Test.resetLipTables databaseUrl
  let settings := if aliasName == "general chat" then Json.mkObj []
    else Json.mkObj [("empty_topic_display_name", toJson aliasName)]
  let message (id : Nat) (topic : String) : Lip.Message := {
    id, senderId := root.id, recipient := .channel 1, topic, content := "hello", timestamp := id
    deliveredTo := #[root.id, bob.id], flags := #[{ userId := bob.id, flags := #["wildcard_mentioned"] }] }
  let store ← Store.open databaseUrl { chat with
    realmSettings := settings, channels := #[{ id := 1, name := "Public", creatorId := 1, subscribers := #[1, 2] }]
    messages := #[message 1 "", message 2 "General Chat"], nextMessageId := 3 }
  try
    let presence ← Std.Mutex.new (0, {})
    let register : IO LipWeb.Model := do
      let data ← unwrap (← Realm.register store presence "https://chat.example.test"
        { method := "POST", path := ["register"] } bob)
      let .ok bootstrap := LipWeb.JsonCodec.decodeBootstrap data | throw (IO.userError "bad registration")
      return LipWeb.State.applyBootstrap {} bootstrap ""
    let preference (topic policy : String) := send store bob "POST" ["user_topics"]
      #[("stream_id", "1"), ("topic", topic), ("visibility_policy", policy)]
    let deleteTopic (topic : String) := send store root "POST" ["streams", "1", "delete_topic"] #[("topic_name", topic)]
    let padded := s!" {aliasName} "
    let mut live ← register
    ensure (live.emptyTopicDisplayName == aliasName) "registration lost the empty-topic name"
    for (policy, expected) in [("1", #[2]), ("0", #[1, 2])] do
      discard <| unwrap (← preference padded policy)
      let #[ev] ← unwrap (← store.poll bob.id live.queueId live.lastEventId)
        | throw (IO.userError "missing topic preference event")
      ensure (jget ev "type" == some "user_topic" && jget ev "topic_name" == some "")
        "padded alias was not published as the empty topic"
      live := LipWeb.State.applyEvent live ev
      let fresh ← register
      let state ← store.read
      ensure ((state.topicPref? bob.id 1 "").isSome == (policy == "1") && (state.topicPref? bob.id 1 padded).isNone &&
        live.unreadMentionIds == expected && fresh.unreadMentionIds == expected)
        "stored preference, live wildcards and registration disagree"
    discard <| unwrap (← preference " General Chat " "3")
    discard <| unwrap (← preference padded "1")
    let target ← if fromList then do
        let path := ["users", "me", "1", "topics"]
        let topics ← unwrap (← send store root "GET" path)
        let .ok #["General Chat", listed] := LipWeb.JsonCodec.decodeChannelTopics topics
          | throw (IO.userError "expected the named and empty topics")
        ensure (listed == aliasName) "topic listing ignored the configured empty-topic name"
        let raw ← unwrap (← send store root "GET" path #[("allow_empty_topic_name", "true")])
        ensure (LipWeb.JsonCodec.getArr raw "topics" |>.any fun t =>
          jget t "max_id" == some (1 : Nat) && jget t "name" == some "") "raw empty topic missing"
        pure listed
      else pure padded
    discard <| unwrap (← deleteTopic target)
    let after ← store.read
    ensure (after.messages.map (·.topic) == #["General Chat"] && (after.topicPref? bob.id 1 "").isNone &&
      (after.topicPref? bob.id 1 "General Chat").any (·.visibilityPolicy == 3))
      "deleting the alias must remove only empty-topic messages and preferences"
    let limit := String.ofList (List.replicate 60 'a')
    discard <| unwrap (← preference s!" {limit} " "1")
    ensure (((← store.read).topicPref? bob.id 1 limit).isSome && !(← preference (limit ++ "a") "1").isOk &&
      !(← deleteTopic (limit ++ "a")).isOk) "topic length must be checked after trimming"
  finally store.close

private def verifyConcurrent (databaseUrl : String) : IO Unit := do
  Lip.Test.resetLipTables databaseUrl
  let store ← Store.open databaseUrl chat
  try
    let (snapshot, cursor) ← store.register root.id "root"
    ensure (snapshot.nextMessageId == 1 && cursor == -1) "queue and snapshot did not start together"
    let worker : IO Unit := do
      for _ in [:10] do
        let _ ← unwrap (← store.withEventTx fun db => do
          let id ← Db.allocMessageId db
          let data := Json.mkObj [("type", toJson "write"), ("message_id", toJson id)]
          return .ok ((), #[{ data }]))
    let tasks ← (List.range 4).mapM fun _ => IO.asTask worker
    for task in tasks do IO.ofExcept task.get
    let finalState ← store.read
    ensure (finalState.nextMessageId == 41) "concurrent commits lost a state change"
    let events ← unwrap (← store.poll root.id "root" (-1))
    let ids := events.filterMap (fun event => jget (α := Nat) event "message_id")
    ensure (ids == (List.range 40).toArray.map (· + 1)) "transactions and events committed out of order"
  finally
    store.close
  let reloaded ← Store.open databaseUrl {}
  try
    ensure ((← reloaded.read).nextMessageId == 41) "concurrent PostgreSQL commits did not persist"
  finally
    reloaded.close

def main (args : List String) : IO Unit := do
  let databaseUrl ← Lip.Test.parseDatabaseUrl args
  verify databaseUrl
  let restored ← Store.open databaseUrl {}
  try
    let state ← restored.read
    ensure ((state.channel? 1).any (·.subscribers.contains 2)) "channel membership did not persist"
    let settings := (state.subscription? 2 1).map Subscription.settings
    ensure (settings.any (fun json => (jget (α := Bool) json "pin_to_top").getD false)) "subscription settings did not persist"
    ensure ((state.topicPref? 2 1 "topic after bob").any (·.visibilityPolicy == 3)) "topic preference did not persist"
    ensure ((state.channelFolder? 1).any (·.isArchived)) "folder archive state did not persist"
    ensure (!(← restored.poll root.id "root" (-1)).isOk) "a prior process's queue should require registration"
    let _ ← unwrap (← send restored root "POST" ["users", "me", "subscriptions"] #[
      ("subscriptions", "[{\"name\":\"default channel\"}]"), ("is_default_stream", "true")])
    let current ← restored.read
    let _ ← restored.register root.id "signup"
    let member ← unwrap (← Auth.addUser restored (some root.id) "member@example.test" "Member" "member-password")
    let saved ← restored.read
    ensure ((saved.channel? 2).any (·.subscribers.contains member.id) &&
      (saved.subscription? member.id 2).any (·.historyStartId == current.nextMessageId) &&
      (saved.subscription? member.id 1).isNone) "incorrect default subscriptions on signup"
    let notices ← unwrap (← restored.poll root.id "signup" (-1))
    ensure (notices.size == 2 && jget notices[0]! "type" == some "realm_user" &&
      jget notices[1]! "type" == some "subscription" && jget notices[1]! "op" == some "peer_add" &&
      jget notices[1]! "stream_ids" == some #[(2 : Nat)] && jget notices[1]! "user_ids" == some #[member.id])
      "missing or out-of-order signup membership event"
    let current := current.subscribeToDefaults outsider
    ensure ((current.channel? 2).any (·.subscribers.contains outsider.id)) "new member missed a default channel"
    ensure (!(current.channel? 1).any (·.subscribers.contains outsider.id)) "subscription included a private channel"
  finally
    restored.close
  for aliasName in ["general chat", "lobby"] do verifyTopicAlias databaseUrl aliasName
  verifyTopicAlias databaseUrl "lobby" (fromList := true)
  verifyConcurrent databaseUrl
  -- pg_live_test creates a C-locale cluster. Keep the generated schema intact
  -- and repeat the deletion regression with Unicode database defaults.
  let unicodeUrl := databaseUrl.replace "/postgres?" "/lip_unicode?"
  ensure (unicodeUrl != databaseUrl) "expected the pg_live_test postgres URL"
  discard <| Lip.Test.queryRawSql databaseUrl
    "CREATE DATABASE lip_unicode TEMPLATE template0 LOCALE_PROVIDER builtin BUILTIN_LOCALE 'C.UTF-8'"
  try
    let rows ← Lip.Test.queryRawSql unicodeUrl "SELECT lower('Été') = lower('été')"
    let some rs := rows[0]? | throw (IO.userError "missing Unicode collation probe")
    ensure ((rs.get (α := Bool) 0 0).toOption == some true) "fixture must equate non-ASCII case pairs"
    verify unicodeUrl
  finally
    discard <| Lip.Test.queryRawSql databaseUrl "DROP DATABASE lip_unicode"
  IO.println "Channel, queue, and PostgreSQL restart smoke flows passed"
