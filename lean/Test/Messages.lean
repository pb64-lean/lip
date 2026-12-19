import Lip.Api
import Lip.Messages
import Lip.Realm
import Lip.Store
import LipWeb.State
import Test.PgHelper

open Lean Lip

private def alice : User := { id := 1, email := "alice@example.test", fullName := "Alice" }
private def bob : User := { id := 2, email := "bob@example.test", fullName := "Bob" }
private def carol : User := {
  id := 3, email := "carol@example.test", fullName := "Carol"
  settings := Json.mkObj [
    ("alert_words", toJson #["start"]),
    ("muted_users", Json.arr #[Json.mkObj [("id", toJson (1 : Nat)), ("timestamp", toJson (1 : Nat))]])
  ]
}
private def base : ChatState := {
  users := #[alice, bob, carol]
  realmSettings := Json.mkObj [("realm_url", toJson "https://chat.example.test")]
  uploads := #[{
    id := 1, ownerId := 1, path := "/user_uploads/1/chart.png", fileName := "chart.png"
    contentType := "image/png", size := 42, timestamp := 1 }]
  nextUploadId := 2
  channels := #[
    { id := 1, name := "General", subscribers := #[1,2,3], creatorId := 1 },
    { id := 2, name := "Private", isPrivate := true, subscribers := #[1,2], creatorId := 1 }]
}
private def check (condition : Bool) (label : String) : IO Unit :=
  unless condition do throw (IO.userError label)

private def call (store : Store) (user : User) (method : String) (path : List String)
    (params : Array (String × String) := #[]) : IO Json := do
  match ← Messages.dispatch { method, path, params } store user with
  | some (.ok answer) => return answer
  | some (.error error) => throw (IO.userError s!"{error.msg}: {method} {path}")
  | none => throw (IO.userError s!"Missing route: {method} {path}")

private def arrayFor (value : Json) (key : String) : Array Json :=
  (jget value key).getD #[]

private def verifyUploadEdits (store : Store) : IO Unit := do
  let link := "![chart](/user_uploads/1/chart.png)"
  let sent ← call store alice "POST" ["messages"] #[
    ("type", "stream"), ("to", "1"), ("topic", "Charts"),
    ("content", link ++ " [external](https://example.test/user_uploads/1/other.png)")]
  let some (id : Nat) := jget sent "id" | throw (IO.userError "missing message ID")
  let path := ["messages", toString id]
  let some (.error _) ← Messages.dispatch {
    method := "PATCH", path, params := #[("content", "[other](/user_uploads/1/chart.png[extra])")]
  } store alice | throw (IO.userError "edit accepted a missing path sharing a valid upload prefix")
  let .ok () ← store.withTx (fun db => do
    Db.markUploadForDeletion db 1
    return .ok ()) | throw (IO.userError "could not mark chart for deletion")
  let aliasLink := "![chart](https://chat.example.test/user%5Fuploads/1/c%68art.png?size=1#preview)"
  let _ ← call store alice "PATCH" path #[("content", aliasLink)]
  let retained := "Updated caption " ++ link
  let _ ← call store alice "PATCH" path #[("content", retained)]
  let some (.error err) ← Messages.dispatch {
    method := "PATCH", path, params := #[("content", retained ++ " [extra](/user_uploads/1/missing.txt)")]
  } store alice | throw (IO.userError "edit added a missing upload alongside a retained one")
  check (err.status == 400 && ((← store.read).message? id).any (·.content == retained))
    "failed to distinguish retained and newly added upload paths"
  let _ ← call store alice "PATCH" path #[("content", "Removed chart")]
  for target in [link, aliasLink] do
    let some (.error _) ← Messages.dispatch { method := "PATCH", path, params := #[("content", target)] } store alice
      | throw (IO.userError "edit restored a pending upload from message history")

private def verifyThread (store : Store) : IO Unit := do
  for narrow in ["[[\"search\",\"read\"]]", "[[\"channel\",1],[\"search\",\"rEaD\"]]",
      "[[\"channel\",1],[\"topic\",\"Thread\"],[\"search\",\"read\"]]"] do
    let result ← call store alice "GET" ["messages"] #[("narrow", narrow),
      ("anchor", "newest"), ("num_before", "20"), ("num_after", "0")]
    check ((arrayFor result "messages").filterMap (jget (α := Nat) · "id") == #[1, 2])
      s!"substring search missed Thread for {narrow}"
  let split ← call store alice "GET" ["messages"] #[("narrow", "[[\"search\",\"start read\"]]"),
    ("anchor", "newest"), ("num_before", "20"), ("num_after", "0")]
  check ((arrayFor split "messages").filterMap (jget (α := Nat) · "id") == #[1])
    "words split across content and topic were not matched independently"

  let _ ← store.register alice.id "mixed"
  let before := (← store.read).messages
  for mode in ["change_all", "change_later"] do
    let some (.error error) ← Messages.dispatch {
      method := "PATCH", path := ["messages", "1"]
      params := #[("stream_id", "2"), ("propagate_mode", mode), ("content", "edited on move")]
    } store alice | throw (IO.userError s!"{mode} moved another user's message")
    check (error.status == 403 && error.msg == "You do not have permission to move messages between channels")
      s!"wrong rejection for {mode}"
    check ((← store.read).messages == before) s!"{mode} partly committed a rejected move"
  let .ok events ← store.poll alice.id "mixed" (-1) | throw (IO.userError "mixed-author queue")
  check events.isEmpty "rejected move published events"

private def verifyRestrictedMove (databaseUrl : String) : IO Unit := do
  Lip.Test.resetLipTables databaseUrl
  let moderator := { alice with role := 300 }
  let dave : User := { id := 4, email := "dave@example.test", fullName := "Dave" }
  let eve : User := { id := 5, email := "eve@example.test", fullName := "Eve" }
  -- Bob saw both messages at the source but joined the destination late. Carol joined
  -- only the destination, Dave joined both late and Eve left the destination.
  let store ← Store.open databaseUrl {
    users := #[moderator, bob, carol, dave, eve]
    channels := #[
      { id := 1, name := "Source", creatorId := 1, isPrivate := true,
        historyPublicToSubscribers := false, subscribers := #[1, 2, 4, 5] },
      { id := 2, name := "Destination", creatorId := 1, isPrivate := true,
        historyPublicToSubscribers := false, subscribers := #[1, 2, 3, 4] }]
    subscriptions := #[
      { userId := 1, channelId := 1 }, { userId := 1, channelId := 2 },
      { userId := 2, channelId := 1 }, { userId := 2, channelId := 2, historyStartId := 2 },
      { userId := 3, channelId := 2, historyStartId := 2 },
      { userId := 4, channelId := 1, historyStartId := 2 }, { userId := 4, channelId := 2, historyStartId := 2 },
      { userId := 5, channelId := 1, historyStartId := 2 }, { userId := 5, channelId := 2 }]
    messages := #[
      { id := 1, senderId := 2, timestamp := 1, recipient := .channel 1, topic := "Notes",
        content := "private history", deliveredTo := #[1, 2] },
      { id := 2, senderId := 5, timestamp := 2, recipient := .channel 1, topic := "Notes",
        content := "visible", deliveredTo := #[1, 2, 4, 5] }]
    nextMessageId := 3
  }
  try
    for user in [bob, carol, dave, eve] do
      let _ ← store.register user.id user.email
    let _ ← call store moderator "PATCH" ["messages", "2"] #[("stream_id", "2"), ("propagate_mode", "change_all")]
    let state ← store.read
    check (state.messages.size == 2 && state.messages.all (·.recipient == .channel 2))
      "authorized moderator failed to move both authors' messages"
    -- A same-channel rename must not notify the pre-subscription author.
    let _ ← call store moderator "PATCH" ["messages", "1"] #[("topic", "Hidden")]
    let topics ← store.withReadIO fun db => Db.listChannelTopics db 2 false bob.id (some 2)
    let existsHidden ← store.withReadIO fun db => Db.checkTopicExists db 2 "Hidden" false bob.id (some 2)
    check (topics == #[("Notes", 2)] && !existsHidden) "topic queries leaked restricted history to the author"
    for user in [bob, carol, dave] do
      let visible ← call store user "GET" ["messages"] #[("message_ids", "[1,2]")]
      check ((arrayFor visible "messages").filterMap (jget (α := Nat) · "id") == #[2])
        s!"source delivery bypassed destination history for {user.email}"
    let .ok added ← store.poll carol.id carol.email (-1) | throw (IO.userError "destination queue")
    let some (delivered : Json) := added[0]?.bind (jget · "message") | throw (IO.userError "missing delivery")
    check (added.size == 1 && jget delivered "id" == some 2 && jget delivered "stream_id" == some 2 &&
      (arrayFor delivered "edit_history").isEmpty) "destination subscriber received private history"
    let .ok shared ← store.poll dave.id dave.email (-1) | throw (IO.userError "shared queue")
    check (shared.size == 1 && jget shared[0]! "type" == some "update_message" &&
      jget shared[0]! "message_ids" == some #[2] && jget shared[0]! "affected_message_ids" == some #[2])
      "update event leaked private message IDs"
    let some (moved : Json) := jget shared[0]! "message" | throw (IO.userError "move omitted message")
    check (jget moved "id" == some 2 && jget moved "stream_id" == some 2 &&
      jget moved "subject" == some "Notes") "move missing destination metadata"
    let .ok both ← store.poll bob.id bob.email (-1) | throw (IO.userError "boundary queue")
    check (both.size == 2 && jget both[0]! "type" == some "delete_message" &&
      jget both[0]! "message_ids" == some #[1] && jget both[1]! "type" == some "update_message" &&
      jget both[1]! "message_ids" == some #[2] && jget both[1]! "affected_message_ids" == some #[2])
      "history boundary did not change event kind"
    let _ ← call store moderator "PATCH" ["messages", "2"] #[("topic", "Renamed")]
    let .ok removed ← store.poll eve.id eve.email (-1) | throw (IO.userError "source queue")
    check (removed.size == 1 && jget removed[0]! "type" == some "delete_message" &&
      jget removed[0]! "message_ids" == some #[2]) "former subscriber received restricted IDs or updates"
  finally
    store.close

private def verifyHistoricalMove (url : String) : IO Unit := do
  Lip.Test.resetLipTables url
  let store ← Store.open url {
    users := #[alice, bob, carol], nextMessageId := 3
    channels := #[
      { id := 1, name := "Private", creatorId := 1, isPrivate := true,
        historyPublicToSubscribers := false, subscribers := #[1, 2, 3] },
      { id := 2, name := "Public", creatorId := 1, subscribers := #[1, 2, 3] }]
    subscriptions := #[{ userId := 1, channelId := 1 }, { userId := 2, channelId := 1 },
      { userId := 3, channelId := 1, historyStartId := 2 }]
    messages := #[
      { id := 1, senderId := 1, recipient := .channel 1, timestamp := 1, topic := "Notes",
        content := "moved", deliveredTo := #[1, 2] },
      { id := 2, senderId := 1, recipient := .channel 2, timestamp := 2, topic := "Notes",
        content := "public", deliveredTo := #[1, 2, 3] }]
  }
  try
    discard <| call store alice "PATCH" ["messages", "1"] #[("stream_id", "2")]
    for user in [bob, carol] do discard <| store.register user.id user.email
    -- Only the propagated row has a prior stream. Carol joined that stream too late.
    discard <| call store alice "PATCH" ["messages", "2"] #[("topic", "Renamed"), ("propagate_mode", "change_all")]
    for user in [bob, carol] do
      let .ok events ← store.poll user.id user.email (-1) | throw (IO.userError "missing rename queue")
      let some ev := events.find? (fun e => jget e "message_id" == some 1)
        | throw (IO.userError "missing propagated rename")
      let snapshot := ev.getObjValD "message"
      let fetched ← call store user "GET" ["messages", "1"]
      let history := arrayFor snapshot "edit_history"
      check (jget ev "type" == some "update_message" && snapshot == fetched.getObjValD "message" &&
        history.size == (if user.id == bob.id then 2 else 1) &&
        history.filterMap (jget (α := Nat) · "prev_stream") == (if user.id == bob.id then #[1] else #[]))
        s!"wrong private history after public rename for {user.email}"
  finally store.close

private def verifyThreadDestination (url : String) : IO Unit := do
  Lip.Test.resetLipTables url
  let store ← Store.open url {
    users := #[alice, bob], nextMessageId := 45
    channels := #[
      { id := 7, name := "Source", creatorId := 1, subscribers := #[1, 2] },
      { id := 8, name := "Destination", creatorId := 1, subscribers := #[1, 2] }]
    messages := #[
      { id := 43, senderId := 1, recipient := .channel 7, timestamp := 1,
        content := "Q", deliveredTo := #[1, 2] },
      { id := 44, senderId := 1, recipient := .direct #[1, 2], timestamp := 2,
        content := "Private", deliveredTo := #[1, 2] }]
  }
  try
    let path := ["messages", "43"]
    discard <| call store alice "PATCH" path #[("stream_id", "8")]
    let patch ← call store bob "PATCH" path #[("topic", "Q")]
    let row := (← call store bob "GET" path).getObjValD "message"
    check (jget patch "rev" == some 2 && jget patch "stream_id" == some 8 &&
      jget row "stream_id" == some 8 && jget row "subject" == some "Q")
      "topic-only PATCH must report the stream committed after a concurrent move"
    let unchanged ← call store alice "PATCH" path #[("content", "Q")]
    check (jget unchanged "rev" == some 3 && jget unchanged "stream_id" == some 8)
      "unchanged channel edit lost its destination"
    let direct ← call store alice "PATCH" ["messages", "44"] #[("content", "Private edit")]
    check (jget direct "rev" == some 4 && !(direct.getObjVal? "stream_id").isOk)
      "direct message edit returned a stream"
  finally store.close

private def verifyTopicMoves (url : String) (deleteAfterEdit : Bool) : IO Unit := do
  Lip.Test.resetLipTables url
  let messages := (Array.range 200).map fun i =>
    let id := i + 101
    let moving := id >= 150 && id <= 152
    let flags := if id == 151 then #["mentioned"] else #["wildcard_mentioned"]
    { id, senderId := 1, recipient := .channel 1, timestamp := id
      content := if id == 151 then "@**Bob|2** @**Carol|3**" else s!"message {id}"
      topic := if moving then "Source" else "Dest"
      deliveredTo := #[1, 2, 3]
      flags := if moving then #[{ userId := 2, flags }, { userId := 3, flags }] else #[] : Lip.Message }
  let store ← Store.open url {
    users := #[alice, bob, carol], messages, nextMessageId := 301
    channels := #[
      { id := 1, name := "General", creatorId := 1, subscribers := #[1, 2] },
      { id := 2, name := "Muted", creatorId := 1, subscribers := #[1, 2, 3] }]
    subscriptions := #[{ channelId := 2, userId := 2, settings := Json.mkObj [("is_muted", toJson true)] }]
    topicPrefs := #[{ userId := 2, channelId := 1, topic := "DEST", visibilityPolicy := 1, lastUpdated := 1 },
      { userId := 3, channelId := 1, topic := "Dest", visibilityPolicy := 1, lastUpdated := 1 },
      { userId := 3, channelId := 2, topic := "Dest", visibilityPolicy := 1, lastUpdated := 1 }]
  }
  try
    let presence ← Std.Mutex.new (0, {})
    let checkMentions (user : User) (expected : Array Nat) : IO Unit := do
      let .ok data ← Realm.register store presence "https://chat.example.test"
          { method := "POST", path := ["register"] } user | throw (IO.userError "move registration failed")
      let unread := data.getObjValD "unread_msgs"
      let wildcards := (arrayFor unread "streams").flatMap fun entry =>
        (jget (α := Array Nat) entry "wildcard_mention_ids").getD #[]
      check (jget unread "mentions" == some expected && wildcards == #[150, 152])
        "wrong direct or wildcard mentions in muted destination"
    -- Carol left General but can still read her earlier deliveries there.
    for user in [bob, carol] do
      let (before, _) ← store.register user.id user.email
      check (jget (Messages.unreadState before user.id) "mentions" == some #[150, 151, 152])
        "missing source mentions"
    let single ← call store alice "PATCH" ["messages", "150"] #[("topic", "Dest")]
    let group ← call store alice "PATCH" ["messages", "151"] #[("topic", "Dest"), ("propagate_mode", "change_all")]
    for user in [bob, carol] do
      let .ok events ← store.poll user.id user.email (-1) | throw (IO.userError "topic queue missing")
      check (jget single "rev" == some 1 && jget group "rev" == some 2 &&
        events.filterMap (jget (α := Nat) · "rev") == #[1, 2, 2]) "change_all needs one commit revision"
      check (events.size == 3) s!"missing per-message topic moves for {user.email}"
      for ev in events, id in [150, 151, 152] do
        let snapshot := ev.getObjValD "message"
        let fetched ← call store user "GET" ["messages", toString id]
        let flags := if id == 151 then #["mentioned"] else #["wildcard_mentioned"]
        if id != 150 then
          check (jget ev "affected_message_ids" == some #[151, 152])
            s!"change_all omitted siblings for message {id}"
        check (jget ev "type" == some "update_message" && jget ev "message_ids" == some #[id] &&
          jget ev "propagate_mode" == some (if id == 150 then "change_one" else "change_all") &&
          !(ev.getObjVal? "new_stream_id").isOk && jget snapshot "subject" == some "Dest" &&
          jget ev "flags" == some flags && jget snapshot "flags" == some flags &&
          snapshot == fetched.getObjValD "message") s!"topic move lost recipient snapshot for {user.email}"
      checkMentions user #[151]
    discard <| call store alice "PATCH" ["messages", "151"] #[("content", "No mentions")]
    let .ok #[edit] ← store.poll carol.id carol.email 2 | throw (IO.userError "missing retained delivery edit")
    let fetched ← call store carol "GET" ["messages"] #[("message_ids", "[151]")]
    let #[row] := arrayFor fetched "messages" | throw (IO.userError "missing edited delivery")
    check (jget edit "type" == some "update_message" && jget edit "message_id" == some 151 &&
      jget edit "content" == some "No mentions" && edit.getObjValD "rendered_content" == row.getObjValD "content" &&
      jget edit "flags" == some (#[] : Array String) && edit.getObjValD "flags" == row.getObjValD "flags")
      "retained subscriber's live content or flags diverged from GET"
    checkMentions carol #[]
    discard <| call store alice "PATCH" ["messages", "151"] #[("content", "@**Bob|2** @**Carol|3**")]
    let .ok #[added] ← store.poll carol.id carol.email 3 | throw (IO.userError "missing new mention")
    let snapshot := added.getObjValD "message"
    let mentions ← call store carol "GET" ["messages"] #[("message_ids", "[151]"), ("narrow", "[[\"is\",\"mentioned\"]]")]
    let #[fresh] := arrayFor mentions "messages" | throw (IO.userError "missing edited mention")
    check (jget added "type" == some "update_message" && jget snapshot "id" == some 151 &&
      jget snapshot "flags" == some #["mentioned"] && snapshot.getObjValD "content" == fresh.getObjValD "content" &&
      jget snapshot "stream_id" == some 1 && jget snapshot "subject" == some "Dest")
      "a new mention cannot be displayed without a cached message"
    if deleteAfterEdit then
      let live := LipWeb.State.applyEvent { selfUserId := carol.id, route := .mentions } added
      check (live.feedMessageIds == #[151] && LipWeb.State.totalMentionUnreads live == 1)
        "Carol lost the edited mention"
      for method in ["POST", "DELETE"] do
        discard <| call store alice method ["messages", "151", "reactions"] #[("emoji_name", "thumbs_up")]
      discard <| call store alice "DELETE" ["messages", "151"]
      let .ok #[reacted, removed, deleted] ← store.poll carol.id carol.email live.lastEventId
        | throw (IO.userError "missing retained delivery reactions or deletion")
      let reacted := LipWeb.State.applyEvent live reacted
      let removed := LipWeb.State.applyEvent reacted removed
      check ((LipWeb.State.findMessage reacted 151).any (·.reactions.size == 1) &&
        (LipWeb.State.findMessage removed 151).any (·.reactions.isEmpty)) "Carol missed a reaction change"
      let gone := LipWeb.State.applyEvent removed deleted
      check (jget deleted "type" == some "delete_message" && jget deleted "message_ids" == some #[151] &&
        (LipWeb.State.findMessage gone 151).isNone && gone.feedMessageIds.isEmpty && !gone.unreadIds.contains 151)
        "Carol retained a deleted row"
      checkMentions carol gone.unreadMentionIds
      check (LipWeb.State.totalMentionUnreads gone == 0) "Carol retained a deleted mention"
      return
    -- Carol was delivered these messages before leaving the source channel.
    for user in [bob, carol] do discard <| store.register user.id user.email
    for id in [150, 151, 152] do
      discard <| call store alice "PATCH" ["messages", toString id] #[("stream_id", "2")]
    for (user, kind) in [(bob, "update_message"), (carol, "message")] do
      let .ok moved ← store.poll user.id user.email (-1) | throw (IO.userError "missing move queue")
      check (moved.map (jget (α := String) · "type") == #[some kind, some kind, some kind] &&
        moved.map (jget (α := Array String) · "flags") ==
          #[some #["wildcard_mentioned"], some #["mentioned"], some #["wildcard_mentioned"]])
        "move lost recipient mention flags"
      checkMentions user #[151]
    discard <| store.register bob.id "mark-unread"
    for op in ["add", "remove"] do
      discard <| call store bob "POST" ["messages", "flags"] #[
        ("messages", "[150,151]"), ("flag", "read"), ("op", op)]
    let .ok #[_, restored] ← store.poll bob.id "mark-unread" (-1) | throw (IO.userError "missing mark-unread event")
    let details := restored.getObjValD "message_details"
    for (id, direct) in [("150", false), ("151", true)] do
      let detail := details.getObjValD id
      check (jget detail "mentioned" == some direct && jget detail "wildcard_mentioned" == some (!direct))
        s!"mark-unread lost the mention type for {id}"
  finally store.close

private def verifyHistoryPages (url : String) : IO Unit := do
  Lip.Test.resetLipTables url
  let store ← Store.open url { base with nextMessageId := 201 }
  try
    -- A 200-row reload with four full edits per message exceeds the client's 16 MiB limit.
    discard <| Lip.Test.queryRawSql url
      "INSERT INTO lip.messages (id, sender_id, recipient_kind, channel_id, topic, content,
         rendered_content, timestamp, delivered_to, edit_history)
       SELECT i, 1, 'channel', 1, 'Edited', repeat('é', 10000), repeat('é', 10000), i, ARRAY[1,2],
         (SELECT jsonb_agg(jsonb_build_object('user_id', 1, 'timestamp', n,
           'prev_content', repeat(n::text, 10000), 'prev_rendered_content', repeat(n::text, 10000))
           ORDER BY n DESC) FROM generate_series(1,4) n)
       FROM generate_series(1,200) i"
    let fetch (anchor : String) (before after : Nat) (includeAnchor : Bool) : IO (Json × Array Nat) := do
      let page ← call store bob "GET" ["messages"] #[("narrow", "[[\"channel\",1],[\"topic\",\"Edited\"]]"),
        ("anchor", anchor), ("num_before", toString before), ("num_after", toString after),
        ("include_anchor", toString includeAnchor)]
      let rows := arrayFor page "messages"
      let ids := rows.filterMap (jget (α := Nat) · "id")
      check (page.compress.utf8ByteSize <= 4 * 1024 * 1024 && !ids.isEmpty && ids.size == rows.size &&
        rows.all (fun row => (arrayFor row "edit_history").size == 4)) "oversized, empty or incomplete history page"
      return (page, ids)
    let allIds := (Array.range 200).map (· + 1)
    let mut upper := 201
    while upper > 1 do
      let initial := upper == 201
      let (page, ids) ← fetch (if initial then "newest" else toString upper) 200 0 initial
      let first := ids[0]!
      check (ids == allIds.extract (first - 1) (upper - 1) && (!initial || first > 1) &&
        jget page "found_oldest" == some (first == 1) && jget page "found_newest" == some initial)
        "backward pagination skipped or repeated a message, or reported the wrong boundary"
      upper := first
    let (forward, ids) ← fetch "oldest" 0 200 true
    check (ids == allIds.take ids.size && ids.size < 200 && jget forward "found_oldest" == some true &&
      jget forward "found_newest" == some false) "forward page lost the oldest messages"
    let (middle, ids) ← fetch "100" 100 100 true
    check (ids.size > 2 && ids[ids.size / 2]? == some 100 && ids == allIds.extract (ids[0]! - 1) ids.back! &&
      jget middle "found_anchor" == some true && jget middle "found_oldest" == some false &&
      jget middle "found_newest" == some false) "bounded middle page lost its anchor or direction"
    -- Each row fits on its own at about 2.5 MiB. Only a missing readable row signals truncation.
    discard <| Lip.Test.queryRawSql url
      "UPDATE lip.messages SET edit_history = (SELECT jsonb_agg(edit_history->(n % 4)) FROM generate_series(1,130) n)
       WHERE id IN (198,199)"
    for (requested, expected, limited) in [("[198,199]", 198, true), ("[199]", 199, false),
        ("[198,999]", 198, false)] do
      let page ← call store bob "GET" ["messages"] #[("message_ids", requested)]
      let #[row] := arrayFor page "messages" | throw (IO.userError s!"expected one row for {requested}")
      check (page.compress.utf8ByteSize <= 4 * 1024 * 1024 && jget row "id" == some expected &&
        (arrayFor row "edit_history").size == 130 && jget page "history_limited" == some limited)
        s!"wrong explicit ID page or truncation signal for {requested}"
    discard <| Lip.Test.queryRawSql url
      "UPDATE lip.messages SET edit_history = (SELECT jsonb_agg(edit_history->(n % 4)) FROM generate_series(1,220) n)
       WHERE id = 200"
    discard <| call store alice "POST" ["messages"] #[("type", "stream"), ("to", "1"), ("content", "Next")]
    for (requested, limited) in [("[200]", false), ("[200,999999]", false), ("[200,201]", true)] do
      let single ← call store bob "GET" ["messages"] #[("message_ids", requested)]
      let #[row] := arrayFor single "messages" | throw (IO.userError s!"expected one row for {requested}")
      check (single.compress.utf8ByteSize <= 4 * 1024 * 1024 && jget single "history_limited" == some limited &&
        jget row "id" == some 200 && (jget (α := String) row "content").any (·.length == 10000) &&
        (arrayFor row "edit_history").isEmpty) s!"wrong oversized fallback for {requested}"
    let rest ← call store bob "GET" ["messages"] #[("message_ids", "[201]")]
    let #[row] := arrayFor rest "messages" | throw (IO.userError "missing continuation after oversized row")
    check (jget row "id" == some 201 && jget rest "history_limited" == some false &&
      rest.compress.utf8ByteSize <= 4 * 1024 * 1024) "wrong continuation after oversized row"
    let anchored ← call store bob "GET" ["messages"] #[("anchor", "200"), ("num_before", "0")]
    let #[row] := arrayFor anchored "messages" | throw (IO.userError "oversized anchor disappeared")
    check (jget row "id" == some 200 && jget anchored "history_limited" == some true &&
      anchored.compress.utf8ByteSize <= 4 * 1024 * 1024) "oversized anchor lost its history limit"
  finally store.close

private def verifyLargeMove (url : String) : IO Unit := do
  Lip.Test.resetLipTables url
  let store ← Store.open url {
    users := #[alice, bob], nextMessageId := 1701
    channels := #[{ id := 1, name := "General", creatorId := 1, subscribers := #[1, 2] }] }
  try
    discard <| Lip.Test.queryRawSql url
      "INSERT INTO lip.messages (id, sender_id, recipient_kind, channel_id, topic, content,
         rendered_content, timestamp, delivered_to)
       SELECT i, 1, 'channel', 1, 'Large', repeat('x', 10000), repeat('x', 10000), i, ARRAY[1,2]
       FROM generate_series(1,1700) i"
    let presence ← Std.Mutex.new (0, {})
    let register := Realm.register store presence "https://chat.example.test"
      { method := "POST", path := ["register"] } bob
    let .ok old ← register | throw (IO.userError "large move registration failed")
    let some (queue : String) := jget old "queue_id" | throw (IO.userError "no initial queue")
    discard <| call store alice "PATCH" ["messages", "1"] #[("topic", "Dest"), ("propagate_mode", "change_all")]
    let .error err ← store.poll bob.id queue (-1) | throw (IO.userError "oversized move left queue active")
    check (err.code == "BAD_EVENT_QUEUE_ID") "oversized move did not request re-registration"
    let .ok fresh ← register | throw (IO.userError "could not recover after large move")
    let some (replacement : String) := jget fresh "queue_id" | throw (IO.userError "no replacement queue")
    let #[dest] := arrayFor (fresh.getObjValD "unread_msgs") "streams" | throw (IO.userError "partial move")
    check (queue != replacement && jget dest "topic" == some "Dest" &&
      (arrayFor dest "unread_message_ids").size == 1700) "replacement missed the committed move"
    discard <| call store alice "POST" ["messages"] #[
      ("type", "stream"), ("to", "1"), ("topic", "Dest"), ("content", "after recovery")]
    let .ok #[delivered] ← store.poll bob.id replacement (-1) | throw (IO.userError "replacement poll failed")
    check (jget delivered "id" == some 0 && jget (delivered.getObjValD "message") "id" == some 1701)
      "replacement missed next delivery"
  finally store.close

private def verifyPublicMoves (url : String) : IO Unit := do
  Lip.Test.resetLipTables url
  let late := { carol with settings := Json.mkObj [] }
  let gone : User := { id := 4, email := "gone@example.test", fullName := "Gone" }
  let store ← Store.open url {
    users := #[alice, bob, late, gone]
    channels := #[
      { id := 1, name := "Source", creatorId := 1, subscribers := #[1, 2, 4] },
      { id := 2, name := "Destination", creatorId := 1, subscribers := #[1, 2, 3] }]
  }
  try
    let _ ← call store alice "POST" ["messages"] #[("type", "stream"), ("to", "1"), ("content", "moving")]
    for user in [bob, gone, late] do
      let joining := user.id == late.id
      let some (.ok _) ← Channels.dispatch {
        method := if joining then "POST" else "DELETE"
        path := ["users", "me", "subscriptions"]
        params := #[("subscriptions", if joining then "[{\"name\":\"Source\"}]" else "[\"Source\"]")]
      } store user | throw (IO.userError "membership change failed")
    for user in [bob, gone, late] do
      let _ ← store.register user.id user.email
    let presence ← Std.Mutex.new (0, {})
    let checkBootstrap (user : User) (channel : Option Nat) : IO Unit := do
      let .ok data ← Realm.register store presence "https://chat.example.test"
        { method := "POST", path := ["register"] } user | throw (IO.userError "bootstrap failed")
      let unread := data.getObjValD "unread_msgs"
      let streams := arrayFor unread "streams"
      check (jget unread "count" == some channel.toList.length &&
        streams.filterMap (jget (α := Nat) · "stream_id") == channel.toList.toArray &&
        streams.all (fun entry => jget entry "unread_message_ids" == some #[1]))
        s!"wrong bootstrap unreads for {user.email}"
    let eventFor (user : User) (cursor : Int) (kind : String) : IO Json := do
      let .ok #[ev] ← store.poll user.id user.email cursor | throw (IO.userError s!"expected one {kind} for {user.email}")
      check (jget ev "type" == some kind) s!"wrong move event for {user.email}"
      return ev
    checkBootstrap bob (some 1)
    checkBootstrap late none
    checkBootstrap gone (some 1)
    let _ ← call store alice "PATCH" ["messages", "1"] #[("stream_id", "2")]
    for (user, kind) in [(bob, "message"), (late, "update_message")] do
      let ev ← eventFor user (-1) kind
      let msg := ev.getObjValD "message"
      check (jget msg "stream_id" == some 2 && jget msg "flags" == some (#[] : Array String))
        "move omitted recipient unread snapshot"
      checkBootstrap user (some 2)
    discard <| eventFor gone (-1) "delete_message"
    checkBootstrap gone none
    let _ ← call store alice "PATCH" ["messages", "1"] #[("stream_id", "1")]
    discard <| eventFor bob 0 "delete_message"
    let movedBack ← eventFor late 0 "update_message"
    check (jget (movedBack.getObjValD "message") "stream_id" == some 1) "wrong destination on return"
    checkBootstrap bob none
    checkBootstrap late (some 1)
  finally store.close

def main (args : List String) : IO Unit := do
  let databaseUrl ← Lip.Test.parseDatabaseUrl args
  let store ← Store.open databaseUrl base
  try
    let _ ← store.register 1 "alice-local"
    let _ ← store.register 1 "alice-second"
    let _ ← store.register 2 "bob"
    let _ ← store.register 3 "carol"
    let sent ← call store alice "POST" ["messages"] #[
      ("type", "stream"), ("to", "1"), ("topic", ""), ("content", "Flat **start** <script> @**Bob|2**"),
      ("local_id", "1.01"), ("queue_id", "alice-local")]
    check (jget sent "id" == some 1) "send ID"
    let .ok origin ← store.poll 1 "alice-local" (-1) | throw (IO.userError "origin queue")
    check (origin.size == 1 && jget origin[0]! "local_message_id" == some "1.01") "sender local ID"
    let .ok secondary ← store.poll 1 "alice-second" (-1) | throw (IO.userError "other sender queue")
    check ((jget secondary[0]! "local_message_id" : Option String).isNone) "local ID leaks to second queue"
    let .ok got ← store.poll 2 "bob" (-1) | throw (IO.userError "bob queue")
    check (got.size == 1 && (jget got[0]! "flags" : Option (Array String)) == some #["mentioned"]) "mention"
    let .ok muted ← store.poll 3 "carol" (-1) | throw (IO.userError "carol queue")
    let flags : Array String := (jget muted[0]! "flags").getD #[]
    check (muted.size == 1 && flags.contains "read" && flags.contains "has_alert_word")
      "muted sender and alert word flags"
    let loaded ← call store bob "GET" ["messages"] #[
      ("anchor", "newest"), ("num_before", "40"), ("num_after", "0"),
      ("narrow", "[{\"operator\":\"channel\",\"operand\":1},{\"operator\":\"topic\",\"operand\":\"\"}]"),
      ("allow_empty_topic_name", "true")]
    check (jget loaded "snapshot_rev" == some 1 &&
      [origin, secondary, got, muted].all (fun batch => jget batch[0]! "rev" == some 1))
      "all delivery queues must agree with GET"
    let presence ← Std.Mutex.new (0, {})
    let .ok registration ← Realm.register store presence "https://chat.example.test"
        { method := "POST", path := ["register"] } bob | throw (IO.userError "registration failed")
    check (jget registration "snapshot_rev" == some 1) "register revision differs from GET"
    let list := arrayFor loaded "messages"
    check (list.size == 1 && jget list[0]! "subject" == some "") "empty-topic list"
    let messageContent : String := (jget list[0]! "content").getD ""
    check ((messageContent.splitOn "<strong>start</strong>").length == 2 &&
      (messageContent.splitOn "&lt;script&gt;").length == 2) "safe HTML rendering"
    let some (.error noMove) ← Messages.dispatch {
      method := "PATCH", path := ["messages", "1"], params := #[("topic", "general chat")]
    } store bob | throw (IO.userError "reported a thread move to the empty-topic alias")
    check (noMove.status == 400) "wrong no-op topic response"
    let patch ← call store bob "PATCH" ["messages", "1"] #[("topic", "Thread"), ("propagate_mode", "change_one")]
    let _ ← call store bob "POST" ["messages"] #[
      ("type", "stream"), ("to", "1"), ("topic", "Thread"), ("content", "Thread reply")]
    let .ok updates ← store.poll 1 "alice-local" 0 | throw (IO.userError "updates")
    check (updates.size == 2 && jget updates[0]! "type" == some "update_message" &&
      jget updates[0]! "topic" == some "Thread") "thread move event"
    let thread ← call store alice "GET" ["messages"] #[
      ("anchor", "oldest"), ("num_before", "0"), ("num_after", "40"),
      ("narrow", "[[\"channel\",1],[\"topic\",\"Thread\"]]")]
    check ((arrayFor thread "messages").size == 2) "thread list"
    let byId ← call store bob "GET" ["messages"] #[("message_ids", "[1]")]
    check (jget patch "rev" == some 2 && jget updates[0]! "rev" == some 2 &&
      jget updates[1]! "rev" == some 3 && jget thread "snapshot_rev" == some 3 &&
      jget byId "snapshot_rev" == some 3) "PATCH, events and both history paths disagree"
    verifyThread store
    let globalSearch ← call store alice "GET" ["messages"] #[
      ("anchor", "newest"), ("num_before", "20"), ("num_after", "0"),
      ("narrow", "[{\"operator\":\"search\",\"operand\":\"Thread\"}]")]
    check ((arrayFor globalSearch "messages").size == 2) "global search"
    let chanSearch ← call store alice "GET" ["messages"] #[
      ("anchor", "newest"), ("num_before", "20"), ("num_after", "0"),
      ("narrow", "[[\"channel\",1],[\"search\",\"reply\"]]")]
    check ((arrayFor chanSearch "messages").size == 1 &&
      jget (arrayFor chanSearch "messages")[0]! "id" == some 2) "channel search"
    -- Verify rendered_content is persisted directly in PostgreSQL
    let renderedRows ← Lip.Test.queryRawSql databaseUrl "SELECT rendered_content FROM lip.messages WHERE id = 2"
    let renderedHtml := renderedRows[0]?.bind (fun rs => (rs.get (α := String) 0 0).toOption) |>.getD ""
    check (renderedHtml.contains "Thread reply") "rendered_content persisted in PostgreSQL"
    let _ ← call store bob "POST" ["messages", "flags", "narrow"] #[
      ("anchor", "oldest"), ("num_before", "0"), ("num_after", "20"),
      ("include_anchor", "false"), ("narrow", "[[\"is\",\"unread\"]]"), ("op", "add"), ("flag", "read")]
    check (jget (Messages.unreadState (← store.read) bob.id) "count" == some 0) "marked read"
    let _ ← call store alice "POST" ["messages", "1", "reactions"] #[("emoji_name", "thumbs_up")]
    let _ ← call store alice "PATCH" ["messages", "1"] #[("content", "Edited")]
    let edited ← call store carol "GET" ["messages", "1"]
    let editedFlags : Array String := ((edited.getObjVal? "message").toOption.bind (jget · "flags")).getD #[]
    check (editedFlags.contains "read" && !editedFlags.contains "has_alert_word")
      "editing retained read and recalculated alert word flags"
    let history ← call store alice "GET" ["messages", "1", "history"] #[("allow_empty_topic_name", "true")]
    check ((arrayFor history "message_history").size == 3) "edit history"
    let selected ← call store alice "GET" ["messages"] #[("message_ids", "[2,1,1]")]
    check ((arrayFor selected "messages").size == 2) "fetch by ID"
    let invalid := {
      method := "POST"
      path := ["messages"]
      params := #[("type", "stream"), ("to", "[1,2]"), ("content", "Multiple channels")]
    }
    check ((← Messages.dispatch invalid store alice).any (fun result => !result.isOk))
      "a single submission accepted multiple channel recipients"
    let dm ← call store alice "POST" ["messages"] #[
      ("type", "private"), ("to", "[2]"), ("content", "Private DM")]
    check (jget dm "id" == some 3) "DM send"
    let _ ← store.register bob.id "stars"
    for op in ["add", "remove"] do
      discard <| call store bob "POST" ["messages", "flags"] #[
        ("messages", "[2,3]"), ("flag", "starred"), ("op", op)]
    let .ok stars ← store.poll bob.id "stars" (-1) | throw (IO.userError "star queue")
    check (stars.size == 2) "missing star events"
    for ev in stars, op in ["add", "remove"] do
      let details := ev.getObjValD "message_details"
      let stream := details.getObjValD "2"
      let direct := details.getObjValD "3"
      check (jget ev "type" == some "update_message_flags" && jget ev "flag" == some "starred" &&
        jget ev "op" == some op && jget stream "type" == some "stream" &&
        jget stream "stream_id" == some 1 && jget stream "topic" == some "Thread" &&
        jget direct "type" == some "private" && jget direct "user_ids" == some #[1, 2])
        s!"{op} starred lost stream or DM ownership"
    let _ ← call store alice "POST" ["messages"] #[("type", "stream"), ("to", "2"), ("content", "Private channel")]
    let outside ← call store carol "GET" ["messages"] #[("message_ids", "[3,4]")]
    check ((arrayFor outside "messages").isEmpty) "Carol can see private content"
    let _ ← call store alice "DELETE" ["messages", "1", "reactions"] #[("emoji_name", "thumbs_up")]
    let _ ← call store alice "DELETE" ["messages", "1"]
    let gone ← call store bob "GET" ["messages"] #[("message_ids", "[1]")]
    check ((arrayFor gone "messages").isEmpty) "deleted message can be fetched"
  finally
    store.close

  -- Simulate legacy pre-0002 row with empty rendered_content and verify startup backfill
  let _ ← Lip.Test.queryRawSql databaseUrl "UPDATE lip.messages SET rendered_content = '' WHERE id = 2"
  let reloaded ← Store.open databaseUrl {}
  try
    let state ← reloaded.read
    check ((state.message? 1).isNone) "deleted message reappeared after PostgreSQL reload"
    check ((state.message? 2).any fun m => m.content == "Thread reply" && m.renderedContent.contains "Thread reply")
      "thread reply and backfilled rendered_content persisted"
    check ((state.message? 3).any (·.recipient == .direct #[1, 2])) "DM recipient did not persist"
    check ((state.message? 4).any (·.recipient == .channel 2)) "private channel message did not persist"
    let stats ← reloaded.poolStats
    check (stats.configuredSize == 8 && stats.active == 0) "pool stats idle after reads"
    verifyUploadEdits reloaded
  finally
    reloaded.close
  verifyRestrictedMove databaseUrl
  verifyHistoricalMove databaseUrl
  verifyThreadDestination databaseUrl
  verifyTopicMoves databaseUrl true
  verifyTopicMoves databaseUrl false
  verifyPublicMoves databaseUrl
  verifyHistoryPages databaseUrl
  verifyLargeMove databaseUrl
  IO.println "Lip messaging PostgreSQL smoke passed"
