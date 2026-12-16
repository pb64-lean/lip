import LipWeb.Model
import LipWeb.Util
import LipWeb.Json
import LipWeb.State
import LipWeb.Update

open Lean LipWeb

private def assertEq [BEq α] [Repr α] (label : String) (actual expected : α) : IO Unit := do
  unless actual == expected do
    throw (IO.userError s!"{label}: expected {repr expected}, got {repr actual}")

private def assertTrue (label : String) (cond : Bool) : IO Unit := do
  unless cond do
    throw (IO.userError s!"{label}: expected true")

def testHashRouting : IO Unit := do
  assertEq "channel hash" (Util.parseHash "#narrow/channel/4-lean-nyc") (some (.channel 4 none))
  assertEq "channel near" (Util.parseHash "#narrow/channel/4-lean-nyc/near/42") (some (.channel 4 (some 42)))
  assertEq "topic hash" (Util.parseHash "#narrow/channel/4-lean/topic/hello%20world")
    (some (.topic 4 "hello world" none))
  assertEq "dm hash" (Util.parseHash "#narrow/dm/5,2-alice") (some (.dm #[2, 5]))
  assertEq "mentions hash" (Util.parseHash "#narrow/is/mentioned") (some .mentions)
  assertEq "saved hash" (Util.parseHash "#narrow/is/starred") (some .saved)
  assertEq "search hash" (Util.parseHash "#narrow/search/lean%204") (some (.search "lean 4"))
  assertEq "drafts hash" (Util.parseHash "#drafts") (some .drafts)
  assertEq "channels hash" (Util.parseHash "#channels/available") (some (.channels "available"))
  assertEq "settings hash" (Util.parseHash "#settings/display") (some .settings)
  let channels : Array Channel := #[{ id := 1, name := "General Chat", subscribed := true }]
  assertEq "format channel hash" (Util.routeHash (.channel 1) channels) "#narrow/channel/1-general-chat"

private def typeDraft (model : Model) (text : String) : Model :=
  (Update.update () model (.composerInput (.observe {
    serial := model.composer.lastObservation + 1, kind := .edit, snapshot := { draft := .text text }
  }))).state

def testScheduleNavigation : IO Unit := do
  let step := Update.update ()
  let base := typeDraft { bootstrapped := true, route := .channel 8 } "Public draft"
  let newMessage := (step base .openNewMessage).state
  let dm := (step newMessage (.addNewMessageRecipient 2)).state
  assertEq "private composer starts empty" (editingText dm.composer) ""
  let thread : ThreadPanelState := {
    panelId := 1, streamId := 7, topic := "Private", composer := textEditing "Thread draft"
  }
  for (model, inThread, expected) in [
      ({ base with route := .channel 7 }, false, ViewRoute.channel 7),
      ({ base with route := .topic 7 "Private" }, false, .topic 7 "Private"),
      (dm, false, .dm #[2]),
      ((step dm (.addNewMessageRecipient 3)).state, false, .dm #[2, 3]),
      ({ base with threadPanel := some thread }, true, .topic 7 "Private")] do
    let model := if inThread then model else typeDraft model "Private draft"
    let opened := (step model (.openScheduleModal inThread)).state
    let back := (step opened (.hashChanged "#narrow/channel/8-public")).state
    assertEq "navigated while scheduling" back.route (.channel 8)
    assertEq "Back restored only the public draft" (editingText back.composer) "Public draft"
    let delayed := (step back (.scheduleDelay 5)).state
    let .scheduleMessage submitted 5 "" := delayed.modal
      | throw (IO.userError "Lost scheduling dialog after navigation")
    assertEq "original schedule destination" submitted.route expected
    assertEq "original schedule draft" (editingText submitted.editor)
      (if inThread then "Thread draft" else "Private draft")
    let sent := step delayed .submitScheduledMessage
    assertEq "one schedule request" sent.plan.directives.length 1
    assertEq "main submission" sent.state.composerSending (!inThread)
    assertEq "thread submission" (sent.state.threadPanel.any (·.sending)) inThread
    let failed := (step sent.state (.messageScheduled submitted 5 (.error (.message "Denied")))).state
    let .scheduleMessage retry 5 "Denied" := failed.modal
      | throw (IO.userError "Lost scheduling destination, delay or error")
    assertEq "retry destination" retry.route expected
    assertEq "retry draft" retry.editor submitted.editor
    assertEq "failure keeps the public draft" (editingText failed.composer) "Public draft"
    if !inThread then
      assertEq "failure keeps the original draft" (editingText (failed.composerAt expected)) "Private draft"
    let retried := step failed .submitScheduledMessage
    assertEq "one retry" retried.plan.directives.length 1
    let done := (step retried.state (.messageScheduled retry 5 (.ok ()))).state
    let .none := done.modal | throw (IO.userError "Scheduling dialog still open after success")
    assertEq "success keeps the public draft" (editingText done.composer) "Public draft"
    if inThread then
      assertEq "success cleared thread" (done.threadPanel.map (editingText ·.composer)) (some "")
    else
      let forward := (step done (.navigate expected)).state
      assertEq "success cleared only the original destination" (editingText forward.composer) ""

def testComposerDestinations : IO Unit := do
  let step := Update.update ()
  let dm := typeDraft { bootstrapped := true, route := .dm #[2] } "Private"
  let opened := (step dm (.openScheduleModal false)).state
  let .scheduleMessage submitted delay _ := opened.modal | throw (IO.userError "Missing DM schedule")
  let pending := (step opened .submitScheduledMessage).state
  let edited := typeDraft pending "Next private draft"
  let back := (step edited (.hashChanged "#narrow/channel/8-public")).state
  assertEq "empty channel stays empty" (editingText back.composer) ""
  let completed := (step back (.messageScheduled submitted delay (.ok ()))).state
  let forward := (step completed (.hashChanged "#narrow/dm/2")).state
  assertEq "newer DM text survives confirmation" (editingText forward.composer) "Next private draft"
  let channel := typeDraft completed "Public"
  let near := (step channel (.navigate (.channel 8 (some 12)))).state
  assertEq "anchor keeps its channel draft" (editingText near.composer) "Public"
  let late := (step near (.uploadDone submitted (.ok "[private](/user_uploads/1/private)"))).state
  assertEq "late DM upload stays out of the channel" (editingText late.composer) "Public"
  assertEq "late DM upload stays in the DM" (editingText (late.composerAt (.dm #[2])))
    "Next private draft\n[private](/user_uploads/1/private)"
  let unaddressed := (step late (.restoreDraft { draftType := "private", content := "Private" })).state
  assertEq "unaddressed draft cannot fall back to a channel" (editingText unaddressed.composer) "Public"
  let restored := (step late (.restoreDraft { draftType := "private", to := #[3, 2], content := "Restored" })).state
  assertEq "restored group uses the same key as browser history" restored.route (.dm #[2, 3])
  assertEq "saved DM restored to its own composer" (editingText restored.composer) "Restored"
  assertEq "restoring a DM preserves the channel draft" (editingText (restored.composerAt (.channel 8))) "Public"

def testThreadComposerSwitch : IO Unit := do
  let step := Update.update ()
  let firstEdit (text : String) : Msg := .threadComposerInput (.observe {
    serial := 1, kind := .edit, snapshot := { draft := .text text }
  })
  let opened := (step { bootstrapped := true, route := .channel 7 } (.openThread 7 "Private" none)).state
  let draft := (step opened (firstEdit "Private draft")).state
  let channel := (step draft (.navigate (.channel 8))).state
  let some before := channel.threadPanel | throw (IO.userError "Private thread closed during navigation")
  assertEq "private draft before switching threads" (editingText before.composer) "Private draft"
  let switched := (step channel (.openThread 8 "Public" none)).state
  let some after := switched.threadPanel | throw (IO.userError "Public thread did not open")
  assertTrue "switching threads allocates a new panel" (after.panelId != before.panelId)
  assertEq "public thread starts empty" (editingText after.composer) ""
  let typed := (step switched (firstEdit "Public reply")).state
  assertEq "public thread contains only its first edit"
    (typed.threadPanel.map (editingText ·.composer)) (some "Public reply")

def testThreadTopicGeneration : IO Unit := do
  assertEq "strip html" (Util.generateThreadTopic "<p>Hello <strong>NYC</strong> Lean!</p>" "Alice" #[])
    "Hello NYC Lean!"
  assertEq "empty fallback" (Util.generateThreadTopic "<p>   </p>" "Alice" #[])
    "Thread from Alice"
  let long := "<p>This is a very long first message in general chat that definitely exceeds fifty characters</p>"
  let generated := Util.generateThreadTopic long "Alice" #[]
  assertEq "truncated length" generated.length 50
  assertTrue "ends with ellipsis" (generated.endsWith "…")
  assertEq "disambiguate 2"
    (Util.generateThreadTopic "<p>Standup</p>" "Alice" #["standup"])
    "Standup (2)"
  assertEq "disambiguate 3"
    (Util.generateThreadTopic "<p>Standup</p>" "Alice" #["Standup", "Standup (2)"])
    "Standup (3)"

def testThreadCollapsing : IO Unit := do
  let msgs : Array LipWeb.Message := #[
    { id := 10, senderId := 1, senderFullName := "Alice", streamId := some 1, subject := "", content := "<p>General 1</p>", timestamp := 100 },
    { id := 11, senderId := 1, senderFullName := "Alice", streamId := some 1, subject := "Lunch", content := "<p>Lunch?</p>", timestamp := 110 },
    { id := 12, senderId := 2, senderFullName := "Bob", streamId := some 1, subject := "lunch", content := "<p>Pizza!</p>", timestamp := 120 },
    { id := 13, senderId := 3, senderFullName := "Carol", streamId := some 1, subject := "Lunch", content := "<p>Tacos!</p>", timestamp := 130 },
    { id := 14, senderId := 2, senderFullName := "Bob", streamId := some 1, subject := "", content := "<p>General 2</p>", timestamp := 140 }
  ]
  let collapsed := State.collapsedChannelFeed msgs
  assertEq "collapsed count" collapsed.size 3
  assertEq "collapsed ids" (collapsed.map (·.id)) #[10, 11, 14]
  let model : Model := { messages := msgs, unreadIds := #[12, 13] }
  let some summary := State.threadSummaryFor model 1 msgs[1]!
    | throw (IO.userError "Expected thread summary")
  assertEq "reply count" summary.replyCount 2
  assertEq "unread count" summary.unreadCount 2
  assertEq "replier ids" summary.replierIds #[2, 3]
  assertEq "no summary for general" (State.threadSummaryFor model 1 msgs[0]!) none

def testMultipartBuilder : IO Unit := do
  let body := Util.buildMultipartFile "BOUND123" "hello.txt" "text/plain" "hi there".toUTF8
  let some s := String.fromUTF8? body | throw (IO.userError "Expected UTF-8 multipart")
  assertTrue "starts with boundary" (s.startsWith "--BOUND123\r\n")
  assertTrue "contains filename" ((s.splitOn "name=\"file\"; filename=\"hello.txt\"").length > 1)
  assertTrue "contains payload" ((s.splitOn "\r\n\r\nhi there\r\n--BOUND123--\r\n").length > 1)

def testEventReduction : IO Unit := do
  let m0 : Model := {
    selfUserId := 1
    route := .channel 1
    channels := #[{ id := 1, name := "general", subscribed := true }]
  }
  let msgEv := Json.mkObj [
    ("id", toJson (0 : Int)),
    ("type", toJson "message"),
    ("flags", toJson #["mentioned"]),
    ("message", Json.mkObj [
      ("id", toJson (100 : Nat)),
      ("sender_id", toJson (2 : Nat)),
      ("sender_full_name", toJson "Bob"),
      ("type", toJson "stream"),
      ("stream_id", toJson (1 : Nat)),
      ("display_recipient", toJson "general"),
      ("subject", toJson ""),
      ("content", toJson "<p>Hello @Alice</p>"),
      ("timestamp", toJson (1700000000 : Nat))
    ])
  ]
  let m1 := State.applyEvent m0 msgEv
  assertEq "message cached" m1.messages.size 1
  assertEq "feed updated" m1.feedMessageIds #[100]
  assertEq "unread added" m1.unreadIds #[100]

  -- Move message into a new thread topic
  let moveEv := Json.mkObj [
    ("id", toJson (1 : Int)),
    ("type", toJson "update_message"),
    ("message_id", toJson (100 : Nat)),
    ("message_ids", toJson #[100]),
    ("stream_id", toJson (1 : Nat)),
    ("orig_subject", toJson ""),
    ("subject", toJson "Hello @Alice"),
    ("edit_timestamp", toJson (1700000010 : Nat))
  ]
  let m2 := State.applyEvent m1 moveEv
  assertEq "moved topic" (m2.messages[0]!.subject) "Hello @Alice"

  -- Reaction add + remove
  let reactAdd := Json.mkObj [
    ("id", toJson (2 : Int)),
    ("type", toJson "reaction"),
    ("op", toJson "add"),
    ("message_id", toJson (100 : Nat)),
    ("emoji_name", toJson "thumbs_up"),
    ("emoji_code", toJson "1f44d"),
    ("reaction_type", toJson "unicode_emoji"),
    ("user_id", toJson (1 : Nat))
  ]
  let m3 := State.applyEvent m2 reactAdd
  assertEq "reaction added" m3.messages[0]!.reactions.size 1

  -- Mark read & star
  let readEv := Json.mkObj [
    ("id", toJson (3 : Int)),
    ("type", toJson "update_message_flags"),
    ("op", toJson "add"),
    ("flag", toJson "read"),
    ("messages", toJson #[100])
  ]
  let m4 := State.applyEvent m3 readEv
  assertEq "unread cleared" m4.unreadIds #[]

  -- Delete message
  let delEv := Json.mkObj [
    ("id", toJson (4 : Int)),
    ("type", toJson "delete_message"),
    ("message_id", toJson (100 : Nat)),
    ("message_ids", toJson #[100])
  ]
  let m5 := State.applyEvent m4 delEv
  assertEq "message deleted" m5.messages.size 0
  assertEq "feed empty" m5.feedMessageIds #[]

  -- Scheduled message add array event
  let schedEv := Json.mkObj [
    ("id", toJson (5 : Int)),
    ("type", toJson "scheduled_messages"),
    ("op", toJson "add"),
    ("scheduled_messages", Json.arr #[Json.mkObj [
      ("scheduled_message_id", toJson (7 : Nat)),
      ("type", toJson "stream"),
      ("to", toJson (1 : Nat)),
      ("topic", toJson ""),
      ("content", toJson "Later note"),
      ("scheduled_delivery_timestamp", toJson (1800000000 : Nat))
    ]])
  ]
  let m6 := State.applyEvent m5 schedEv
  assertEq "scheduled added" m6.scheduledMessages.size 1
  assertEq "scheduled content" (m6.scheduledMessages[0]!.content) "Later note"

def testPartialThreadMoves : IO Unit := do
  let root : LipWeb.Message := {
    id := 1, senderId := 1, senderFullName := "Alice", streamId := some 7, subject := "Private"
  }
  let messages := #[root, { root with id := 2 }, { root with id := 3 }]
  let panel : ThreadPanelState := {
    streamId := 7, topic := "Private", rootMessageId := some 1, messages
    composer := textEditing "Private draft"
  }
  let model : Model := {
    route := .topic 7 "Private", messages, feedMessageIds := #[1, 2, 3], threadPanel := some panel
  }
  let moved (ids : Array Nat) (mode : String) := Json.mkObj [
    ("type", toJson "update_message"), ("message_ids", toJson ids),
    ("stream_id", toJson 7), ("orig_subject", toJson "Private"),
    ("new_stream_id", toJson 8), ("subject", toJson "Public"), ("propagate_mode", toJson mode)
  ]
  for (ids, mode, remaining) in [
      (#[1], "change_one", #[2, 3]), (#[2, 3], "change_later", #[1]),
      (#[1, 2, 3], "change_all", #[])] do
    let after := State.applyEvent model (moved ids mode)
    let some tp := after.threadPanel | throw (IO.userError "Thread closed during move")
    assertEq s!"{mode} draft destination" (tp.streamId, tp.topic) (7, "Private")
    assertEq s!"{mode} draft text" (editingText tp.composer) "Private draft"
    assertEq s!"{mode} thread messages" (tp.messages.map (·.id)) remaining
    assertEq s!"{mode} thread root" tp.rootMessageId remaining[0]?
    assertEq s!"{mode} topic feed" after.feedMessageIds remaining
    assertEq s!"{mode} moved messages" ((after.messages.filter (·.streamId == some 8)).map (·.id)) ids
  let empty := { model with threadPanel := some { panel with composer := textEditing "" } }
  let single := State.applyEvent empty (moved #[2] "change_one")
  assertEq "partial move leaves even an empty composer in its thread" (single.threadPanel.map (·.streamId)) (some 7)
  let all := #[1, 2, 3].foldl (fun m id => State.applyEvent m (moved #[id] "change_all")) empty
  let some tp := all.threadPanel | throw (IO.userError "Lost thread after change_all")
  assertEq "empty panel follows full move" (tp.streamId, tp.topic) (8, "Public")
  assertEq "per-message events preserve full thread" (tp.messages.map (·.id)) #[1, 2, 3]

def testBootstrapUnreadsAndTimezone : IO Unit := do
  let bootJson := Json.mkObj [
    ("csrf_token", toJson "tok"),
    ("realm_name", toJson "Lean Chat in Lean"),
    ("state_data", Json.mkObj [
      ("user_id", toJson (1 : Nat)),
      ("email", toJson "alice@nyc.lean"),
      ("full_name", toJson "Alice Admin"),
      ("subscriptions", Json.arr #[
        Json.mkObj [("stream_id", toJson (1 : Nat)), ("name", toJson "general"), ("creator_id", toJson (1 : Nat)), ("date_created", toJson (1765070000 : Nat))],
        Json.mkObj [("stream_id", toJson (3 : Nat)), ("name", toJson "events")]
      ]),
      ("unread_msgs", Json.mkObj [
        ("streams", Json.arr #[Json.mkObj [("stream_id", toJson (3 : Nat)), ("topic", toJson ""), ("unread_message_ids", toJson #[50])]]),
        ("pms", Json.arr #[Json.mkObj [("other_user_id", toJson (2 : Nat)), ("sender_id", toJson (2 : Nat)), ("unread_message_ids", toJson #[51])]]),
        ("huddles", Json.arr #[Json.mkObj [("user_ids_string", toJson "1,2,3"), ("unread_message_ids", toJson #[52])]]),
        ("mentions", toJson #[50])
      ])
    ])
  ]
  match JsonCodec.decodeBootstrap bootJson with
  | .error e => throw (IO.userError s!"decodeBootstrap failed: {e}")
  | .ok b =>
    let m := State.applyBootstrap {} b ""
    assertEq "unopened channel unread" (State.channelUnreadCount m 3) 1
    assertEq "1:1 dm unread" (State.dmUnreadCount m #[2]) 1
    assertEq "huddle dm unread" (State.dmUnreadCount m #[2, 3]) 1
    assertEq "total dm unreads" (State.totalDmUnreads m) 2
    assertEq "mention unreads" (State.totalMentionUnreads m) 1
    assertEq "channel creator" (m.channels.find? (·.id == 1) |>.bind (·.creatorId)) (some 1)
    let readEv := Json.mkObj [
      ("id", toJson (1 : Int)),
      ("type", toJson "update_message_flags"),
      ("op", toJson "add"),
      ("flag", toJson "read"),
      ("messages", toJson #[52])
    ]
    let m2 := State.applyEvent m readEv
    assertEq "huddle unread cleared" (State.dmUnreadCount m2 #[2, 3]) 0
    assertEq "remaining dm unreads" (State.totalDmUnreads m2) 1
  -- Timezone offset check: 2026-12-07 06:33 UTC -> 1:33 AM at EST (tzOffsetMinutes = 300)
  assertEq "utc formatTime" (Util.formatTime 1796625180 0) "6:33 AM"
  assertEq "est formatTime" (Util.formatTime 1796625180 300) "1:33 AM"

def testOAuthBootstrapAndAvatar : IO Unit := do
  let bootJson := Json.mkObj [
    ("csrf_token", toJson "tok"),
    ("realm_name", toJson "Lean Chat in Lean"),
    ("has_password", toJson false),
    ("oauth_status", Json.mkObj [
      ("google_enabled", toJson true),
      ("identities", Json.arr #[Json.mkObj [
        ("provider", toJson "google"),
        ("issuer", toJson "https://accounts.google.com"),
        ("email", toJson "bill@softshell.ai"),
        ("linked_at", toJson (1765070000 : Nat))
      ]]),
      ("grants", Json.arr #[Json.mkObj [
        ("provider", toJson "google"),
        ("scopes", toJson #["openid", "email", "profile"]),
        ("updated_at", toJson (1765070000 : Nat))
      ]])
    ]),
    ("state_data", Json.mkObj [
      ("user_id", toJson (1 : Nat)),
      ("email", toJson "bill@softshell.ai"),
      ("full_name", toJson "Bill"),
      ("avatar_url", toJson "/avatar/1?v=deadbeef"),
      ("role", toJson (100 : Nat)),
      ("is_owner", toJson true),
      ("is_admin", toJson true),
      ("realm_users", Json.arr #[Json.mkObj [
        ("user_id", toJson (1 : Nat)),
        ("email", toJson "bill@softshell.ai"),
        ("full_name", toJson "Bill"),
        ("avatar_url", toJson "/avatar/1?v=deadbeef"),
        ("role", toJson (100 : Nat)),
        ("is_owner", toJson true),
        ("is_admin", toJson true)
      ]])
    ])
  ]
  match JsonCodec.decodeBootstrap bootJson with
  | .error e => throw (IO.userError s!"decodeBootstrap OAuth failed: {e}")
  | .ok b =>
    let m := State.applyBootstrap {} b ""
    assertEq "hasPassword false" m.hasPassword false
    assertEq "selfRole owner" (State.selfRoleLabel m) (some "Owner")
    assertEq "self avatar URL" (State.userAvatarUrl m 1) "/avatar/1?v=deadbeef"
    assertTrue "google identity linked" ((State.googleIdentity? m).any (·.email == "bill@softshell.ai"))
    assertTrue "google grant decoded" ((State.googleGrant? m).any (·.scopes == #["openid", "email", "profile"]))
    let updateEv := Json.mkObj [
      ("id", toJson (1 : Int)),
      ("type", toJson "realm_user"),
      ("op", toJson "update"),
      ("person", Json.mkObj [
        ("user_id", toJson (1 : Nat)),
        ("email", toJson "bill@softshell.ai"),
        ("full_name", toJson "Bill Peterson"),
        ("avatar_url", toJson "/avatar/1?v=cafebabe"),
        ("role", toJson (100 : Nat)),
        ("is_owner", toJson true),
        ("is_admin", toJson true)
      ])
    ]
    let m2 := State.applyEvent m updateEv
    assertEq "live avatar update" (State.userAvatarUrl m2 1) "/avatar/1?v=cafebabe"
    assertEq "live name update" m2.selfFullName "Bill Peterson"

def testChannelSubscriberCounts : IO Unit := do
  -- 1. never_subscribed with only subscriber_count (e.g., private channel metadata) vs with subscribers array
  let bootJson := Json.mkObj [
    ("csrf_token", toJson "tok"),
    ("realm_name", toJson "Lean Chat in Lean"),
    ("state_data", Json.mkObj [
      ("user_id", toJson (3 : Nat)),
      ("email", toJson "alice@lean.softshell.ai"),
      ("full_name", toJson "Alice"),
      ("subscriptions", Json.arr #[]),
      ("never_subscribed", Json.arr #[
        Json.mkObj [
          ("stream_id", toJson (1 : Nat)),
          ("name", toJson "general"),
          ("description", toJson "General"),
          ("subscriber_count", toJson (2 : Nat)),
          ("subscribers", toJson #[1, 2])
        ],
        Json.mkObj [
          ("stream_id", toJson (2 : Nat)),
          ("name", toJson "secret"),
          ("invite_only", toJson true),
          ("subscriber_count", toJson (4 : Nat))
        ]
      ])
    ])
  ]
  match JsonCodec.decodeBootstrap bootJson with
  | .error e => throw (IO.userError s!"decodeBootstrap channel counts failed: {e}")
  | .ok b =>
    let m := State.applyBootstrap {} b ""
    let ch1 := (State.findChannel m 1).get!
    let ch2 := (State.findChannel m 2).get!
    assertEq "public never_subscribed memberCount" ch1.memberCount 2
    assertEq "public never_subscribed subscribersLoaded" ch1.subscribersLoaded true
    assertEq "count-only never_subscribed memberCount" ch2.memberCount 4
    assertEq "count-only never_subscribed subscribersLoaded" ch2.subscribersLoaded false
    -- Duplicate peer_add does not double count when subscribersLoaded
    let dupPeer := Json.mkObj [
      ("type", toJson "subscription"), ("op", toJson "peer_add"),
      ("stream_ids", toJson #[1]), ("user_ids", toJson #[1])
    ]
    let m1 := State.applyEvent m dupPeer
    assertEq "idempotent peer_add" ((State.findChannel m1 1).get!.memberCount) 2
    -- New peer_add increments
    let addPeer := Json.mkObj [
      ("type", toJson "subscription"), ("op", toJson "peer_add"),
      ("stream_ids", toJson #[1]), ("user_ids", toJson #[4])
    ]
    let m2 := State.applyEvent m1 addPeer
    assertEq "new peer_add increments" ((State.findChannel m2 1).get!.memberCount) 3
    -- Self subscription add then remove updates self membership & count accurately
    let selfAdd := Json.mkObj [
      ("type", toJson "subscription"), ("op", toJson "add"),
      ("subscriptions", Json.arr #[Json.mkObj [
        ("stream_id", toJson (1 : Nat)), ("name", toJson "general"),
        ("subscribers", toJson #[1, 2, 3, 4]), ("subscriber_count", toJson (4 : Nat))
      ]])
    ]
    let m3 := State.applyEvent m2 selfAdd
    assertEq "after self join" ((State.findChannel m3 1).get!.memberCount) 4
    let selfRem := Json.mkObj [
      ("type", toJson "subscription"), ("op", toJson "remove"),
      ("subscriptions", Json.arr #[Json.mkObj [("stream_id", toJson (1 : Nat)), ("name", toJson "general")]])
    ]
    let m4 := State.applyEvent m3 selfRem
    let ch1After := (State.findChannel m4 1).get!
    assertEq "after self leave subscribed false" ch1After.subscribed false
    assertEq "after self leave count decremented" ch1After.memberCount 3
    assertEq "after self leave self removed" (ch1After.subscribers.contains 3) false

def testPresenceEventReduction : IO Unit := do
  let m0 : Model := {
    selfUserId := 1
    users := #[
      { id := 1, email := "alice@nyc.lean", fullName := "Alice" },
      { id := 2, email := "bob@nyc.lean", fullName := "Bob" }
    ]
  }
  -- Backend emits both slim `presences` and legacy `presence.website` (without `aggregated`).
  -- Previously `State.applyEvent` checked `presence` first and defaulted missing `aggregated` to `"active"`.
  let idleEv := Json.mkObj [
    ("id", toJson (10 : Int)),
    ("type", toJson "presence"),
    ("user_id", toJson (2 : Nat)),
    ("email", toJson "bob@nyc.lean"),
    ("presences", Json.mkObj [
      ("2", Json.mkObj [("active_timestamp", toJson (1000 : Nat)), ("idle_timestamp", toJson (1200 : Nat))])
    ]),
    ("presence", Json.mkObj [
      ("website", Json.mkObj [
        ("client", toJson "website"),
        ("status", toJson "idle"),
        ("timestamp", toJson (1200 : Nat)),
        ("pushable", toJson false)
      ])
    ]),
    ("server_timestamp", toJson (1200 : Nat))
  ]
  let m1 := State.applyEvent m0 idleEv
  assertEq "slim idle presence status" (State.userPresenceStatus m1 2) "idle"

  -- Legacy event with only `presence.website` (no `presences`, no `aggregated`)
  let legacyIdleEv := Json.mkObj [
    ("id", toJson (11 : Int)),
    ("type", toJson "presence"),
    ("user_id", toJson (2 : Nat)),
    ("presence", Json.mkObj [
      ("website", Json.mkObj [
        ("client", toJson "website"),
        ("status", toJson "active"),
        ("timestamp", toJson (1300 : Nat))
      ])
    ]),
    ("server_timestamp", toJson (1300 : Nat))
  ]
  let m2 := State.applyEvent m1 legacyIdleEv
  assertEq "legacy website presence status" (State.userPresenceStatus m2 2) "active"

def main : IO Unit := do
  testHashRouting
  testScheduleNavigation
  testComposerDestinations
  testThreadComposerSwitch
  testThreadTopicGeneration
  testThreadCollapsing
  testMultipartBuilder
  testEventReduction
  testPartialThreadMoves
  testBootstrapUnreadsAndTimezone
  testOAuthBootstrapAndAvatar
  testChannelSubscriberCounts
  testPresenceEventReduction
  IO.println "LipWeb.StateTest passed!"
