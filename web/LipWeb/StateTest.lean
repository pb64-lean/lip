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
  for route in [ViewRoute.topic 4 "A topic" (some 42), .channel 4 (some 42), .near 42] do
    assertEq "anchored link roundtrip" (Util.parseHash (Util.routeHash route #[])) (some route)
  assertEq "reminder link" (Util.parseHash "#narrow/near/42") (some (.near 42))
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
  let late := (step near (.uploadDone submitted (.ok "[private](/user_uploads/1/private)") [])).state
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
  assertEq "avoid empty-topic alias" (Util.generateThreadTopic "<p>general chat</p>" "Alice" #["General Chat (2)"])
    "general chat (3)"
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
  let collapsed := State.collapsedChannelFeed {} msgs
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
    ("rev", toJson 1), ("type", toJson "message"),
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
    ("rev", toJson 2), ("type", toJson "update_message"),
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
    ("rev", toJson 3), ("type", toJson "reaction"),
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
    ("rev", toJson 4), ("type", toJson "update_message_flags"),
    ("op", toJson "add"),
    ("flag", toJson "read"),
    ("messages", toJson #[100])
  ]
  let m4 := State.applyEvent m3 readEv
  assertEq "unread cleared" m4.unreadIds #[]
  assertEq "mark-read leaves the body revision alone" m4.messageRev[100]? m3.messageRev[100]?

  -- Delete message
  let delEv := Json.mkObj [
    ("id", toJson (4 : Int)),
    ("rev", toJson 5), ("type", toJson "delete_message"),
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
    ("rev", toJson 1), ("type", toJson "update_message"), ("message_ids", toJson ids),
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
      ("rev", toJson 1), ("type", toJson "update_message_flags"),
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

private def messageJson (id streamId : Nat) (content : String) : Json :=
  Json.mkObj [("id", toJson id), ("sender_id", toJson 2), ("stream_id", toJson streamId),
    ("type", toJson "stream"), ("content", toJson content)]

private def feedPage (request : Model) (page : MessagesResponse) : Msg :=
  .feedLoaded request.queueEpoch request.historyRequestGen request.route (.ok page)

private def bothOrders (pending : Model) (a b : Msg) : List Model :=
  let step := Update.update ()
  [(step (step pending a).state b).state, (step (step pending b).state a).state]

private def testNormalizedHistoryRoutes : IO Unit := do
  let step := Update.update ()
  let .ok data := JsonCodec.decodeBootstrap (Json.mkObj [("user_id", toJson 1), ("queue_id", toJson "live")])
    | throw (IO.userError "missing registration for hash routes")
  let base : Model := { selfUserId := 1, bootstrapped := true }
  let row : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 8 }
  let load (hash : String) (m : LipWeb.Message) :=
    let start := (step {} (.bootstrapDone (.ok data) hash 0)).state
    (step start (feedPage start {
      messages := #[m], foundAnchor := true, foundOldest := true, foundNewest := true })).state
  let topic := load "#narrow/channel/8-general/topic/general%20chat/near/43" row
  assertTrue "general chat link resolves its empty-topic anchor"
    (topic.route.anchor? == some 43 && topic.feedError.isEmpty && State.feedMessages topic == #[row])
  assertTrue "general chat alias is normalized on the message too"
    (State.messageMatchesRoute { base with route := .topic 8 "" } { row with subject := " general chat " })
  let named := { row with subject := "General Chat" }
  assertEq "trimming preserves the named topic" (Util.normalizeTopic " General Chat ") named.subject
  let loaded := load "#narrow/channel/8-general/topic/General%20Chat/near/43" named
  assertEq "named General Chat loads its own history" (State.feedMessages loaded) #[named]
  assertTrue "only the exact alias means an empty topic"
    (!State.messageMatchesRoute topic named && !State.messageMatchesRoute loaded row &&
      State.messageMatchesRoute { base with route := .topic 8 " GENERAL CHAT " } named)
  let opened := step loaded (.replyInThread 43)
  assertEq "General Chat opens as a named thread" (opened.state.threadPanel.map (·.topic)) (some "General Chat")
  let settings := Json.mkObj [("empty_topic_display_name", toJson "lobby"), ("user_topics", Json.arr #[
    Json.mkObj [("stream_id", toJson 8), ("topic_name", toJson "lobby"), ("visibility_policy", toJson 1)]])]
  let .ok configured := JsonCodec.decodeBootstrap (Json.mkObj [("state_data", settings)])
    | throw (IO.userError "missing configured registration")
  let lobby := (step {} (.bootstrapDone (.ok configured) "#narrow/channel/8-general/topic/lobby/near/43" 0)).state
  let resolved := (step lobby (feedPage lobby {
    messages := #[row], foundAnchor := true, foundOldest := true, foundNewest := true })).state
  assertTrue "lobby link resolves the empty topic and its preference"
    (State.feedMessages resolved == #[row] && resolved.feedError.isEmpty &&
      resolved.topicPolicies[(8, "")]? == some 1 && !State.messageMatchesRoute resolved named)
  let renewed := (step base (.reRegisterDone (.ok configured))).state
  assertTrue "renewal keeps lobby distinct from named General Chat"
    (State.messageMatchesRoute { renewed with route := .topic 8 "" } { row with subject := " lobby " } &&
      State.messageMatchesRoute { renewed with route := .topic 8 "general chat" } named)
  let root := { row with subject := "lobby", content := "lobby" }
  let generated := step { renewed with messages := #[root] } (.channelTopicsForThread 43 8 (.ok #["lobby"]))
  let [.start _ patch] := generated.plan.directives | throw (IO.userError "missing alias PATCH")
  let .request (.inl op) _ := patch.task | throw (IO.userError "missing alias request")
  assertTrue "thread generation avoids the configured alias"
    ((String.fromUTF8? op.request.body).any (·.contains ("topic=" ++ Util.urlEncode "lobby (2)")))

  for (model, subject, route) in [(base, "General Chat", ViewRoute.topic 8 "General Chat"),
      (base, " general chat ", .channel 8), (lobby, " lobby ", .channel 8),
      (lobby, "General Chat", .topic 8 "General Chat"), (lobby, "general chat", .topic 8 "general chat")] do
    let restored := (step model (.restoreDraft { to := #[8], topic := subject, content := "draft" })).state
    assertEq "restored draft destination" (restored.route, restored.composerRoute) (route, route)
    let [.start _ send] := (step restored .sendMainMessage).plan.directives | throw (IO.userError "missing send")
    let .request (.inl op) _ := send.task | throw (IO.userError "missing draft request")
    let expected := if route == .channel 8 then "" else subject
    assertEq "restored draft sends to its original topic" (String.fromUTF8? op.request.body)
      (some (Util.encodeForm [("type", "stream"), ("to", "8"), ("topic", expected), ("content", "draft")]))
  for (hash, participants, others) in [("#narrow/dm/1,2", #[1, 2], #[2]), ("#narrow/dm/1", #[1], #[1])] do
    let dm := { row with msgType := "private", streamId := none, senderId := others[0]!, dmUserIds := participants }
    let loaded := load hash dm
    assertEq s!"{hash} loads the whole conversation" (State.feedMessages loaded) #[dm]
    assertEq s!"{hash} uses canonical recipients" loaded.route (.dm others)
    assertEq s!"{hash} also works on hash change" (step base (.hashChanged hash)).state.route loaded.route
    assertTrue s!"{hash} matches a self-inclusive route"
      (State.messageMatchesRoute { base with route := .dm participants } dm)
  let self := (step (step base .openNewMessage).state (.addNewMessageRecipient 1)).state
  let peer := (step self (.addNewMessageRecipient 2)).state
  assertEq "picker keeps a self-DM" self.route (.dm #[1])
  assertEq "picker and composer omit self when a peer is selected" (peer.route, peer.composerRoute)
    (.dm #[2], .dm #[2])

private def testHistory : IO Unit := do
  let step := Update.update ()
  let route := ViewRoute.channel 8
  let start := (step { queueId := "live", selfUserId := 1 } (.navigate route)).state
  let event := Json.mkObj [("id", toJson 0), ("rev", toJson 1), ("type", toJson "message"),
    ("message", messageJson 2 8 "live")]
  let poll := step start (.pollDone (.ok #[event]))
  assertTrue "poll plan valid" poll.plan.validate.isOk
  let first : LipWeb.Message := { id := 1, senderId := 2, senderFullName := "Bob", streamId := some 8, content := "old" }
  let page : MessagesResponse := { messages := #[first], foundAnchor := false, foundOldest := true, foundNewest := true }
  let arrived := (step poll.state (feedPage start page)).state
  assertEq "delayed history plus live" arrived.feedMessageIds #[1, 2]
  assertEq "acknowledged cursor" arrived.lastEventId 0
  let edit := Json.mkObj [("id", toJson 1), ("rev", toJson 2), ("type", toJson "update_message"),
    ("message_id", toJson 1), ("rendered_content", toJson "edited")]
  let deleted := Json.mkObj [("id", toJson 2), ("rev", toJson 3), ("type", toJson "delete_message"), ("message_id", toJson 2)]
  let changed := (step poll.state (.pollDone (.ok #[edit, deleted, event]))).state
  let stale := { page with messages := #[first, { first with id := 2 }] }
  let done := (step changed (feedPage start stale)).state
  assertEq "stale history respects deletion" done.feedMessageIds #[1]
  assertEq "stale history respects uncached edit" (done.messages.map (·.content)) #["edited"]
  assertEq "history cannot rewind cursor" done.lastEventId 2
  assertEq "replay did not change unread state" done.unreadIds #[]
  let moved := Json.mkObj [("rev", toJson 1), ("type", toJson "update_message"), ("message_id", toJson 27),
    ("stream_id", toJson 7), ("new_stream_id", toJson 8), ("message", messageJson 27 8 "moved")]
  let dest := State.applyEvent { route, unreadIds := #[27], unreadStreamEntries := #[(7, #[27])] } moved
  assertEq "uncached move in destination" ((State.visibleFeedMessages dest).map (·.id)) #[27]
  assertEq "uncached move unread at source" (State.channelUnreadCount dest 7) 0
  assertEq "uncached move unread at destination" (State.channelUnreadCount dest 8) 1
  assertEq "unread ID survives move" dest.unreadIds #[27]

private def taskFor (plan : Web.Plan Api.AppEffects Msg) (key : String) : IO (Web.Task Api.AppEffects Msg) := do
  assertTrue s!"valid plan for {key}" plan.validate.isOk
  for directive in plan.directives do
    if let .start name fetch := directive then
      if name.value == key then return fetch.task
  throw (IO.userError s!"missing {key}")

private def readKeys (plan : Web.Plan Api.AppEffects Msg) : List String :=
  (plan.keys.map (·.value)).filter fun key => key.startsWith "mark-read" || key.startsWith "mark-thread-read"

private def assertRead (plan : Web.Plan Api.AppEffects Msg) (key : String) (ids : Array Nat) : IO Unit := do
  assertEq "exactly one auto-read with the expected key" (readKeys plan) [key]
  let .request (.inl op) _ ← taskFor plan key | throw (IO.userError s!"missing {key} request")
  assertEq s!"{key} marks only the expected IDs" (String.fromUTF8? op.request.body)
    (some (Util.encodeForm [("messages", (toJson ids).compress), ("flag", "read"), ("op", "add")]))

private def retryHistory (plan : Web.Plan Api.AppEffects Msg) (key anchor : String) (includeAnchor : Bool) :
    IO (Web.Task Api.AppEffects Msg) := do
  let .request (.inl op) reply ← taskFor plan key | throw (IO.userError s!"missing {key} request")
  let params := s!"anchor={anchor}&num_before=200&num_after=0&include_anchor={includeAnchor}&"
  assertTrue "initial history window" (op.request.url.contains params)
  let retry := reply (.error (.responseLimit op.client.responseByteLimit))
  let .request (.inl smaller) _ := retry | throw (IO.userError s!"missing {key} retry")
  assertEq "only the requested count changes" smaller.request.url (op.request.url.replace "num_before=200" "num_before=100")
  return retry

private def testQueueRecovery : IO Unit := do
  let step := Update.update ()
  let old : LipWeb.Message := { id := 1, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "Dest" }
  let tp : ThreadPanelState := {
    panelId := 7, streamId := 8, topic := "Dest", composer := textEditing "unsent reply"
    messages := #[old], rootMessageId := some 1, loading := false, loadingRoot := true
    prunedMovedIds := #[2], panelLeftRev := .ofList [(2, 99)], panelReturnRev := .ofList [(2, 100)]
    historyRequestGen := 3, historyAnchor := some 1, historyChanges := #[Json.null] }
  let original := typeDraft {
    bootstrapped := true, queueId := "expired", lastEventId := 45, route := .channel 8
    queueSnapshotRev := 100, messageRev := .ofList [(1, 101)], starredRev := .ofList [(1, 101)]
    deletedRev := .ofList [(2, 102)], deletedScopes := .ofList [(2, #[(.global, 102)])]
    absentRev := .ofList [(2, #[(.global, 102)])]
    completeTopicSnapshots := .ofList [((8, "dest"), #[(101, #[1])])]
    messages := #[old], feedMessageIds := #[1], feedLoad := .initial, threadPanel := some tp
  } "unsent post"
  let .request (.inl op) poll ← taskFor (step original .pollRetryTick).plan "events-poll"
    | throw (IO.userError "missing poll request")
  let .pure failed := poll (.error (.responseLimit op.client.responseByteLimit))
    | throw (IO.userError "missing response limit failure")
  let disconnected := step original failed
  assertTrue "oversized poll replaces queue without retrying cursor" (disconnected.state.queueId.isEmpty &&
    disconnected.plan.keys.map (·.value) == ["reregister"])
  let stale : MessagesResponse := { messages := #[old], foundAnchor := true, foundNewest := true, foundOldest := true }
  let late := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok stale)
  let pending := (step disconnected.state late).state
  assertTrue "old history rejected during reconnect" (pending.messages.isEmpty &&
    pending.threadPanel.any (fun t => t.loading && t.messages.isEmpty))
  let .request (.inl _) register ← taskFor disconnected.plan "reregister" | throw (IO.userError "no registration")
  let body := Json.mkObj [("queue_id", toJson "fresh"), ("snapshot_rev", toJson 5), ("last_event_id", toJson (-1 : Int))]
  let .pure registered := register (.ok { status := 200, body := body.compress.toUTF8 })
    | throw (IO.userError "no registration result")
  let replacement := step pending registered
  let fresh := replacement.state
  assertTrue "replacement invalidated both histories" (fresh.queueSnapshotRev == 5 && fresh.messageRev.isEmpty &&
    fresh.starredRev.isEmpty && fresh.deletedRev.isEmpty && fresh.deletedScopes.isEmpty && fresh.absentRev.isEmpty &&
    fresh.completeTopicSnapshots.isEmpty && fresh.historyRequestGen > original.historyRequestGen &&
    fresh.feedLoading && fresh.feedMessageIds.isEmpty && fresh.messages.isEmpty && fresh.threadPanel.any fun t =>
      t.historyRequestGen > tp.historyRequestGen && t.rootMessageId.isNone && t.historyAnchor.isNone &&
      t.prunedMovedIds.isEmpty && t.panelLeftRev.isEmpty && t.panelReturnRev.isEmpty &&
      t.historyChanges.isEmpty && t.messages.isEmpty && t.loading && !t.loadingRoot)
  let .request (.inl _) feed ← retryHistory replacement.plan "load-feed" "newest" true
    | throw (IO.userError "no feed reload")
  let .request (.inl request) load ← retryHistory replacement.plan "load-thread" "newest" true
    | throw (IO.userError "no thread reload")
  assertTrue "reload open destination" (request.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 8 "Dest")).compress))
  let staleFeed := feedPage original stale
  let clean := (step (step fresh staleFeed).state late).state
  assertTrue "old feed and thread rejected" (clean.messages.isEmpty && clean.feedLoading)
  let moved := (messageJson 3 8 "moved while offline").setObjValAs! "subject" "Dest"
  let body := Json.mkObj [("snapshot_rev", toJson 5), ("messages", Json.arr #[moved]), ("found_oldest", toJson false)]
  let .pure feedLoaded := feed (.ok { status := 200, body := body.compress.toUTF8 }) | throw (IO.userError "no feed page")
  let .pure loaded := load (.ok { status := 200, body := body.compress.toUTF8 }) | throw (IO.userError "no thread page")
  let newer := State.replaceQueue clean "newer"
  let ignored := (step (step newer feedLoaded).state loaded).state
  assertTrue "retried pages cannot cross a queue replacement" (ignored.messages.isEmpty && ignored.feedLoading &&
    ignored.threadPanel.any (fun t => t.loading && t.messages.isEmpty))
  let page := step (step clean feedLoaded).state loaded
  assertTrue "bounded reload keeps its generations and anchors" (page.state.queueEpoch == fresh.queueEpoch &&
    page.state.historyRequestGen == fresh.historyRequestGen && page.state.feedHistoryAnchor == some 3 &&
    !page.state.feedFoundOldest && !page.state.feedLoading && page.state.feedError.isEmpty &&
    page.state.threadPanel.any fun t => t.historyAnchor == some 3 && !t.foundOldest &&
      some t.historyRequestGen == fresh.threadPanel.map (·.historyRequestGen))
  let .request (.inl _) root ← taskFor page.plan "load-thread-root" | throw (IO.userError "no root request")
  let waiting := (step page.state (.threadRootLoaded tp.panelId tp.historyRequestGen (.ok stale))).state
  assertTrue "old root cannot finish new root request" (waiting.threadPanel.any fun t =>
    t.loadingRoot && t.messages.map (·.id) == #[3])
  let earlierPage := Json.mkObj [("snapshot_rev", toJson 5), ("messages", Json.arr #[moved.setObjValAs! "id" 2])]
  let rootPage := earlierPage.setObjValAs! "found_newest" false
  let .pure rootLoaded := root (.ok { status := 200, body := rootPage.compress.toUTF8 }) | throw (IO.userError "no root")
  let ready := (step waiting rootLoaded).state
  let .request (.inl op) resume ← taskFor replacement.plan "events-poll" | throw (IO.userError "no new poll")
  assertTrue "poll new cursor" (op.request.url.contains "queue_id=fresh&last_event_id=-1")
  let delivery := Json.mkObj [("id", toJson 0), ("rev", toJson 6), ("type", toJson "message"), ("message", moved.setObjValAs! "id" 4)]
  let body := Json.mkObj [("events", Json.arr #[delivery])]
  let .pure delivered := resume (.ok { status := 200, body := body.compress.toUTF8 }) | throw (IO.userError "no poll result")
  let done := (step ready delivered).state
  assertTrue "recovered thread, drafts and next delivery" (done.lastEventId == 0 &&
    editingText done.composer == "unsent post" && done.threadPanel.any fun t =>
      t.messages.map (·.id) == #[2, 3, 4] && t.rootMessageId == some 2 && !t.loadingRoot &&
      editingText t.composer == "unsent reply")
  let mut current := done
  for (action, key) in [(Msg.loadOlderFeed, "load-feed"), (.loadEarlierThread, "load-thread")] do
    let earlier := step current action
    let .request (.inl _) reply ← retryHistory earlier.plan key "3" false | throw (IO.userError "no earlier page")
    let .pure older := reply (.ok { status := 200, body := earlierPage.compress.toUTF8 }) | throw (IO.userError "no history")
    current := (step earlier.state older).state
  assertTrue "earlier retries use the page boundary even with a separate root and live delivery"
    (current.feedMessageIds == #[2, 3, 4] && current.feedHistoryAnchor == some 2 && current.feedFoundOldest &&
      current.threadPanel.any fun t => t.messages.map (·.id) == #[2, 3, 4] && t.historyAnchor == some 2 && t.foundOldest)

private def testNearHistoryLimit : IO Unit := do
  let step := Update.update ()
  let start := step {} (.navigate (.near 42))
  let mut task ← taskFor start.plan "load-feed"
  for n in [100, 50, 25, 12, 6, 3, 1] do
    let .request (.inl op) reply := task | throw (IO.userError "missing near retry")
    assertTrue "near retry stays centered" (op.request.url.contains
      s!"anchor=42&num_before={n}&num_after={n}&include_anchor=true")
    let .pure offline := reply (.error (.network "offline")) | throw (IO.userError "retried a network failure")
    assertEq "ordinary history failure" (step start.state offline).state.feedError "offline"
    task := reply (.error (.responseLimit op.client.responseByteLimit))
  let .pure failed := task | throw (IO.userError "retried the minimum window")
  let done := (step start.state failed).state
  assertTrue "size error at minimum window is terminal" (!done.feedLoading && done.feedHistoryAnchor.isNone &&
    done.feedError == Api.failureText .payloadLimit)

private def testDelayedPreviews : IO Unit := do
  let step := Update.update ()
  let .ok data := JsonCodec.decodeBootstrap (Json.mkObj [
      ("user_id", toJson 1), ("queue_id", toJson "live"),
      ("recent_private_conversations", Json.arr #[Json.mkObj [
        ("user_ids", toJson #[2]), ("max_message_id", toJson 17)]])])
    | throw (IO.userError "DM bootstrap")
  let start := step {} (.bootstrapDone (.ok data) "#narrow/dm/2-bob" 0)
  assertTrue "preview request started" (start.plan.keys.any (·.value == "dm-previews"))
  let old : LipWeb.Message := {
    id := 17, senderId := 2, senderFullName := "Bob", msgType := "private", dmUserIds := #[1, 2], content := "old"
  }
  let page : MessagesResponse := { snapshotRev := 10, messages := #[old], foundAnchor := true, foundNewest := true, foundOldest := true }
  let delayed := Msg.dmPreviewsLoaded start.state.queueEpoch start.state.previewGen [] (.ok page)
  let fresh := { old with content := "edited", lastEditTimestamp := some 20, flags := #["read"] }
  let editedPage := feedPage start.state { page with snapshotRev := 20, messages := #[fresh] }
  let preview := Msg.dmPreviewsLoaded start.state.queueEpoch start.state.previewGen [] (.ok { page with snapshotRev := 20, messages := #[fresh] })
  for (a, b) in [(delayed, editedPage), (editedPage, delayed), (feedPage start.state page, preview)] do
    let done := (step (step start.state a).state b).state
    assertEq "newer snapshot wins across feed and preview requests" (State.feedMessages done) #[fresh]
  let search := (step {} (.bootstrapDone (.ok data) "#narrow/search/edited" 0)).state
  let hit := { fresh with matchContent := some "<b>edited</b>" }
  let result := feedPage search { page with snapshotRev := 21, messages := #[hit] }
  let changed := { fresh with content := "changed", lastEditTimestamp := some 22 }
  for (rev, row, expected) in [(21, fresh, hit), (22, fresh, hit), (22, changed, changed)] do
    let plain := Msg.dmPreviewsLoaded search.queueEpoch search.previewGen [] (.ok {
      page with snapshotRev := rev, messages := #[row] })
    for done in bothOrders search result plain do
      assertTrue "the DM preview completed during search" (done.route == .search "edited" && done.dmPreviewChanges.isNone)
      assertEq s!"DM preview at {rev} keeps highlights only for unchanged content" (State.feedMessages done) #[expected]
  let cached := (step start.state editedPage).state
  let older := Json.mkObj [("rev", toJson 19), ("type", toJson "update_message"), ("message_id", toJson 17),
    ("edit_timestamp", toJson 19), ("rendered_content", toJson "earlier"), ("flags", toJson #["mentioned"])]
  let delivery := Json.mkObj [("rev", toJson 10), ("type", toJson "message"), ("message", Json.mkObj [
    ("id", toJson 17), ("type", toJson "private"), ("sender_id", toJson 2), ("content", toJson "original"),
    ("display_recipient", Json.arr #[Json.mkObj [("id", toJson 2)], Json.mkObj [("id", toJson 1)]])])]
  let kept := State.applyEvents cached #[older, delivery]
  assertTrue "original delivery and older edit cannot undo the newer DM edit"
    (State.feedMessages kept == #[fresh] && kept.unreadIds.isEmpty)
  let read := (step (State.applyEvents start.state #[delivery, older]) editedPage).state
  assertTrue "later read DM history also confirms the read after delivery"
    (State.feedMessages read == #[fresh] && read.unreadIds.isEmpty && read.unreadDmEntries.isEmpty &&
      read.unreadMentionIds.isEmpty)
  let first := (step { selfUserId := 1 } (.navigate (.dm #[2]))).state
  let history := feedPage first { page with snapshotRev := 20, messages := #[fresh] }
  let arrived := (step first history).state
  let sidebar (id : Nat) : Array RecentDm := #[{ userIds := #[2], maxMessageId := id }]
  assertEq "first edited DM in history creates a sidebar entry" arrived.recentDms (sidebar 17)
  let newer := (step { first with recentDms := sidebar 18 } history).state
  assertEq "older DM history cannot rewind the sidebar" newer.recentDms (sidebar 18)
  for (recent, expected) in [(arrived.recentDms, 17), (#[], 17), (sidebar 16, 17), (sidebar 18, 18)] do
    let done := (step { arrived with recentDms := recent } (.pollDone (.ok #[delivery]))).state
    assertEq "delayed first DM keeps the edit" (State.feedMessages done) #[fresh]
    assertEq "delayed delivery keeps the latest sidebar ID" done.recentDms (sidebar expected)
  let unread (users : Array Nat) := Json.mkObj [("rev", toJson 21), ("type", toJson "update_message_flags"),
    ("messages", toJson #[17]), ("flag", toJson "read"), ("op", toJson "remove"),
    ("message_details", Json.mkObj [("17", Json.mkObj [("type", toJson "private"), ("user_ids", toJson users)])])]
  let other := State.applyEvent cached (unread #[1, 3])
  assertTrue "DM details override a different cached participant set"
    (other.unreadDmEntries == #[("3", #[17])] && State.dmUnreadCount other #[2] == 0 &&
      State.findMessage other 17 == some fresh)
  let matching := State.applyEvent cached (unread #[2, 1, 2])
  assertTrue "normalized DM participants match the cached row"
    (matching.unreadDmEntries == #[("2", #[17])] && (State.findMessage matching 17).any (·.flags.isEmpty))
  let edit := Json.mkObj [("id", toJson 1), ("rev", toJson 20), ("type", toJson "update_message"),
    ("message_id", toJson 17), ("rendered_content", toJson "edited")]
  let delete := Json.mkObj [("id", toJson 2), ("rev", toJson 21), ("type", toJson "delete_message"), ("message_id", toJson 17)]
  for cached in [false, true] do
    let pending := if cached then (step start.state (feedPage start.state page)).state else start.state
    let edited := (step pending (.pollDone (.ok #[edit]))).state
    let done := (step edited delayed).state
    assertEq "preview preserves live edit" ((State.dmPreviewMessage done #[2]).map (·.content)) (some "edited")
    assertEq "preview cannot rewind cursor" done.lastEventId 1
    assertTrue "preview tracking finished" done.dmPreviewChanges.isNone
    let deleted := (step edited (.pollDone (.ok #[delete]))).state
    let gone := (step deleted delayed).state
    assertTrue "deleted preview absent" (gone.messages.isEmpty && (State.dmPreviewMessage gone #[2]).isNone)
    assertEq "deletion remains acknowledged" gone.lastEventId 2
    let removed := State.applyEvent done delete
    assertTrue "delete invalidates cached preview" (State.dmPreviewMessage removed #[2]).isNone
  let incoming := Json.mkObj [("rev", toJson 21), ("type", toJson "message"), ("message", Json.mkObj [
    ("id", toJson 18), ("type", toJson "private"), ("sender_id", toJson 2), ("content", toJson "new"),
    ("display_recipient", Json.arr #[Json.mkObj [("id", toJson 1)], Json.mkObj [("id", toJson 2)]])])]
  let latest := (step (State.applyEvent start.state incoming) delayed).state
  assertEq "new delivery supersedes delayed preview" ((State.dmPreviewMessage latest #[2]).map (·.id)) (some 18)
  let .request (.inl _) reply ← taskFor start.plan "dm-previews" | throw (IO.userError "missing DM preview")
  let .pure offline := reply (.error (.network "offline")) | throw (IO.userError "missing preview failure")
  let failed := (step start.state offline).state
  assertTrue "failed preview releases tracking" failed.dmPreviewChanges.isNone

  for deleted in [true, false] do
    let previous := if deleted then old else { old with id := 16 }
    let original := { start.state with
      recentDms := #[{ userIds := #[2], maxMessageId := previous.id }], messages := #[previous] }
    let pending := (step original (.pollDone (.error .badEventQueue))).state
    let late := Msg.dmPreviewsLoaded original.queueEpoch original.previewGen [] (.ok { page with messages := #[previous] })
    let waiting := (step { pending with messages := #[] } late).state
    assertTrue "disconnected queue cannot install previews" (waiting.messages.isEmpty &&
      waiting.queueEpoch > original.queueEpoch)
    let registered := { data with queueId := "new", recentDms := #[{ userIds := #[2], maxMessageId := 16 }] }
    let replacement := step pending (.reRegisterDone (.ok registered))
    assertTrue "replacement revalidates cached DM" (replacement.plan.keys.any (·.value == "dm-previews") &&
      (State.dmPreviewMessage replacement.state #[2]).isNone)
    let newQueue := (step replacement.state late).state
    let staleFeed := feedPage original { page with messages := #[previous] }
    let clean := (step newQueue staleFeed).state
    assertTrue "old preview and feed leave new request intact" (clean.dmPreviewChanges.isSome && clean.messages.isEmpty)
    let fresh := { old with id := 16, content := if deleted then "previous" else "edited offline" }
    let done := (step clean (.dmPreviewsLoaded clean.queueEpoch clean.previewGen [] (.ok { page with messages := #[fresh] }))).state
    assertEq "reconnected preview reflects current registration"
      ((State.dmPreviewMessage done #[2]).map fun m => (m.id, m.content)) (some (16, fresh.content))

private def testPreviewBatches : IO Unit := do
  let step := Update.update ()
  let ids := (Array.range 1103).map (· + 10000)
  let recent : Array RecentDm := ids.map fun id => { userIds := #[id], maxMessageId := id }
  let .ok data := JsonCodec.decodeBootstrap (Json.mkObj [("user_id", toJson 1), ("queue_id", toJson "new")])
    | throw (IO.userError "missing registration")
  let original : Model := {
    queueId := "old", selfUserId := 1, recentDms := recent
    messages := ids.map fun id => { id, senderId := id, senderFullName := "Peer", msgType := "private", content := "stale" } }
  let replacement := step original (.reRegisterDone (.ok { data with recentDms := recent }))
  assertTrue "registration evicted stale DMs" replacement.state.messages.isEmpty
  let edit := Json.mkObj [("id", toJson 0), ("rev", toJson 1), ("type", toJson "update_message"),
    ("message_id", toJson 11101), ("rendered_content", toJson "live edit")]
  let delete := Json.mkObj [("id", toJson 1), ("rev", toJson 2), ("type", toJson "delete_message"), ("message_id", toJson 11102)]
  for live in [false, true] do
    let mut pending := replacement
    for start in [0:ids.size:100] do
      let .request (.inl op) reply ← taskFor pending.plan "dm-previews"
        | throw (IO.userError "missing preview GET")
      for directive in pending.plan.directives do
        if let .start _ fetch := directive then
          if let .request (.inl http) _ := fetch.task then
            assertTrue "bounded request target" (http.request.url.utf8ByteSize < 8192)
      let batch := ids.extract start (start + 100)
      let encoded := Util.urlEncode (toJson batch).compress
      assertTrue "exact preview batch" (op.request.method == "GET" &&
        op.request.url.startsWith ("/json/messages?message_ids=" ++ encoded ++ "&"))
      let rows := batch.map fun id => Json.mkObj [
        ("type", toJson "private"), ("id", toJson id), ("sender_id", toJson id), ("content", toJson "fresh"),
        ("display_recipient", Json.arr #[Json.mkObj [("id", toJson 1)], Json.mkObj [("id", toJson id)]])]
      if start == 0 then
        let limited := Json.mkObj [("messages", Json.arr (rows.take 40)), ("history_limited", toJson true)]
        let .pure first := reply (.ok { status := 200, body := limited.compress.toUTF8 })
          | throw (IO.userError "missing bounded preview response")
        let .request (.inl next) _ ← taskFor (step pending.state first).plan "dm-previews"
          | throw (IO.userError "missing preview continuation")
        assertTrue "byte-limited previews resume at the first omitted ID"
          (next.request.url.contains (Util.urlEncode (toJson (ids.extract 40 140)).compress))
      let body := Json.mkObj [("messages", Json.arr rows)]
      let .pure loaded := reply (.ok { status := 200, body := body.compress.toUTF8 })
        | throw (IO.userError "missing batch response")
      let current := if live && start == 0 then (step pending.state (.pollDone (.ok #[edit, delete]))).state
        else pending.state
      for newer in [{ current with queueEpoch := current.queueEpoch + 1 },
          { current with previewGen := current.previewGen + 1 }] do
        let ignored := step newer loaded
        assertTrue "stale batch cannot populate, finish or advance previews"
          (ignored.plan.directives.isEmpty && ignored.state.messages.size == start && ignored.state.dmPreviewChanges.isSome)
      pending := step current loaded
    let done := pending.state
    assertTrue "all preview requests complete" (pending.plan.directives.isEmpty && done.dmPreviewChanges.isNone)
    assertEq "every current preview populated" (done.messages.map (·.id)) (if live then ids.pop else ids)
    assertEq "edit survived later batches" ((State.dmPreviewMessage done #[11101]).map (·.content))
      (some (if live then "live edit" else "fresh"))
    assertEq "deleted preview not resurrected" (State.dmPreviewMessage done #[11102]).isNone live

private def testHistoryAnchor : IO Unit := do
  let step := Update.update ()
  let msg (id : Nat) : LipWeb.Message := {
    id, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "Dest", content := "message"
  }
  let latest : MessagesResponse := {
    messages := (Array.range 200).map (fun i => msg (i + 101))
    foundAnchor := true, foundNewest := true, foundOldest := false
  }
  let moved := Json.mkObj [("rev", toJson 1), ("type", toJson "update_message"), ("message_id", toJson 1),
    ("stream_id", toJson 7), ("new_stream_id", toJson 8),
    ("message", (messageJson 1 8 "message").setObjValAs! "subject" "Dest")]
  let start := (step {} (.navigate (.channel 8))).state
  let feed := (step start (feedPage start { latest with snapshotRev := 20 })).state
  let pending := (step feed .loadOlderFeed).state
  let older := feedPage pending { latest with
    snapshotRev := 21, foundOldest := true, foundNewest := false
    messages := (Array.range 100).map fun i => msg (i + 1) }
  let live := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 21), ("type", toJson "message"),
    ("message", messageJson 301 8 "live")]])
  for done in bothOrders pending older live do
    assertEq "older page never suppresses delivery 301" done.feedMessageIds ((Array.range 301).map (· + 1))
    assertEq "older page advances only its side" (done.feedOldestRev, done.feedNewestRev) (21, 20)
    assertEq "live delivery leaves both server anchors unchanged"
      (done.feedHistoryAnchor, done.newestHistoryAnchor) (some 1, some 300)
  let feed := (step start (feedPage start { latest with snapshotRev := 20, foundNewest := false })).state
  let pending := (step feed .loadNewerHistory).state
  let newer := feedPage pending { latest with snapshotRev := 21, messages := #[msg 301] }
  for done in bothOrders pending newer (.pollDone (.ok #[moved.setObjValAs! "rev" 21])) do
    assertEq "newer page cannot hide a live move below the initial range" done.feedMessageIds[0]? (some 1)
    assertEq "newer page advances only its side" (done.feedOldestRev, done.feedNewestRev) (20, 21)
  for route in [ViewRoute.channel 8, .topic 8 "Dest"] do
    for before in [true, false] do
      let start := (step {} (.navigate route)).state
      let finish := fun model => (step model (feedPage start latest)).state
      let loaded := if before then finish (State.applyEvent start moved) else State.applyEvent (finish start) moved
      assertEq "early move visible" loaded.feedMessageIds[0]? (some 1)
      let older := step loaded .loadOlderFeed
      let [.start _ fetch] := older.plan.directives | throw (IO.userError "missing earlier fetch")
      let .request (.inl op) _ := fetch.task | throw (IO.userError "no earlier HTTP request")
      assertTrue "contiguous anchor" (op.request.url.contains "?anchor=101&" &&
        op.request.url.contains "include_anchor=false")
      -- Exercise both a snapshot containing the moved row and one omitting it.
      let earlier := { latest with foundOldest := true, messages :=
        (Array.range 100).filterMap fun i => if i == 0 && before then none else some (msg (i + 1)) }
      let done := (step older.state (feedPage older.state earlier)).state
      assertEq "all pages joined exactly once" done.feedMessageIds ((Array.range 300).map (· + 1))
      assertEq "older page preserves newest boundary" done.newestHistoryAnchor (some 300)
      assertEq "cache has no duplicate moved row" done.messages.size 300

private def testNewerHistory : IO Unit := do
  let step := Update.update ()
  let start := (step {} (.navigate (.near 42))).state
  let centered : MessagesResponse := {
    messages := #[41, 42, 43].map fun id => { id, senderId := 2, senderFullName := "Bob", streamId := some 8 }
    foundAnchor := true, foundOldest := true, foundNewest := false
  }
  let loaded := (step start (feedPage start centered)).state
  let delivery := Json.mkObj [("rev", toJson 1), ("type", toJson "message"), ("message", messageJson 47 8 "live")]
  let live := step loaded (.pollDone (.ok #[delivery]))
  assertEq "visible live row beyond gap" live.state.feedMessageIds #[41, 42, 43, 47]
  assertTrue "live delivery leaves gap in view" (!live.state.feedFoundNewest &&
    live.state.newestHistoryAnchor == some 43 && !live.plan.keys.any (·.value == "scroll-feed"))
  let mut current := live.state
  for (anchor, ids, last) in [(43, #[44, 45], false), (45, #[46, 47], true)] do
    let pending := step current .loadNewerHistory
    assertTrue "only one request for the gap" (pending.state.feedLoad == .newer &&
      (step pending.state .loadNewerHistory).plan.directives.isEmpty)
    let .request (.inl op) reply ← taskFor pending.plan "load-feed" | throw (IO.userError "no forward request")
    assertTrue "forward window starts after the contiguous boundary" (op.request.url.contains
      s!"anchor={anchor}&num_before=0&num_after=200&include_anchor=false")
    let .request (.inl smaller) finish := reply (.error (.responseLimit op.client.responseByteLimit))
      | throw (IO.userError "no forward retry")
    assertEq "retry only shrinks the forward window" smaller.request.url
      (op.request.url.replace "num_after=200" "num_after=100")
    let body := Json.mkObj [("messages", Json.arr (ids.map fun id => messageJson id 8 "page")),
      ("found_oldest", toJson false), ("found_newest", toJson last)]
    let .pure response := finish (.ok { status := 200, body := body.compress.toUTF8 })
      | throw (IO.userError "no forward response")
    let edit := Json.mkObj [("rev", toJson 2), ("type", toJson "update_message"), ("message_id", toJson ids[0]!),
      ("rendered_content", toJson "edited")]
    let waiting := State.applyEvent pending.state edit
    for stale in [{ waiting with queueEpoch := waiting.queueEpoch + 1 },
        { waiting with historyRequestGen := waiting.historyRequestGen + 1 }] do
      let ignored := (step stale response).state
      assertTrue "stale forward page ignored" (ignored.feedLoad == .newer && ignored.feedChanges.size == 1 &&
        ignored.feedMessageIds == current.feedMessageIds && ignored.newestHistoryAnchor == some anchor)
    current := (step waiting response).state
    assertTrue "forward page advances only its own boundary" (current.feedFoundNewest == last &&
      current.newestHistoryAnchor == ids.back? && current.feedFoundOldest && current.feedHistoryAnchor == some 41)
    assertEq "in-flight edit wins on forward page" ((State.findMessage current ids[0]!).map (·.content)) (some "edited")
  assertEq "recovered all intermediate and live messages" current.feedMessageIds #[41, 42, 43, 44, 45, 46, 47]
  assertEq "no duplicates in cache" (current.messages.map (·.id)) current.feedMessageIds
  assertTrue "pagination finished" (!current.feedLoading && current.feedChanges.isEmpty &&
    (step current .loadNewerHistory).plan.directives.isEmpty)
  let start := (step {} (.navigate (.channel 8 (some 200)))).state
  let window (lo count rev : Nat) : MessagesResponse := {
    snapshotRev := rev, foundAnchor := true, foundOldest := false, foundNewest := false
    messages := (Array.range count).map fun i => { id := lo + i, senderId := 2, senderFullName := "", streamId := some 8 } }
  let loaded := (step start (feedPage start (window 100 201 20))).state
  let pending := (step loaded .loadNewerHistory).state
  let poll := Msg.pollDone (.ok #[Json.mkObj [
    ("rev", toJson 21), ("type", toJson "message"), ("message", messageJson 501 8 "live")]])
  let initial := window 100 201 21
  for snapshotRev in [21, 22] do
    for done in bothOrders start (feedPage start { initial with snapshotRev }) poll do
      assertEq "centered page keeps a concurrent live delivery" done.feedMessageIds
        ((initial.messages.map (·.id)).push 501)
      assertEq "only the centered page sets the anchors" (done.feedHistoryAnchor, done.newestHistoryAnchor)
        (some 100, some 300)
      assertEq "live delivery does not fill the gap" (done.feedRevAt 501) 0
  let move := Json.mkObj [("type", toJson "update_message"), ("rev", toJson 21), ("message_id", toJson 99),
    ("stream_id", toJson 7), ("new_stream_id", toJson 8), ("message", messageJson 99 8 "moved")]
  for done in bothOrders start (feedPage start initial) (.pollDone (.ok #[move])) do
    assertEq "live move below the centered page leaves its lower bound intact"
      (done.feedMessageIds[0]?, done.feedHistoryAnchor) (some 99, some 100)
  for done in bothOrders pending (feedPage pending (window 301 200 21)) poll do
    assertEq "live delivery beyond the incomplete page" done.feedMessageIds ((Array.range 402).map (· + 100))
    assertEq "only server pages have coverage" (#[99, 100, 300, 301, 500, 501].map done.feedRevAt)
      #[0, 20, 20, 21, 21, 0]
    assertTrue "delivery leaves the gap open" (done.newestHistoryAnchor == some 500 && !done.feedFoundNewest)
  for (request, page, id) in [(start, initial, 150), (pending, window 301 200 21, 450),
      ((step loaded .loadOlderFeed).state, window 1 99 21, 50)] do
    let omitted := { page with messages := page.messages.filter (·.id != id) }
    let live := Json.mkObj [("rev", toJson 21), ("type", toJson "message"), ("message", messageJson id 8 "live")]
    for done in bothOrders request (feedPage request omitted) (.pollDone (.ok #[live])) do
      assertTrue "a covered omission wins at equality" (done.feedRevAt id == 21 && !done.feedMessageIds.contains id)

private def testNearConversation : IO Unit := do
  let step := Update.update ()
  let route := ViewRoute.near 42
  let row (id sid : Nat) (topic : String) := (messageJson id sid "text").setObjValAs! "subject" topic
  let deliver (msg : Json) := Json.mkObj [("rev", toJson 12), ("type", toJson "message"), ("message", msg)]
  let move (id sid : Nat) (src dest mode : String) := Json.mkObj <|
    [("rev", toJson 13), ("type", toJson "update_message"), ("message_ids", toJson #[id]), ("propagate_mode", toJson mode),
     ("stream_id", toJson 8), ("orig_subject", toJson src), ("message", row id sid dest)] ++
    (if src == dest then [] else [("subject", toJson dest)]) ++
    (if sid == 8 then [] else [("new_stream_id", toJson sid)])
  let start := (step {} (.navigate route)).state
  let page : MessagesResponse := {
    messages := #[41, 42, 43].map fun id =>
      { id, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "A" }
    foundAnchor := true, foundOldest := false, foundNewest := false
  }
  let initial := feedPage start page
  let neighbors := #[deliver (row 44 8 "a"), deliver (row 45 9 "A"), deliver (row 46 8 "B"),
    move 40 8 "B" "A" "change_one", move 41 8 "A" "B" "change_one"]
  let loaded := (step start initial).state
  for inFlight in [true, false] do
    let live := State.applyEvents (if inFlight then start else loaded) neighbors
    let done := if inFlight then (step live initial).state else live
    assertEq "context follows neighboring deliveries and moves" done.feedMessageIds #[40, 42, 43, 44]
    assertTrue "neighbors leave server boundaries intact"
      (done.feedHistoryAnchor == some 41 && done.newestHistoryAnchor == some 43)
  let renamed := State.applyEvent loaded (move 42 8 "A" "a" "change_one")
  assertEq "case-only rename keeps conversation" renamed.historyRequestGen loaded.historyRequestGen
  let cachedA := (step loaded (.navigate route)).state
  let racing := State.applyEvents cachedA #[deliver (row 44 8 "A"), deliver (row 45 8 "B")]
  let pageB := { page with snapshotRev := 10, messages := page.messages.map fun m => { m with subject := "B" } }
  let resolved := (step racing (feedPage cachedA pageB)).state
  assertEq "history corrects the cached conversation" resolved.feedMessageIds #[41, 42, 43, 45]
  let delivered := step start (.pollDone (.ok #[deliver (row 42 9 "B")]))
  assertTrue "target delivery invalidates unresolved history" (delivered.plan.keys.any (·.value == "load-feed") &&
    (step delivered.state initial).state.feedHistoryAnchor.isNone)
  for (pending, sid, dest, mode) in [
      (start, 8, "B", "change_one"), ((step loaded .loadOlderFeed).state, 8, "B", "change_all"),
      ((step loaded .loadNewerHistory).state, 9, "A", "change_one")] do
    let old := State.applyEvent pending (deliver (row 44 8 "A"))
    let reload := step old (.pollDone (.ok #[move 42 sid "A" dest mode]))
    let fresh := reload.state
    assertTrue "target move invalidates both boundaries and the old journal"
      (fresh.historyRequestGen > old.historyRequestGen && fresh.feedLoad == .initial &&
        fresh.feedChanges.isEmpty && fresh.feedMessageIds.isEmpty && fresh.feedHistoryAnchor.isNone &&
        fresh.newestHistoryAnchor.isNone)
    let .request (.inl op) reply ← taskFor reload.plan "load-feed" | throw (IO.userError "no context reload")
    assertTrue "reload resolves the same target at its new location"
      (op.request.url.contains "anchor=42&num_before=100&num_after=100&include_anchor=true" &&
        op.request.url.contains (Util.urlEncode (Api.narrowJson route).compress))
    let waiting := (step fresh (feedPage pending page)).state
    assertTrue "old context page rejected" (waiting.feedLoading && waiting.feedMessageIds.isEmpty &&
      waiting.feedHistoryAnchor.isNone && waiting.newestHistoryAnchor.isNone &&
      (State.findMessage waiting 42).any fun m => m.subject == dest && m.streamId == some sid)
    let live := State.applyEvents waiting #[(deliver (row 47 8 "A")).setObjValAs! "rev" 14,
      (deliver (row 48 sid dest)).setObjValAs! "rev" 15]
    assertEq "live neighbors use the moved target" live.feedMessageIds #[48]
    let body := Json.mkObj [("snapshot_rev", toJson 13), ("messages", Json.arr #[row 39 sid dest, row 42 sid dest])]
    let .pure response := reply (.ok { status := 200, body := body.compress.toUTF8 })
      | throw (IO.userError "no new context page")
    let done := (step live response).state
    assertEq "only the new conversation is displayed" done.feedMessageIds #[39, 42, 48]
    assertTrue "fresh context owns the boundaries" (!done.feedLoading && done.feedHistoryAnchor == some 39 &&
      done.newestHistoryAnchor == some 42 && done.feedChanges.isEmpty && done.feedError.isEmpty)
  let dm (id : Nat) (users : Array Nat) := deliver (Json.mkObj [("id", toJson id), ("type", toJson "private"),
    ("sender_id", toJson 2), ("display_recipient", Json.arr (users.map fun uid => Json.mkObj [("id", toJson uid)]))])
  let cached := State.applyEvent {} (dm 42 #[1, 2, 3])
  let selected := (step cached (.navigate route)).state
  let direct := State.applyEvents selected #[dm 49 #[3, 2, 1], dm 50 #[1, 2]]
  assertEq "cached DM target requires the same participants" direct.feedMessageIds #[49]
  let remove := Json.mkObj [("rev", toJson 13), ("type", toJson "delete_message"), ("message_id", toJson 49)]
  let kept := State.applyEvent direct (remove.setObjValAs! "message_type" "stream")
  assertEq "stream removal leaves a DM alone" kept.feedMessageIds #[49]
  assertEq "stream removal keeps DM unreads" kept.unreadDmEntries direct.unreadDmEntries
  let gone := State.applyEvent kept (remove.setObjValAs! "message_type" "private")
  assertEq "private deletion removes the DM" gone.feedMessageIds #[]
  assertTrue "private deletion removes the DM unread" (kept.unreadIds.contains 49 && !gone.unreadIds.contains 49 &&
    !gone.unreadDmEntries.any (·.2.contains 49))

private def testNearTargetChanges : IO Unit := do
  let step := Update.update ()
  let route := ViewRoute.near 42
  let start := (step { channels := #[{ id := 8, name := "Source", subscribed := true },
    { id := 9, name := "Public", subscribed := false }] } (.navigate route)).state
  let general (id : Nat) : LipWeb.Message := { id, senderId := 2, senderFullName := "Bob", streamId := some 8 }
  let page : MessagesResponse := {
    messages := #[41, 42, 43].map general, foundAnchor := true, foundOldest := false, foundNewest := false }
  let loaded := (step start (feedPage start page)).state
  let older := (step loaded .loadOlderFeed).state
  let pending := State.applyEvent older (Json.mkObj [("rev", toJson 1), ("type", toJson "message"), ("message", messageJson 44 8 "live")])
  assertTrue "general chat page pending" (pending.feedLoad == .older && pending.feedChanges.size == 1 &&
    pending.feedMessageIds == #[41, 42, 43, 44] && pending.nearConversation == some (.topic 8 ""))
  let checkReload (request : Model) (trigger : Msg) (rows : Array Json)
      (changes : Array Json := #[]) : IO (Model × Msg) := do
    let reload := step request trigger
    let fresh := reload.state
    assertTrue "centered context invalidated" (fresh.historyRequestGen > request.historyRequestGen &&
      fresh.feedLoad == .initial && fresh.nearConversation.isNone && fresh.feedMessageIds.isEmpty &&
      fresh.feedHistoryAnchor.isNone && fresh.newestHistoryAnchor.isNone)
    assertTrue "replacement keeps only events after invalidation" (fresh.feedChanges == changes)
    let .request (.inl op) reply ← taskFor reload.plan "load-feed" | throw (IO.userError "missing centered reload")
    assertTrue "reload resolves target 42" (op.request.url.contains (Util.urlEncode (Api.narrowJson route).compress) &&
      op.request.url.contains "anchor=42&num_before=100&num_after=100&include_anchor=true")
    let stale := feedPage request { page with messages := #[general 40], foundAnchor := false }
    let waiting := (step fresh stale).state
    assertTrue "delayed general chat page rejected" (waiting.feedLoad == .initial && waiting.feedMessageIds.isEmpty &&
      (State.findMessage waiting 40).isNone && waiting.feedHistoryAnchor.isNone && waiting.newestHistoryAnchor.isNone)
    let body := Json.mkObj [("snapshot_rev", toJson 3), ("messages", Json.arr rows), ("found_anchor", toJson (!rows.isEmpty))]
    let .pure response := reply (.ok { status := 200, body := body.compress.toUTF8 })
      | throw (IO.userError "missing context result")
    return (waiting, response)
  let deleted := Json.mkObj [("rev", toJson 2), ("type", toJson "delete_message"), ("message_ids", toJson #[42])]
  for readable in [true, false] do
    let rows := if readable then #[messageJson 39 9 "new", messageJson 42 9 "moved"] else #[]
    let (waiting, response) ← checkReload pending (.pollDone (.ok #[deleted])) rows
    assertTrue "removed target evicted" (State.findMessage waiting 42).isNone
    let done := (step waiting response).state
    assertTrue "delete resolved" (!done.feedLoading && done.feedChanges.isEmpty)
    if readable then
      assertTrue "public history remains readable" (done.feedMessageIds == #[39, 42] && done.feedError.isEmpty &&
        done.nearConversation == some (.topic 9 "") && done.feedHistoryAnchor == some 39 &&
        done.newestHistoryAnchor == some 42 && (State.feedMessages done).all (·.streamId == some 9))
    else
      assertTrue "unavailable target leaves no neighbors" (done.feedError == "The linked message is unavailable." &&
        done.nearConversation.isNone && done.feedMessageIds.isEmpty && done.feedHistoryAnchor.isNone &&
        done.newestHistoryAnchor.isNone && (State.findMessage done 42).isNone)
  let removal (seq id sid : Nat) (topic : String) := Json.mkObj [("id", toJson seq),
    ("rev", toJson (seq + 1)), ("type", toJson "delete_message"), ("message_ids", toJson #[id]), ("message_type", toJson "stream"),
    ("stream_id", toJson sid), ("topic", toJson topic)]
  let target := removal 1 42 8 ""
  let neighbor := removal 2 43 8 ""
  let moved := #[messageJson 42 9 "target", messageJson 43 9 "neighbor"]
  for together in [true, false] do
    let batch := if together then #[target, neighbor] else #[target]
    let (fresh, response) ← checkReload pending (.pollDone (.ok batch)) moved (if together then #[neighbor] else #[])
    let waiting := if together then fresh else (step fresh (.pollDone (.ok #[neighbor]))).state
    assertTrue "poll boundaries do not change which events are replayed" (waiting.feedChanges == #[neighbor])
    assertTrue "neighbor removed from source" (State.findMessage waiting 43).isNone
    let done := (step waiting response).state
    assertTrue "both moved rows remain readable" (done.feedMessageIds == #[42, 43] &&
      done.nearConversation == some (.topic 9 "") && (State.feedMessages done).all (·.streamId == some 9))
    let late := step done (.pollDone (.ok #[
      (removal 3 42 8 "").setObjValAs! "rev" 3, (removal 4 43 9 "Other").setObjValAs! "rev" 3]))
    assertTrue "old channel or topic cannot remove current rows" (late.state.lastEventId == 4 &&
      late.state.feedMessageIds == #[42, 43] &&
      late.state.historyRequestGen == done.historyRequestGen)
    let deleted := (step waiting (.pollDone (.ok #[removal 3 43 9 ""]))).state
    let gone := (step deleted response).state
    assertTrue "destination deletion still wins on replay" (gone.feedMessageIds == #[42] &&
      (State.findMessage gone 43).isNone)
  -- The replacement page can arrive between the two source removals.
  let source := { page with messages := page.messages.map fun m => { m with subject := "Old" } }
  let opened := (step (step start (feedPage start source)).state (.openThread 8 "Old" (some 41))).state
  let unread := { opened with unreadIds := #[43], unreadStreamEntries := #[(8, #[43])], unreadMentionIds := #[43] }
  let (fresh, response) ← checkReload unread (.pollDone (.ok #[removal 1 42 8 "Old"])) moved
  let arrived := (step fresh response).state
  assertTrue "history removes the source thread copy before the source delivery is removed"
    (arrived.messages.any (fun m => m.id == 43 && m.streamId == some 9) &&
      arrived.unreadStreamEntries == #[(8, #[43])] && arrived.threadPanel.any (·.messages.map (·.id) == #[41]))
  let delayed := Msg.pollDone (.ok #[removal 2 43 8 "old"])
  -- A late removal must also clean up an independently stale panel.
  let cleaned := (step { arrived with threadPanel := fresh.threadPanel } delayed).state
  assertTrue "late removal clears source unread and mention" (cleaned.unreadIds.isEmpty &&
    cleaned.unreadStreamEntries.isEmpty && cleaned.unreadMentionIds.isEmpty)
  assertTrue "late removal clears just the source thread rows"
    (cleaned.threadPanel.any fun tp => tp.messages.map (·.id) == #[41])
  assertTrue "destination cache and centered feed survive source cleanup"
    (cleaned.feedMessageIds == #[42, 43] && cleaned.messages == arrived.messages &&
      cleaned.nearConversation == some (.topic 9 "") && cleaned.historyRequestGen == arrived.historyRequestGen)
  let redelivered := State.applyEvent arrived (Json.mkObj [("rev", toJson 3), ("type", toJson "message"),
    ("message", messageJson 43 9 "neighbor"), ("flags", toJson #["mentioned"])])
  let preserved := (step redelivered delayed).state
  assertTrue "late removal preserves new destination unread and mention" (preserved.unreadIds == #[43] &&
    preserved.unreadStreamEntries == #[(9, #[43])] && preserved.unreadMentionIds == #[43])
  let gone := State.applyEvent preserved (removal 3 43 9 "")
  assertTrue "destination deletion clears its own row and unread state" (gone.feedMessageIds == #[42] &&
    (State.findMessage gone 43).isNone && gone.unreadIds.isEmpty && gone.unreadMentionIds.isEmpty &&
    gone.unreadStreamEntries.isEmpty)
  let thread (id : Nat) := (messageJson id 8 "thread").setObjValAs! "subject" "Thread"
  let http := Msg.threadStarted 0 8 "Thread" 42 (.ok (2, some 8))
  let event := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 2), ("type", toJson "update_message"), ("message_id", toJson 42),
    ("stream_id", toJson 8), ("orig_subject", toJson ""), ("subject", toJson "Thread"), ("message", thread 42)]])
  -- The confirmation agrees with the live move but contradicts the returned page.
  let confirmed := (step (step pending http).state event).state
  assertEq "move confirmation queued for replay" confirmed.feedChanges.size 1
  let (retry, response) ← checkReload confirmed (feedPage confirmed page) #[thread 42, thread 45]
  let recovered := (step retry response).state
  assertTrue "replay requests a new center instead of accepting stale anchors" (recovered.feedError.isEmpty &&
    recovered.feedMessageIds == #[42, 45] && recovered.nearConversation == some (.topic 8 "thread") &&
    recovered.feedHistoryAnchor == some 42 && recovered.newestHistoryAnchor == some 45)
  for (first, second) in [(http, event), (event, http)] do
    let (waiting, response) ← checkReload pending first #[thread 42, thread 45]
    let confirmed := step waiting second
    assertTrue "second confirmation keeps the pending reload" (confirmed.state.historyRequestGen == waiting.historyRequestGen &&
      !confirmed.plan.keys.any (·.value == "load-feed") && confirmed.state.threadPanel.any (·.topic == "Thread"))
    let done := (step confirmed.state response).state
    assertTrue "thread replaces general chat context" (!done.feedLoading && done.feedError.isEmpty &&
      done.feedMessageIds == #[42, 45] && done.nearConversation == some (.topic 8 "thread") &&
      done.feedHistoryAnchor == some 42 && done.newestHistoryAnchor == some 45 &&
      (State.feedMessages done).all (·.subject == "Thread"))
  -- A second move out of unsubscribed public history need not produce any event.
  let publicPage := { page with snapshotRev := 2, messages := page.messages.map fun m => { m with streamId := some 9 } }
  let publicFeed := (step start (feedPage start publicPage)).state
  let inTopic (id : Nat) (topic : String) := (messageJson id 9 "text").setObjValAs! "subject" topic
  let pageA := { publicPage with messages := publicPage.messages.map fun m => { m with subject := "A" } }
  let loadedA := (step start (feedPage start pageA)).state
  let back := Json.mkObj [("rev", toJson 4), ("type", toJson "update_message"), ("message_id", toJson 42),
    ("stream_id", toJson 9), ("orig_subject", toJson "B"), ("subject", toJson "A"), ("message", inTopic 42 "A")]
  for newer in [false, true] do
    let request := (step publicFeed (if newer then .loadNewerHistory else .loadOlderFeed)).state
    assertEq "continuation pending" request.feedLoad (if newer then .newer else .older)
    let endPage := { publicPage with
      messages := #[], foundAnchor := false, foundOldest := !newer, foundNewest := newer }
    let empty := (step request (feedPage request endPage)).state
    assertTrue "empty continuation keeps the conversation and boundaries" (!empty.feedLoading &&
      empty.nearConversation == some (.topic 9 "") && empty.feedMessageIds == #[41, 42, 43] &&
      empty.feedHistoryAnchor == some 41 && empty.newestHistoryAnchor == some 43 &&
      empty.feedFoundOldest == !newer && empty.feedFoundNewest == newer)
    let id := if newer then 44 else 40
    -- Pagination detects a silent A -> B move. The next poll reports B -> A
    -- after the replacement request has already snapshotted B.
    let fromA := (step loadedA (if newer then .loadNewerHistory else .loadOlderFeed)).state
    let mismatch := feedPage fromA { endPage with messages := #[{ general id with streamId := some 9, subject := "B" }] }
    let (waitingB, staleB) ← checkReload fromA mismatch #[inTopic 38 "B", inTopic 42 "B", inTopic 46 "B"]
    assertTrue "cached A cannot own the invalidated center" ((State.nearConversation waitingB 42).isNone &&
      (State.findMessage waitingB 42).any (·.subject == "A"))
    let (waitingA, responseA) ← checkReload waitingB (.pollDone (.ok #[back])) #[inTopic 39 "A", inTopic 42 "A"]
    let stillWaiting := (step waitingA staleB).state
    assertTrue "the B snapshot cannot install anchors or mark the target unavailable"
      (stillWaiting.feedLoad == .initial && stillWaiting.feedMessageIds.isEmpty && stillWaiting.feedError.isEmpty &&
        stillWaiting.feedHistoryAnchor.isNone && stillWaiting.newestHistoryAnchor.isNone)
    let restored := (step stillWaiting responseA).state
    assertTrue "the new request restores A with its own boundaries" (restored.feedLoad == .idle &&
      restored.feedError.isEmpty && restored.feedMessageIds == #[39, 42] && restored.nearConversation == some (.topic 9 "a") &&
      restored.feedHistoryAnchor == some 39 && restored.newestHistoryAnchor == some 42)
    let _ ← checkReload waitingB (.pollDone (.ok #[removal 1 42 9 "B"])) #[]
    let edit := Json.mkObj [("rev", toJson 4), ("type", toJson "update_message"), ("message_id", toJson 42), ("content", toJson "edited")]
    let _ ← checkReload waitingB (.pollDone (.ok #[edit])) #[inTopic 42 "B"]
    let late := (step request (.pollDone (.ok #[target]))).state
    let matching := { endPage with messages := #[{ general id with streamId := some 9 }] }
    let continued := (step late (feedPage request matching)).state
    assertTrue "late source removal of the absent target leaves the continuation intact"
      (continued.feedMessageIds.contains id && continued.nearConversation == publicFeed.nearConversation)
    let sid := if newer then 10 else 9
    let topic := if newer then "" else "New"
    let row (id : Nat) := { general id with streamId := some sid, subject := topic }
    let wire (id : Nat) := (messageJson id sid "new").setObjValAs! "subject" topic
    let neighbor := row id
    for rows in [#[neighbor], #[row 42], #[{ general 39 with streamId := some 9 }, neighbor]] do
      let continuation := feedPage request { publicPage with messages := rows, foundAnchor := false }
      -- Even a deletion that would hide the mismatched row on replay must not mask a move.
      let pending := if rows.size == 1 then request else State.applyEvent request (removal 1 neighbor.id sid topic)
      let (waiting, response) ← checkReload pending continuation #[wire 38, wire 42, wire 46]
      assertEq "mismatched continuation never enters the cache" waiting.messages publicFeed.messages
      let done := (step waiting response).state
      assertTrue "only the re-centered conversation owns the feed" (!done.feedLoading &&
        done.nearConversation == some (.topic sid topic.toLower) && done.feedMessageIds == #[38, 42, 46] &&
        done.feedHistoryAnchor == some 38 && done.newestHistoryAnchor == some 46 &&
        (State.feedMessages done).all (fun m => State.conversation done m == done.nearConversation))

private def testPollAfterMove : IO Unit := do
  let step := Update.update ()
  let start := (step {} (.navigate (.near 42))).state
  let p : LipWeb.Message := { id := 42, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "P" }
  let page : MessagesResponse := {
    snapshotRev := 20, messages := #[p], foundAnchor := true, foundOldest := false, foundNewest := false }
  let loaded := (step start (feedPage start page)).state
  let opened := (step loaded (.openThread 8 "P" (some 42))).state
  let move := Json.mkObj [("rev", toJson 21), ("type", toJson "update_message"), ("message_id", toJson 42),
    ("stream_id", toJson 8), ("orig_subject", toJson "P"), ("subject", toJson "Q"),
    ("propagate_mode", toJson "change_all")]
  let delivery := Json.mkObj [("rev", toJson 22), ("type", toJson "message"),
    ("message", (messageJson 501 8 "live").setObjValAs! "subject" "Q")]
  let poll := step opened (.pollDone (.ok #[move, delivery]))
  let waiting := poll.state
  assertTrue "both replacement histories keep just the delivery"
    (poll.plan.keys.any (·.value == "load-feed") && poll.plan.keys.any (·.value == "load-thread") &&
      waiting.feedChanges == #[delivery] && waiting.threadPanel.any (·.historyChanges == #[delivery]))
  let rows := #[40, 41, 42, 43, 44].map fun id => { p with id, subject := "Q" }
  let done := (step waiting (feedPage waiting { page with snapshotRev := 23, messages := rows })).state
  assertEq "live delivery survives outside the replacement page" done.feedMessageIds #[40, 41, 42, 43, 44, 501]
  assertTrue "only centered history sets the bounds" (done.feedHistoryAnchor == some 40 &&
    done.newestHistoryAnchor == some 44 && !done.feedFoundNewest)

private def testDelayedSourceEvents : IO Unit := do
  let step := Update.update ()
  let start := (step { selfUserId := 1, channels := #[
    { id := 8, name := "Source", subscribed := true }, { id := 9, name := "Public" }] }
    (.navigate (.near 42))).state
  let row (id sid : Nat) : LipWeb.Message :=
    { id, senderId := 2, senderFullName := "Bob", streamId := some sid, subject := "Topic" }
  let source : MessagesResponse := {
    snapshotRev := 10, messages := #[row 42 8], foundAnchor := true, foundOldest := true, foundNewest := false }
  let loaded := (step start (feedPage start source)).state
  let unread := { loaded with unreadIds := #[43], unreadStreamEntries := #[(8, #[43])], unreadMentionIds := #[43] }
  let removal (id : Nat) := Json.mkObj [("rev", toJson 20), ("type", toJson "delete_message"), ("message_ids", toJson #[id]),
    ("message_type", toJson "stream"), ("stream_id", toJson 8), ("topic", toJson "topic")]
  let reload (m : Model) := (step m (.pollDone (.ok #[removal 42]))).state
  let destination := { row 43 9 with content := "destination" }
  let arrive (m : Model) (flags : Array String := #[]) :=
    (step m (feedPage m { source with snapshotRev := 20, messages := #[row 42 9, { destination with flags }] })).state
  let cleanup (m : Model) := (step m (.pollDone (.ok #[removal 43]))).state
  let checkClean (m : Model) : IO Unit := do
    assertEq "destination cache survives source removal" (State.findMessage m 43) (some destination)
    assertEq "centered feed retains the destination" (State.feedMessages m) #[row 42 9, destination]
    assertTrue "source unread and mention cleared" (m.unreadIds.isEmpty && m.unreadStreamEntries.isEmpty &&
      m.unreadMentionIds.isEmpty && State.channelUnreadCount m 9 == 0)

  -- The old thread request predates both moves. Only the first deletion has
  -- reached its replay journal when the public replacement page arrives.
  let opened := step unread (.openThread 8 "Topic" (some 42))
  let cached := step (withMessages unread #[row 42 8, row 43 8]) (.openThread 8 "Topic" (some 42))
  let some tp := opened.state.threadPanel | throw (IO.userError "missing source panel")
  let recent := { source with messages := #[row 44 8], foundOldest := false }
  let root := step opened.state (.threadLoaded tp.panelId tp.historyRequestGen false (.ok recent))
  for (pending, key) in [(opened, "load-thread"), (cached, "load-thread"), (root, "load-thread-root")] do
    let .request (.inl _) reply ← taskFor pending.plan key | throw (IO.userError s!"missing {key}")
    let old (id : Nat) := ((messageJson id 8 "old").setObjValAs! "subject" "Topic").setObjValAs! "flags" #["starred"]
    let rows := if key == "load-thread" then #[old 42, old 43, old 44] else #[old 43]
    let body := Json.mkObj [("messages", Json.arr rows), ("found_oldest", toJson true)]
    let .pure late := reply (.ok { status := 200, body := body.compress.toUTF8 })
      | throw (IO.userError s!"missing {key} response")
    let arrived := arrive (reload pending.state)
    let stale := (step arrived late).state
    assertEq s!"{key} cannot overwrite newer public history" (State.findMessage stale 43) (some destination)
    assertEq s!"{key} omits moved rows" (stale.threadPanel.map (·.messages.map (·.id))) (some #[44])
    assertTrue "stale history cannot restore the source star" (!stale.starredIds.contains 43)
    checkClean (cleanup stale)

  -- Reverse the request order. Only the database snapshot decides which move wins.
  let opened := (step start (.openThread 9 "Topic" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing public panel")
  let moved := { destination with flags := #["starred"], lastMovedTimestamp := some 20 }
  let recent := { source with snapshotRev := 20, messages := #[moved] }
  let current := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok recent))).state
  let oldPage := { source with snapshotRev := 19, messages := #[row 42 8, { row 43 8 with lastMovedTimestamp := some 20 }] }
  let stale := (step current (feedPage start oldPage)).state
  assertEq "earlier feed omits moved reply" stale.feedMessageIds #[42]
  let movedCenter := { recent with messages := #[row 42 9] }
  let current := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok movedCenter))).state
  let retry := step current (feedPage start oldPage)
  assertTrue "a stale center reloads without installing old neighbors" (retry.state.feedMessageIds.isEmpty &&
    retry.state.feedLoading && retry.plan.keys.any (·.value == "load-feed") && (State.findMessage retry.state 43).isNone)
  let newer := (step stale (.navigate (.channel 8))).state
  let olderMove := { source with snapshotRev := 19, messages := #[{ row 43 8 with lastMovedTimestamp := some 19 }] }
  let kept := (step newer (feedPage newer olderMove)).state
  assertTrue "newer move and thread star survive both feed responses"
    (kept.feedMessageIds.isEmpty && State.findMessage kept 43 == some moved && State.isMessageStarred kept 43)

  -- The earlier feed request can observe a later move than the thread.
  let pending := reload loaded
  let opened := (step pending (.openThread 8 "Topic" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing later source panel")
  let later := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok olderMove))).state
  let first := feedPage pending { recent with messages := #[row 42 9, moved] }
  let done := cleanup (step later first).state
  assertTrue "server move outranks dispatch order and survives source deletion"
    (later.messageRev[43]? == some 19 && State.findMessage done 43 == some moved &&
      done.feedMessageIds == #[42, 43] && State.isMessageStarred done 43)

  let delivery := Json.mkObj [("rev", toJson 11), ("type", toJson "message"), ("flags", toJson #["mentioned", "starred"]),
    ("message", (messageJson 43 8 "original").setObjValAs! "subject" "Topic")]
  -- In A → B → C the reader only subscribes to B. Both moves can land in one second.
  let intermediate := delivery.setObjValAs! "message"
    ((delivery.getObjValD "message").setObjValAs! "last_moved_timestamp" 20)
  let live := State.applyEvent newer intermediate
  assertTrue "B's later request journals the delivery rejected against cached C"
    (live.messageRev[43]? == some 20 && live.feedChanges == #[intermediate] &&
      State.findMessage live 43 == some moved && live.feedMessageIds.isEmpty)
  let replayed := (step live (feedPage newer source)).state
  assertTrue "B's page omits 43 and cannot advance the delayed delivery"
    (replayed.feedMessageIds == #[42] && State.findMessage replayed 43 == some moved &&
      replayed.messageRev[43]? == live.messageRev[43]?)
  assertEq "deleting B's delivery preserves C after replay" (cleanup replayed).messages #[row 42 8, moved]
  assertEq "a newer snapshot of B supersedes C"
    (step live (feedPage newer { oldPage with snapshotRev := 21 })).state.feedMessageIds #[42, 43]
  for inFlight in [true, false] do
    for (event, movedAt) in [(delivery, none), (delivery, some 20), (intermediate, some 20)] do
      let dest := { destination with lastMovedTimestamp := movedAt }
      let response := feedPage pending { source with snapshotRev := 20, messages := #[row 42 9, dest] }
      let poll := Msg.pollDone (.ok #[event])
      let (a, b) := if inFlight then (poll, response) else (response, poll)
      let arrived := (step (step pending a).state b).state
      assertTrue "original delivery stays scoped to the source during and after replay"
        (State.findMessage arrived 43 == some dest && arrived.feedMessageIds == #[42, 43] &&
          arrived.unreadStreamEntries == #[(8, #[43])] && arrived.unreadMentionIds == #[43] &&
          !State.isMessageStarred arrived 43 && !State.isMessageUnread arrived 43)
      let done := cleanup arrived
      assertTrue "source deletion cleans only the original delivery"
        (State.feedMessages done == #[row 42 9, dest] && done.unreadIds.isEmpty &&
          done.unreadMentionIds.isEmpty && done.unreadStreamEntries.isEmpty && done.starredIds.isEmpty)

  let arrived := arrive (reload unread)
  let edit := Json.mkObj [("rev", toJson 19), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson "Topic"), ("flags", toJson #["mentioned"]),
    ("content", toJson "source edit"), ("rendered_content", toJson "<p>source edit</p>")]
  let snapshot := (messageJson 43 8 "source edit").setObjValAs! "subject" "Topic"
  for event in [edit, edit.setObjValAs! "message" snapshot] do
    let edited := (step arrived (.pollDone (.ok #[event]))).state
    assertEq "delayed source edit leaves destination intact" (State.findMessage edited 43) (some destination)
    assertEq "edit retains source ownership" edited.unreadStreamEntries #[(8, #[43])]
    checkClean (cleanup edited)
    let pending := reload (withMessages loaded #[row 42 8, row 43 8])
    let live := State.applyEvent pending event
    checkClean (cleanup (arrive live))
  let oldTopic := ((edit.setObjValAs! "stream_id" 9).setObjValAs! "orig_subject" "Old").setObjValAs!
    "flags" #["wildcard_mentioned"]
  let edited := State.applyEvent arrived oldTopic
  assertEq "topic-only conflict leaves destination intact" (State.findMessage edited 43) (some destination)
  assertEq "wildcard stays on the original topic" edited.unreadWildcards[43]? (some (9, "old"))
  let general := oldTopic.setObjValAs! "orig_subject" ""
  let named := { destination with lastMovedTimestamp := some 20 }
  let current := withMessages arrived #[row 42 9, named]
  for event in [general, general.setObjValAs! "message" (messageJson 43 9 "general edit")] do
    let edited := State.applyEvent current event
    assertEq "general chat edit cannot replace a named-topic row" (State.findMessage edited 43) (some named)
    assertEq "general chat wildcard keeps its explicit empty topic" edited.unreadWildcards[43]? (some (9, ""))
    assertTrue "named topic does not own the general-chat unread" (!State.isMessageUnread edited 43)
    let gone := State.applyEvent edited (((removal 43).setObjValAs! "stream_id" 9).setObjValAs! "topic" "")
    assertTrue "general chat removal clears just its delivery"
      (gone.unreadIds.isEmpty && gone.unreadWildcards.isEmpty && State.findMessage gone 43 == some named)
  let earlier := ((edit.setObjValAs! "stream_id" 9).setObjValAs! "edit_timestamp" 19)
  assertEq "an edit predating the move cannot replace the current content"
    (State.findMessage (State.applyEvent current earlier) 43) (some named)
  let delivered := State.applyEvent current ((earlier.setObjValAs! "edit_timestamp" 21).setObjValAs! "rev" 21)
  let delayed := State.applyEvent delivered general
  let cleaned := State.applyEvent delayed (((removal 43).setObjValAs! "stream_id" 9).setObjValAs! "topic" "")
  assertTrue "source edit and deletion preserve a newer unread in the same stream"
    (State.isMessageUnread cleaned 43 && cleaned.unreadMentionIds == #[43] &&
      cleaned.unreadTopics[43]? == some "topic" && cleaned.unreadWildcards.isEmpty)

  let flag (name op : String) := Json.mkObj [("rev", toJson 22), ("type", toJson "update_message_flags"),
    ("messages", toJson #[43]), ("op", toJson op), ("flag", toJson name)]
  let scopedFlag (name op : String) (sid : Nat) :=
    let details := Json.mkObj [("type", toJson "stream"), ("stream_id", toJson sid), ("topic", toJson "TOPIC")]
    ((flag name op).setObjValAs! "rev" (if sid == 8 then 19 else 22)).setObjValAs! "message_details" (Json.mkObj [("43", details)])
  let publicFeed := arrive (reload loaded) #["read", "historical"]
  let marked := State.applyEvent publicFeed (scopedFlag "read" "remove" 8)
  assertTrue "late remove-read names the source even with cached public history"
    (marked.unreadStreamEntries == #[(8, #[43])] && State.channelUnreadCount marked 9 == 0 &&
      marked.messages == publicFeed.messages && !State.isMessageUnread marked 43)
  let done := cleanup marked
  assertTrue "source deletion leaves no destination unread"
    (done.unreadIds.isEmpty && done.unreadStreamEntries.isEmpty && State.channelUnreadCount done 9 == 0 &&
      done.messages == publicFeed.messages && done.feedMessageIds == #[42, 43])
  let marked := State.applyEvent publicFeed (scopedFlag "read" "remove" 9)
  assertTrue "matching remove-read updates the cached destination"
    (marked.unreadStreamEntries == #[(9, #[43])] &&
      (State.findMessage marked 43).any fun m => !m.flags.contains "read")
  let late := State.applyEvent publicFeed (scopedFlag "starred" "add" 8)
  assertTrue "queued source star leaves the destination unstarred"
    (late.messages == publicFeed.messages && late.starredIds.isEmpty && (cleanup late).starredIds.isEmpty)
  let genuine := State.applyEvent late (scopedFlag "starred" "add" 9)
  let kept := cleanup (State.applyEvent genuine (scopedFlag "starred" "remove" 8))
  assertTrue "destination star survives source unstar and deletion"
    (kept.starredIds == #[43] && (State.findMessage kept 43).any (·.flags.contains "starred"))
  assertTrue "matching unstar still works" (State.applyEvent kept (scopedFlag "starred" "remove" 9)).starredIds.isEmpty
  for add in [false, true] do
    let op := if add then "add" else "remove"
    let cached := if add then publicFeed else genuine
    let pending := (step cached (.navigate .saved)).state
    let history := feedPage pending { source with
      snapshotRev := 21,
      messages := if add then #[] else #[{ destination with flags := #["starred"] }], foundNewest := true }
    for sid in [9, 8] do
      let event := Msg.pollDone (.ok #[scopedFlag "starred" op sid])
      let starred := if sid == 9 then add else !add
      let ids := if starred then #[43] else #[]
      for (first, second) in [(event, history), (history, event)] do
        let done := (step (step pending first).state second).state
        assertEq s!"Saved {op} from stream {sid} respects ownership" done.starredIds ids
        assertEq "Saved row flags agree" ((State.findMessage done 43).map (·.flags.contains "starred")) (some starred)
        assertEq "Saved membership agrees" done.feedMessageIds ids
        assertEq "Saved displays only starred rows" ((State.visibleFeedMessages done).map (·.id)) ids
  let markUnread (details : Json) := State.applyEvent loaded
    ((flag "read" "remove").setObjValAs! "message_details" (Json.mkObj [("43", details)]))
  let stream := Json.mkObj [("type", toJson "stream"), ("stream_id", toJson 8), ("topic", toJson "Topic")]
  let named := markUnread (stream.setObjValAs! "topic" "General Chat")
  assertTrue "an uncached named topic retains its own unread"
    (State.isUnreadFor named { row 43 8 with subject := "General Chat" } &&
      !State.isUnreadFor named { row 43 8 with subject := "" })
  let marked := markUnread (stream.setObjValAs! "mentioned" true)
  assertEq "uncached unread belongs to the source" (marked.unreadIds, marked.unreadStreamEntries) (#[43], #[(8, #[43])])
  assertEq "uncached stream mention" (marked.unreadTopics[43]?, marked.unreadMentionIds) (some "topic", #[43])
  let wildcard := markUnread (stream.setObjValAs! "wildcard_mentioned" true)
  assertEq "uncached unmuted wildcard" (wildcard.unreadWildcards[43]?, wildcard.unreadMentionIds)
    (some (8, "topic"), #[43])
  let arrived := arrive (reload marked)
  assertEq "public history does not own the source unread" (State.channelUnreadCount arrived 9) 0
  checkClean (cleanup arrived)
  let dm := markUnread (Json.mkObj [("type", toJson "private"), ("user_ids", toJson #[3, 1, 2, 3]),
    ("mentioned", toJson true)])
  assertEq "uncached DM uses normalized participants" (dm.unreadIds, dm.unreadDmEntries) (#[43], #[("2,3", #[43])])
  assertEq "uncached DM mention" dm.unreadMentionIds #[43]
  assertEq "missing details retain the unread ID" (State.applyEvent loaded (flag "read" "remove")).unreadIds #[43]

  for (prior, flags, live, expected) in [
      (true, #[], #[], false), (false, #["starred"], #[], true),
      (false, #[], #[flag "starred" "add"], true), (true, #["starred"], #[flag "starred" "remove"], false)] do
    let pending := reload { loaded with starredIds := if prior then #[43] else #[] }
    let arrived := arrive (State.applyEvents pending live) flags
    assertEq "replayed history sets authoritative star" (State.isMessageStarred arrived 43) expected
    let cleaned := cleanup arrived
    assertEq "source removal preserves destination star state" (State.isMessageStarred cleaned 43) expected
    let .request (.inl op) _ ← taskFor (step cleaned (.toggleStar 43)).plan "star-43"
      | throw (IO.userError "missing star request")
    let action := if expected then "remove" else "add"
    assertEq "toggle sends the correct operation" (String.fromUTF8? op.request.body)
      (some (Util.encodeForm [("messages", "[43]"), ("flag", "starred"), ("op", action)]))
where
  withMessages (m : Model) (messages : Array LipWeb.Message) : Model := { m with messages }

private def testChainedMoveUnreads : IO Unit := do
  let step := Update.update ()
  let source : LipWeb.Message := {
    id := 43, streamId := some 7, subject := "P", senderId := 2
    senderFullName := "Bob", flags := #["mentioned"] }
  let destination := { source with
    streamId := some 8, subject := "R", lastMovedTimestamp := some 21
    flags := #["read", "historical"] }
  let pending := (step {
    channels := #[{ id := 7, name := "Source", subscribed := true }, { id := 8, name := "Public" }]
    messages := #[source], unreadIds := #[43], unreadStreamEntries := #[(7, #[43])],
    unreadTopics := Std.HashMap.ofList [(43, "p")], unreadMentionIds := #[43]
  } (.navigate (.topic 8 "R"))).state
  let history := feedPage pending {
    snapshotRev := 21, messages := #[destination], foundAnchor := true, foundOldest := true, foundNewest := true }
  let move := Json.mkObj [("rev", toJson 20), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 7), ("orig_subject", toJson "P"), ("subject", toJson "Q"),
    ("edit_timestamp", toJson 20), ("flags", toJson #["mentioned"]),
    ("message", ((messageJson 43 7 "moved").setObjValAs! "subject" "Q").setObjValAs! "last_moved_timestamp" 20)]
  let removal := Json.mkObj [("rev", toJson 21), ("type", toJson "delete_message"), ("message_ids", toJson #[43]),
    ("message_type", toJson "stream"), ("stream_id", toJson 7), ("topic", toJson "Q")]
  let poll := Msg.pollDone (.ok #[move, removal])
  for (a, b) in [(history, poll), (poll, history)] do
    let done := (step (step pending a).state b).state
    assertTrue "P to Q followed by loss of delivery clears the source unread and mention in either order"
      (State.feedMessages done == #[destination] && done.unreadIds.isEmpty && done.unreadStreamEntries.isEmpty &&
        done.unreadMentionIds.isEmpty && !done.unreadTopics.contains 43 && State.channelUnreadCount done 7 == 0)
  let arrived := (step pending history).state
  for unrelated in [move.setObjValAs! "orig_subject" "Other", move.setObjValAs! "stream_id" 9] do
    let kept := State.applyEvent arrived unrelated
    assertTrue "a stale move must match both the pending stream and topic"
      (kept.unreadStreamEntries == #[(7, #[43])] && kept.unreadTopics[43]? == some "p")
  let intermediate := State.applyEvent arrived move
  assertTrue "only the pending delivery follows the stale intermediate move"
    (intermediate.unreadTopics[43]? == some "q" && intermediate.unreadStreamEntries == #[(7, #[43])] &&
      intermediate.unreadMentionIds == #[43] && !State.isMessageUnread intermediate 43 &&
      State.findMessage intermediate 43 == some destination)
  let delivered := State.applyEvent arrived (Json.mkObj [("rev", toJson 23), ("type", toJson "update_message_flags"),
    ("messages", toJson #[43]), ("op", toJson "remove"), ("flag", toJson "read")])
  let preserved := (step delivered poll).state
  assertTrue "a genuine destination unread stays in R"
    (preserved.unreadStreamEntries == #[(8, #[43])] && preserved.unreadTopics[43]? == some "r" &&
      State.isMessageUnread preserved 43 && State.channelUnreadCount preserved 7 == 0)

private def testBackgroundHistoryMoves : IO Unit := do
  let step := Update.update ()
  let p : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "P" }
  let q := { p with streamId := some 9, subject := "Q", lastMovedTimestamp := some 20 }
  let page (messages : Array LipWeb.Message) : MessagesResponse :=
    { messages, foundAnchor := true, foundOldest := true, foundNewest := false }
  let removal := Json.mkObj [("rev", toJson 20), ("type", toJson "delete_message"), ("message_id", toJson 43),
    ("message_type", toJson "stream"), ("stream_id", toJson 8), ("topic", toJson "P")]
  for route in [ViewRoute.channel 8, .topic 8 "P", .topic 9 "Q", .near 43] do
    let start := (step { messages := #[p] } (.navigate route)).state
    let rows := if route == .topic 9 "Q" then #[] else #[{ p with id := 42 }, p]
    let loaded := (step start (feedPage start (page rows))).state
    let opened := (step loaded (.openThread 9 "Q" none)).state
    let some tp := opened.threadPanel | throw (IO.userError "missing destination panel")
    let thread (resp : MessagesResponse) := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok resp)
    let recent := { page #[{ q with id := 44 }] with foundOldest := false }
    let root := (step opened (thread recent)).state
    for result in [step opened (thread { page #[q] with snapshotRev := 20 }),
        step root (.threadRootLoaded tp.panelId tp.historyRequestGen (.ok { page #[q] with snapshotRev := 20 }))] do
      let moved := result.state
      assertEq "thread history installs the moved row" (State.findMessage moved 43) (some q)
      assertEq "thread history records the move" moved.messageRev[43]? (some 20)
      let cleaned := step moved (.pollDone (.ok #[removal]))
      assertTrue "source removal cannot disturb the destination or trigger another reload"
        (State.findMessage cleaned.state 43 == some q && cleaned.state.historyRequestGen == moved.historyRequestGen &&
          cleaned.state.feedMessageIds == moved.feedMessageIds)
      if route == .near 43 then
        assertTrue "thread move resets both boundaries and keeps the new preview"
          (moved.historyRequestGen > loaded.historyRequestGen && moved.feedLoad == .initial &&
            moved.nearConversation.isNone && moved.nearPreview == some (.topic 9 "q") &&
            moved.feedMessageIds.isEmpty && moved.feedHistoryAnchor.isNone && moved.newestHistoryAnchor.isNone)
        let .request (.inl op) _ ← taskFor result.plan "load-feed" | throw (IO.userError "missing centered reload")
        assertTrue "reload centers the same ID" (op.request.url.contains "anchor=43&num_before=100&num_after=100")
        let done := (step cleaned.state (feedPage moved { page #[q, { q with id := 44 }] with snapshotRev := 21 })).state
        assertTrue "only destination neighbors survive the reload"
          (!done.feedLoading && done.feedMessageIds == #[43, 44] && done.nearConversation == some (.topic 9 "q") &&
            done.feedHistoryAnchor == some 43 && done.newestHistoryAnchor == some 44)
      else
        assertEq "thread history reconciles source and destination feed membership" moved.feedMessageIds
          (if route == .topic 9 "Q" then #[43] else #[42])
        assertEq "a neighbor move preserves pagination" moved.feedHistoryAnchor loaded.feedHistoryAnchor

private def assertThreadReply (sid : Nat) (topic : String) (root : Nat) (model : Model) : IO Unit := do
  let some tp := model.threadPanel | throw (IO.userError "missing new thread")
  assertEq "thread opens at the expected root" (tp.streamId, tp.topic, tp.rootMessageId) (sid, topic, some root)
  let typed := Update.update () model (.threadComposerInput (.observe {
    serial := 1, kind := .edit, snapshot := { draft := .text "reply" } }))
  let sent := Update.update () typed.state .sendThreadReply
  assertEq "reply does not mark messages read" (readKeys typed.plan ++ readKeys sent.plan) []
  let .request (.inl post) _ ← taskFor sent.plan s!"send-thread-{tp.panelId}" | throw (IO.userError "missing thread POST")
  assertTrue "reply posts to messages" (post.request.method == "POST" && post.request.url == "/json/messages")
  assertEq "reply targets the current stream and topic" (String.fromUTF8? post.request.body)
    (some (Util.encodeForm [("type", "stream"), ("to", toString sid), ("topic", topic), ("content", "reply")]))

private def testMovedAndEditedHistory : IO Unit := do
  let step := Update.update ()
  let p : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "P" }
  let moved := { p with subject := "Q", lastMovedTimestamp := some 20 }
  let q := { moved with lastEditTimestamp := some 21, content := "edited", rawContent := some "edited" }
  let page (rev : Nat) (m : LipWeb.Message) : MessagesResponse :=
    { snapshotRev := rev, messages := #[m], foundAnchor := true, foundOldest := true, foundNewest := true }
  let feed := (step {} (.navigate (.channel 8 (some 43)))).state
  let pending := (step feed (.openThread 8 "Q" none)).state
  let some tp := pending.threadPanel | throw (IO.userError "missing concurrent Q panel")
  let channel := feedPage feed (page 10 p)
  let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 20 moved))
  for (first, second) in [(channel, thread), (thread, channel)] do
    let done := (step (step pending first).state second).state
    assertEq "channel keeps the moved anchor at Q" (State.feedMessages done) #[moved]
    assertTrue "channel anchor succeeds in either order" (!done.feedLoading && done.feedError.isEmpty &&
      done.feedMessageIds == #[43] && done.feedHistoryAnchor == some 43 && done.newestHistoryAnchor == some 43)

  for flags in [#["mentioned"], #[]] do
    let current := { moved with flags }
    let pending := (step { messages := #[current], messageRev := .ofList [(43, 20)] } (.navigate .mentions)).state
    let done := (step pending (feedPage pending (page 19 { p with flags := #["mentioned"] }))).state
    assertEq "only a still-mentioned Q row survives stale P history" (State.feedMessages done)
      (if flags.isEmpty then #[] else #[current])

  let opened := (step {} (.openThread 8 "Q" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing Q panel")
  let pending := (step opened (.navigate (.topic 8 "P"))).state
  assertTrue "Q thread and P feed overlap" (tp.loading && pending.feedLoading)
  let earlier := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 21 q))
  let later := feedPage pending (page 19 { p with lastMovedTimestamp := some 20 })
  for (first, second) in [(earlier, later), (later, earlier)] do
    let done := (step (step pending first).state second).state
    assertEq "newer snapshot wins across topics despite timestamp tie" done.messages #[q]
    assertEq "P feed omits the newer Q row" done.feedMessageIds #[]
    assertEq "Q panel keeps its edited row" (done.threadPanel.map (·.messages)) (some #[q])

  let opened := (step { messages := #[p] } (.openThread 8 "P" (some 43))).state
  let some tp := opened.threadPanel | throw (IO.userError "missing P panel")
  let loaded := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 10 p)))).state
  let pending := (step loaded (.navigate (.topic 8 "Q"))).state
  let arrived := (step pending (feedPage pending (page 21 q))).state
  let check (stage : String) (m : Model) : IO Unit := do
    assertTrue s!"{stage} clears the old thread root" (m.threadPanel.any fun panel =>
      panel.topic == "P" && panel.messages.isEmpty && panel.rootMessageId.isNone)
    assertEq s!"{stage} preserves the edited destination" (State.feedMessages m) #[q]
  check "destination history" arrived
  let move := Json.mkObj [("rev", toJson 20), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson "P"), ("subject", toJson "Q"), ("edit_timestamp", toJson 20)]
  let edit := Json.mkObj [("rev", toJson 21), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson "Q"), ("edit_timestamp", toJson 21),
    ("content", toJson "edited"), ("rendered_content", toJson "edited")]
  check "delayed poll" (step arrived (.pollDone (.ok #[move, edit]))).state
  for event in [move, edit] do
    check "independent panel repair" (State.applyEvent { arrived with threadPanel := loaded.threadPanel } event)

  let rename := move.setObjValAs! "propagate_mode" "change_all"
  let back := Json.mkObj [("rev", toJson 21), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson "Q"), ("subject", toJson "P"),
    ("propagate_mode", toJson "change_one"), ("edit_timestamp", toJson 21)]
  let returned := { p with lastMovedTimestamp := some 21 }
  let current := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 21 returned)))).state
  let delayed := step current (.pollDone (.ok #[rename, back]))
  assertTrue "a later move back to P supersedes the delayed change_all"
    (delayed.state.threadPanel.any (fun t => t.topic == "P" && t.messages == #[returned] && !t.loading) &&
      !delayed.plan.keys.any (·.value == "load-thread"))
  let editedP := { q with subject := "P" }
  let current := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 22 editedP)))).state
  let delayed := step current (.pollDone (.ok #[rename, back.setObjValAs! "edit_timestamp" 20,
    edit.setObjValAs! "orig_subject" "P"]))
  assertTrue "history of an edited same-second return to P blocks the delayed rename to Q"
    (delayed.state.threadPanel.any (fun t => t.topic == "P" && t.messages == #[editedP] && !t.loading) &&
      !delayed.plan.keys.any (·.value == "load-thread"))
  let anchored := (step current (.navigate (.topic 8 "P" (some 43)))).state
  let miss := { page 23 p with messages := #[], foundAnchor := false }
  let evicted := (step anchored (feedPage anchored miss)).state
  let .ok registration := JsonCodec.decodeBootstrap (Json.mkObj [("queue_id", toJson "fresh"), ("snapshot_rev", toJson 20)])
    | throw (IO.userError "missing P registration")
  let fresh := (step anchored (.reRegisterDone (.ok registration))).state
  let some loading := fresh.threadPanel | throw (IO.userError "missing reloaded P panel")
  assertTrue "registration starts both histories with an empty cache"
    (fresh.feedLoading && loading.loading && fresh.messages.isEmpty && fresh.messageRev.isEmpty && fresh.lastConversation.isEmpty)
  let history := Msg.threadLoaded loading.panelId loading.historyRequestGen false (.ok (page 22 editedP))
  let toP := back.setObjValAs! "rev" 22
  let toS := (rename.setObjValAs! "rev" 23).setObjValAs! "subject" "S"
  for source in evicted :: bothOrders fresh (feedPage fresh miss) history do
    let some original := source.threadPanel | throw (IO.userError "missing evicted P panel")
    assertTrue "both history orders keep the return to P at revision 22 without the body"
      (source.messages.isEmpty && source.messageRev[43]? == some 22 && source.lastConversation[43]? == some (.topic 8 "p") &&
        !original.loading && original.messages.isEmpty && original.emptyAtRev.isNone && original.prunedMovedIds == #[43])
    for mode in ["change_all", "change_one"] do
      let toQ := (move.setObjValAs! "rev" 21).setObjValAs! "propagate_mode" mode
      let mut afterReturn := source
      for event in [toQ, toP] do
        let delayed := step afterReturn (.pollDone (.ok #[event]))
        assertTrue s!"the return to P preserves rename evidence across {mode}"
          (delayed.state.threadPanel.any (fun t => t.topic == "P" && !t.loading && t.prunedMovedIds == #[43]) &&
            !delayed.plan.keys.any (·.value == "load-thread"))
        afterReturn := delayed.state
      for (before, events) in [(source, #[toQ, toP, toS]), (afterReturn, #[toS])] do
        let followed := step before (.pollDone (.ok events))
        let some panel := followed.state.threadPanel | throw (IO.userError "missing S panel")
        let .request (.inl op) _ ← taskFor followed.plan "load-thread" | throw (IO.userError "missing S reload")
        assertTrue "only the new rename reloads S" (panel.topic == "S" && panel.loading &&
          panel.historyRequestGen == original.historyRequestGen + 1 &&
          op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 8 "S")).compress))
        let done := step followed.state (.threadLoaded panel.panelId panel.historyRequestGen false
          (.ok (page 23 { editedP with subject := "S" })))
        assertThreadReply 8 "S" 43 done.state
  let other := { returned with subject := "R" }
  let channel := (step loaded (.navigate (.channel 8))).state
  let pruned := (step channel (feedPage channel (page 21 other))).state
  let delayed := step pruned (.pollDone (.ok #[rename]))
  assertTrue "a newer move to R also blocks following Q after P was pruned"
    (delayed.state.threadPanel.any fun t => t.topic == "P" && t.messages.isEmpty && !t.loading)
  let fresh := State.replaceQueue channel "fresh"
  let uncached := step fresh (.pollDone (.ok #[rename]))
  assertTrue "an empty loading P panel follows Q when 43 is uncached"
    (uncached.state.threadPanel.any (fun t => t.loading && t.topic == "Q") &&
      uncached.plan.keys.any (·.value == "load-thread"))
  let current := (step fresh (feedPage fresh (page 21 other))).state
  assertTrue "channel history installs R while P is still loading"
    (State.findMessage current 43 == some other && current.threadPanel.any fun t =>
      t.topic == "P" && t.loading && t.messages.isEmpty && t.prunedMovedIds.isEmpty)
  for event in [rename, rename.setObjValAs! "message_ids" #[44, 43]] do
    let delayed := step current (.pollDone (.ok #[event]))
    assertTrue "the later move to R blocks redirecting an empty loading P panel to Q"
      (delayed.state.threadPanel.any (fun t => t.loading && t.topic == "P") &&
        !delayed.plan.keys.any (·.value == "load-thread"))
  let singleton (id : Nat) :=
    let row := ((messageJson id 8 "moved").setObjValAs! "subject" "Q").setObjValAs! "last_moved_timestamp" 20
    let ev := (rename.setObjValAs! "message_id" id).setObjValAs! "message_ids" #[id]
    (ev.setObjValAs! "message" row).setObjValAs! "flags" #["read"]
  let siblings := #[singleton 42, singleton 43]
  let sameSecond := { moved with subject := "R" }
  let tied := (step fresh (feedPage fresh (page 21 sameSecond))).state
  let toR := (back.setObjValAs! "subject" "R").setObjValAs! "edit_timestamp" 20
  let delayed := step tied (.pollDone (.ok (siblings.push toR)))
  assertTrue "same-second P to Q cannot displace R or redirect the loading panel"
    (State.findMessage delayed.state 43 == some sameSecond &&
      delayed.state.threadPanel.any (fun t => t.loading && t.topic == "P" && t.messages.isEmpty) &&
      !delayed.plan.keys.any (·.value == "load-thread"))
  for cached in [{ p with lastMovedTimestamp := some 20 }, { sameSecond with lastMovedTimestamp := some 19 }] do
    let applied := State.applyEvent { tied with messages := #[cached], messageRev := .ofList [(43, 19)] } move
    assertEq "newer moves apply despite matching timestamps" (State.findMessage applied 43) (some moved)
  let renamed := (singleton 43).setObjValAs! "orig_subject" "p"
  let lowerQ := ((singleton 43).setObjValAs! "subject" "q").setObjValAs! "message"
    (((messageJson 43 8 "moved").setObjValAs! "subject" "q").setObjValAs! "last_moved_timestamp" 20)
  for sibling in [renamed, lowerQ] do
    let delayed := step current (.pollDone (.ok #[singleton 42, sibling]))
    assertTrue "case variants share the same change_all siblings without affected IDs"
      (State.findMessage delayed.state 43 == some other && delayed.state.threadPanel.any (·.topic == "P") &&
        !delayed.plan.keys.any (·.value == "load-thread"))
  let grouped := siblings.map (·.setObjValAs! "affected_message_ids" #[42, 43])
  for batches in [[siblings], [#[grouped[0]!], #[grouped[1]!]]] do
    let mut panel := current
    let mut control := fresh
    for batch in batches do
      let delayed := step panel (.pollDone (.ok batch))
      assertTrue "a cached sibling in R blocks even the first singleton redirect"
        (delayed.state.threadPanel.any (fun t => t.loading && t.topic == "P" && t.messages.isEmpty) &&
          !delayed.plan.keys.any (·.value == "load-thread") && State.findMessage delayed.state 43 == some other &&
          (State.findMessage delayed.state 42).any (·.subject == "Q"))
      panel := delayed.state
      let followed := step control (.pollDone (.ok batch))
      assertTrue "uncached siblings follow Q and reload only once"
        (followed.state.threadPanel.any (fun t => t.loading && t.topic == "Q") &&
          followed.plan.keys.any (·.value == "load-thread") == (control.threadPanel.any (·.topic == "P")))
      control := followed.state
    assertEq "one snapshot per sibling" (control.threadPanel.map (·.messages.map (·.id))) (some #[42, 43])
  let unrelated := step current (.pollDone (.ok #[singleton 42, (singleton 43).setObjValAs! "rev" 19]))
  assertTrue "a different commit cannot veto the redirect" (unrelated.state.threadPanel.any (·.topic == "Q"))
  let reconnected := State.replaceQueue channel "chain" 20
  let some source := reconnected.threadPanel | throw (IO.userError "missing reconnected P panel")
  let r := { other with lastMovedTimestamp := some 22 }
  let emptyP (rev : Nat) := Msg.threadLoaded source.panelId source.historyRequestGen false
    (.ok { page rev p with messages := #[] })
  let channelR := feedPage reconnected (page 22 r)
  let histories (m : Model) (rev : Nat) := (step (step m (emptyP rev)).state channelR).state
  let first := rename.setObjValAs! "rev" 21
  let second := (toR.setObjValAs! "rev" 22).setObjValAs! "propagate_mode" "change_all"
  let checkReloadR (plan : Web.Plan Api.AppEffects Msg) := do
    let .request (.inl op) _ ← taskFor plan "load-thread" | throw (IO.userError "missing R reload")
    assertTrue "chained renames request R directly"
      (op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 8 "R")).compress))
  for (historyFirst, split, rev) in [(true, false, 22), (false, false, 22), (true, true, 22),
      (false, true, 22), (true, true, 21), (false, true, 21)] do
    let before := if historyFirst then histories reconnected rev else reconnected
    let before := if split then (step before (.pollDone (.ok #[first]))).state else before
    let redirect := step before (.pollDone (.ok (if split then #[second] else #[first, second])))
    checkReloadR redirect.plan
    let waiting := if historyFirst then redirect.state else histories redirect.state rev
    let some panel := waiting.threadPanel | throw (IO.userError "lost redirected panel")
    assertTrue "empty P and channel R agree with the full rename chain"
      (panel.loading && panel.topic == "R" && panel.messages == #[r] && panel.pendingRenameHops.isEmpty &&
        panel.historyRequestGen > source.historyRequestGen)
    let done := step waiting (.threadLoaded panel.panelId panel.historyRequestGen false (.ok (page 22 r)))
    assertTrue "R reload restores the root" (done.state.threadPanel.any fun t =>
      t.topic == "R" && !t.loading && t.messages == #[r] && t.rootMessageId == some 43)
  let staleP := Msg.threadLoaded source.panelId source.historyRequestGen false (.ok (page 20 p))
  let superseded := (step (step reconnected channelR).state staleP).state
  assertTrue "the stale P page records 43 without replacing R"
    (State.findMessage superseded 43 == some r && superseded.threadPanel.any fun t =>
      !t.loading && t.messages.isEmpty && t.emptyAtRev.isNone && t.prunedMovedIds == #[43])
  let waitQ := step superseded (.pollDone (.ok #[first]))
  let followed := step waitQ.state (.pollDone (.ok #[second]))
  assertTrue "the superseded P row links the split renames to R"
    (!waitQ.plan.keys.any (·.value == "load-thread") && followed.state.threadPanel.any (·.topic == "R"))
  checkReloadR followed.plan
  let deferred := step (histories reconnected 22) (.pollDone (.ok #[first]))
  assertTrue "a pending hop does not reload Q" (deferred.state.threadPanel.any (fun t =>
    t.topic == "P" && t.pendingRenameHops == #[⟨.topic 8 "q", 21, #[43]⟩]) &&
    !deferred.plan.keys.any (·.value == "load-thread"))
  let reset := State.replaceQueue deferred.state "fresh"
  assertTrue "queue replacement clears pending hops and remembered owners"
    (reset.threadPanel.any (·.pendingRenameHops.isEmpty) && reset.lastConversation.isEmpty)
  let single := second.setObjValAs! "propagate_mode" "change_one"
  let atR := (step (step reconnected (emptyP 21)).state (feedPage reconnected (page 23 r))).state
  let waitQ := step atR (.pollDone (.ok #[first]))
  let lower := step waitQ.state (.pollDone (.ok #[single.setObjValAs! "subject" "q"]))
  let last := (second.setObjValAs! "orig_subject" "q").setObjValAs! "rev" 23
  let followed := step lower.state (.pollDone (.ok #[last]))
  assertTrue "a case-only partial rename preserves the link through Q"
    (lower.state.threadPanel.any (·.pendingRenameHops == #[⟨.topic 8 "q", 21, #[43]⟩]) &&
      followed.state.threadPanel.any (·.topic == "R"))
  checkReloadR followed.plan
  for veto in [step (histories reconnected 22) (.pollDone (.ok #[first, single])),
      step deferred.state (.pollDone (.ok #[single]))] do
    assertTrue "a single-row move to R does not confirm a thread rename"
      (veto.state.threadPanel.any (·.topic == "P") && !veto.plan.keys.any (·.value == "load-thread"))
  let s := { r with id := 44, subject := "S", lastMovedTimestamp := some 23 }
  let cached := (step (step reconnected (emptyP 23)).state
    (feedPage reconnected { page 23 r with messages := #[r, s] })).state
  let unrelated := ((second.setObjValAs! "rev" 23).setObjValAs! "message_id" 44).setObjValAs! "subject" "S"
  let deferred := (step cached (.pollDone (.ok #[first]))).state
  let disjoint := step deferred (.pollDone (.ok #[unrelated]))
  assertTrue "a later Q rename must carry a message from P"
    (disjoint.state.threadPanel.any (fun t => t.topic == "P" && t.pendingRenameHops == #[⟨.topic 8 "q", 21, #[43]⟩]) &&
      !disjoint.plan.keys.any (·.value == "load-thread"))
  let deletion := Json.mkObj [("rev", toJson 22), ("type", toJson "delete_message"), ("message_id", toJson 43),
    ("message_type", toJson "stream"), ("stream_id", toJson 8), ("topic", toJson "Q")]
  for event in [single, single.setObjValAs! "propagate_mode" "change_later", deletion] do
    let veto := step deferred (.pollDone (.ok #[event]))
    let later := step veto.state (.pollDone (.ok #[unrelated]))
    for result in [veto, later] do
      assertTrue "removing the last linked row severs the link to Q"
        (result.state.threadPanel.any (fun t => t.topic == "P" && t.pendingRenameHops.isEmpty) &&
          !result.plan.keys.any (·.value == "load-thread"))
  let both := first.setObjValAs! "affected_message_ids" #[43, 44]
  let otherDelete := (deletion.setObjValAs! "topic" "Other").setObjValAs! "message_id" 44
  let remaining := State.applyEvents cached #[both, otherDelete, single]
  assertTrue "partial moves retain the remaining linked rows"
    (remaining.threadPanel.any (·.pendingRenameHops == #[⟨.topic 8 "q", 21, #[44]⟩]))
  let followed := step remaining (.pollDone (.ok #[unrelated]))
  assertTrue "the remaining row can still confirm a rename"
    (followed.state.threadPanel.any (·.topic == "S") && followed.plan.keys.any (·.value == "load-thread"))
  let atS := (step (step reconnected (emptyP 21)).state (feedPage reconnected (page 23 { s with id := 43 }))).state
  let waitQ := step atS (.pollDone (.ok #[first]))
  let waitR := step waitQ.state (.pollDone (.ok #[second]))
  assertTrue "a third destination replaces the consumed Q hop"
    (waitR.state.threadPanel.any (fun t => t.topic == "P" && t.pendingRenameHops == #[⟨.topic 8 "r", 22, #[43]⟩]) &&
      !waitR.plan.keys.any (·.value == "load-thread"))
  let third := (unrelated.setObjValAs! "orig_subject" "R").setObjValAs! "message_id" 43
  let confirmed := step waitR.state (.pollDone (.ok #[third]))
  assertTrue "three split renames reload the final destination"
    (confirmed.state.threadPanel.any (fun t => t.topic == "S" && t.pendingRenameHops.isEmpty) &&
      confirmed.plan.keys.any (·.value == "load-thread"))
  for (historyFirst, edited) in [(true, false), (false, false), (true, true), (false, true)] do
    let destination := if edited then q else moved
    let history := feedPage pending (page (if edited then 21 else 20) destination)
    let events := if edited then #[rename, edit] else #[rename]
    let before := if historyFirst then (step pending history).state else pending
    if historyFirst then
      assertTrue "destination history prunes the loaded P panel" (before.threadPanel.any fun t =>
        t.topic == "P" && !t.loading && t.messages.isEmpty && t.rootMessageId.isNone && t.prunedMovedIds == #[43])
      let unrelated := step before (.pollDone (.ok #[rename.setObjValAs! "message_id" 44]))
      assertTrue "unrelated change_all cannot redirect an empty panel"
        (unrelated.state.threadPanel.any (·.topic == "P") && !unrelated.plan.keys.any (·.value == "load-thread"))
    let followed := step before (.pollDone (.ok events))
    let .request (.inl op) _ ← taskFor followed.plan "load-thread" | throw (IO.userError "missing Q reload")
    assertTrue "change_all reloads Q in either order"
      (op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 8 "Q")).compress))
    let next := if historyFirst then followed.state else (step followed.state history).state
    let some panel := next.threadPanel | throw (IO.userError "lost renamed panel")
    assertEq "poll and history agree on the revision" next.messageRev[43]?
      (some (if edited then 21 else 20))

    assertEq "rename keeps destination content in the feed" (State.feedMessages next) #[destination]
    assertEq "rename keeps destination content in the panel" panel.messages #[destination]
    assertEq "the renamed panel remembers the destination revision" panel.panelReturnRev[43]? next.messageRev[43]?
    assertTrue "renamed panel is loading Q" (panel.loading && panel.topic == "Q" &&
      panel.historyRequestGen > tp.historyRequestGen && panel.prunedMovedIds.isEmpty)
    let done := (step next (.threadLoaded panel.panelId panel.historyRequestGen false (.ok (page (if edited then 21 else 20) destination)))).state
    assertTrue "Q reload restores the moved root" (done.threadPanel.any fun t =>
      !t.loading && t.messages == #[destination] && t.rootMessageId == some 43)

  let reply := { p with id := 44, subject := "Q" }
  let opened := (step { messages := #[p] } (.openThread 8 "Q" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing open destination panel")
  let loaded := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 10 reply)))).state
  let pending := (step loaded (.navigate (.channel 8))).state
  let history := feedPage pending (page 21 q)
  let poll := Msg.pollDone (.ok #[move, edit])
  let checkDestination (m : Model) : IO Unit := do
    assertTrue "open Q picks up the edited root and keeps its reply" (m.threadPanel.any fun t =>
      !t.loading && t.topic == "Q" && t.messages == #[q, reply] && t.rootMessageId == some 43)
  for (first, second) in [(history, poll), (poll, history)] do
    let before := (step pending first).state
    checkDestination before
    checkDestination (step before second).state
  let arrived := (step pending history).state
  let row := ((messageJson 43 8 "original").setObjValAs! "subject" "Q").setObjValAs! "last_moved_timestamp" 20
  let delivery := Json.mkObj [("rev", toJson 20), ("type", toJson "message"), ("message", row)]
  for event in [move, edit, delivery] do
    checkDestination (State.applyEvent { arrived with threadPanel := loaded.threadPanel } event)

  let first := { reply with id := 42 }
  for route in [ViewRoute.topic 8 "Q", .channel 8, .near 42] do
    let start := (step {} (.navigate route)).state
    let window := { page 10 first with messages := #[first, reply], foundOldest := false, foundNewest := false }
    let feed := (step start (feedPage start window)).state
    assertTrue "idle feed has a gap" (!feed.feedLoading && feed.feedMessageIds == #[42, 44] &&
      (State.findMessage feed 43).isNone)
    let opened := (step feed (.openThread 8 "Q" none)).state
    let some panel := opened.threadPanel | throw (IO.userError "missing thread for feed gap")
    let thread (resp : MessagesResponse) := Msg.threadLoaded panel.panelId panel.historyRequestGen false (.ok resp)
    let complete := thread { page 21 q with messages := #[first, q, reply] }
    let arrived := (step opened complete).state
    assertEq "thread history fills the feed before polling" arrived.feedMessageIds #[42, 43, 44]
    assertEq "delayed move and edit keep the complete feed" (State.feedMessages (step arrived poll).state)
      #[first, q, reply]
    let gap := { arrived with feedMessageIds := #[42, 44] }
    assertEq "a stale move independently repairs feed membership" (State.applyEvent gap move).feedMessageIds #[42, 43, 44]
    let recent := (step opened (thread { page 10 reply with foundOldest := false })).state
    let rootPage := { page 21 q with foundNewest := false }
    let root := (step recent (.threadRootLoaded panel.panelId panel.historyRequestGen (.ok rootPage))).state
    assertEq "thread root history fills the feed gap" root.feedMessageIds #[42, 43, 44]
    let outside := { page 21 q with messages := #[{ first with id := 1 }, { reply with id := 99 }] }
    let bounded := (step opened (thread { outside with foundOldest := false })).state
    assertEq "thread history respects both feed boundaries" bounded.feedMessageIds #[42, 44]
    for rev in [10, 21] do
      let omitted := (step opened (thread { outside with snapshotRev := rev })).state
      assertEq s!"complete thread history at {rev} removes both omitted feed rows" omitted.feedMessageIds #[]
    let waiting := (step start (.openThread 8 "Q" none)).state
    let waiting := (step waiting complete).state
    assertTrue "thread history only populates the cache during an initial load"
      (waiting.messages == #[first, q, reply] && waiting.feedMessageIds.isEmpty)
    let installed := (step waiting (feedPage start window)).state
    let removal := Json.mkObj [("rev", toJson 20), ("type", toJson "delete_message"), ("message_ids", toJson #[43]),
      ("message_type", toJson "stream"), ("stream_id", toJson 7), ("topic", toJson "P")]
    let checkWindow (label : String) (done : Model) : IO Unit := do
      assertEq s!"{label} includes the overlapping row" done.feedMessageIds #[42, 43, 44]
      assertEq s!"{label} keeps the edited row" (State.feedMessages done) #[first, q, reply]
      assertEq s!"{label} preserves both page anchors" (done.feedHistoryAnchor, done.newestHistoryAnchor)
        (some 42, some 44)
    checkWindow "public history without events" installed
    for action in [Msg.loadOlderFeed, .loadNewerHistory] do
      let pending := (step opened action).state
      let failed := Msg.feedLoaded pending.queueEpoch pending.historyRequestGen route (.error (.message "offline"))
      let middle := thread { page 21 q with foundOldest := false, foundNewest := false }
      for (a, b) in [(middle, failed), (failed, middle)] do
        let done := (step (step pending a).state b).state
        assertTrue "pagination failed without completing either end"
          (done.feedLoad == .idle && done.feedError == "offline" && !done.feedFoundOldest && !done.feedFoundNewest)
        checkWindow "thread history across failed pagination" done
    let threadFirst := (step (step {} (.openThread 8 "Q" none)).state (.navigate route)).state
    let cachedFirst := (step threadFirst complete).state
    checkWindow "thread requested first" (step cachedFirst (feedPage threadFirst window)).state
    let closed := (step cachedFirst .closeThread).state
    checkWindow "thread closed before feed arrives" (step closed (feedPage threadFirst window)).state
    checkWindow "source-only removal" (step installed (.pollDone (.ok #[removal]))).state
    checkWindow "source-only removal with a gap" (step gap (.pollDone (.ok #[removal]))).state
    checkWindow "destination-only delivery with a gap" (step gap (.pollDone (.ok #[delivery, edit]))).state
    let refresh := (step (step installed .closeThread).state (.navigate route)).state
    let refreshed := (step refresh (feedPage refresh { window with snapshotRev := 22 })).state
    assertTrue "refresh omitted the discarded row"
      (refreshed.feedSnapshotRev == 22 && refreshed.feedMessageIds == #[42, 44] &&
        State.findMessage refreshed 43 == some q)
    assertEq "a delayed source deletion cannot restore a discarded row"
      (step refreshed (.pollDone (.ok #[removal]))).state.feedMessageIds #[42, 44]
    if route == .topic 8 "Q" then
      let cached := { waiting with
        messageRev := waiting.messageRev.insert 1 21 |>.insert 99 21
        messages := #[{ first with id := 1 }, first, q, reply, { p with id := 45 }, { reply with id := 99 }] }
      let bounded := (step cached (feedPage start window)).state
      checkWindow "bounded initial history" bounded
      let outside := removal.setObjValAs! "message_ids" #[1, 99]
      checkWindow "source removal outside the window" (State.applyEvent bounded outside)
      for oldest in [true, false] do
        let partialPage := { window with foundOldest := oldest, foundNewest := !oldest }
        let done := (step cached (feedPage start partialPage)).state
        assertEq "only the completed end is unbounded" done.feedMessageIds
          (if oldest then #[1, 42, 43, 44] else #[42, 43, 44, 99])
      for complete in [true, false] do
        let empty := { window with messages := #[], foundOldest := complete, foundNewest := complete }
        let done := (step waiting (feedPage start empty)).state
        assertEq "only a complete empty page spans the cache" done.feedMessageIds
          (if complete then #[42, 43, 44] else #[])
        assertEq "empty page has no server anchors" (done.feedHistoryAnchor, done.newestHistoryAnchor) (none, none)

  let publicReader : Model := { channels := #[{ id := 8, name := "Public" }] }
  let opened := (step publicReader (.openThread 8 "Q" none)).state
  let some panel := opened.threadPanel | throw (IO.userError "missing public thread")
  let history (m : LipWeb.Message) := Msg.threadLoaded panel.panelId panel.historyRequestGen false
    (.ok { page 21 m with foundOldest := false, foundNewest := false })
  let cachedPage := Msg.threadLoaded panel.panelId panel.historyRequestGen false (.ok { page 21 q with messages := #[q, reply] })
  let cached := (step (step opened cachedPage).state .closeThread).state
  let pending := (step cached (.openThread 8 "Q" none)).state
  let some older := pending.threadPanel | throw (IO.userError "missing older thread request")
  let delayed (m : LipWeb.Message) := Msg.threadLoaded older.panelId older.historyRequestGen false (.ok (page 21 m))
  for route in [ViewRoute.near 43, .topic 8 "Q" (some 43), .channel 8 (some 43)] do
    let start := (step cached (.navigate route)).state
    let missing := (step start (feedPage start { page 23 q with messages := #[], foundAnchor := false })).state
    assertTrue "a complete empty page cannot resolve its target from thread history"
      ((State.findMessage missing 43).isNone && missing.messageRev[43]? == some 21 &&
        missing.nearConversation.isNone && missing.feedMessageIds.isEmpty &&
        missing.feedError == "The linked message is unavailable.")
    let start := (step pending (.navigate route)).state
    let window := { page 23 q with messages := #[first, reply], foundAnchor := false, foundOldest := false }
    let neighbors := (step start (feedPage start window)).state
    let checkMissing (m : Model) (ids : Array Nat) : IO Unit :=
      assertTrue "a missing anchor stays excluded from the feed"
        (m.feedMessageIds == ids && m.absentRev.contains 43 && (State.findMessage m 43).isNone &&
          m.messageRev[43]? == some 21 &&
          m.feedError == "The linked message is unavailable.")
    let ids := if route == .near 43 then #[] else #[42, 44]
    checkMissing neighbors ids
    let loading := (step neighbors .loadOlderFeed).state
    checkMissing loading ids
    let failed := Msg.feedLoaded loading.queueEpoch loading.historyRequestGen route (.error (.message "offline"))
    checkMissing (step loading failed).state ids
    let earlier := { first with id := 41 }
    if route == .near 43 then
      let retry := (step loading (feedPage loading { window with messages := #[earlier] })).state
      assertEq "unresolved context requests a fresh center" retry.feedLoad .initial
      checkMissing retry #[]
      let restored := (step retry (feedPage retry { page 24 q with messages := #[first, q, reply] })).state
      assertEq "a fresh center clears the warning" (restored.feedMessageIds, restored.feedError) (#[42, 43, 44], "")
    let rows := if route == .near 43 then #[] else #[earlier]
    let continued := (step loading (feedPage loading { window with messages := rows, foundOldest := true })).state
    let expanded := rows.map (·.id) ++ ids
    checkMissing continued expanded
    let late := (step continued (delayed q)).state
    checkMissing late expanded
    checkMissing (step continued (delayed { q with lastEditTimestamp := some 22 })).state expanded
    assertTrue "both requests completed" (late.feedFoundOldest && late.threadPanel.any (!·.loading))
    if route != .near 43 then
      let fresh := (step late (.openThread 8 "Q" none)).state
      let some tp := fresh.threadPanel | throw (IO.userError "missing fresh thread request")
      let middle := { page 24 q with foundOldest := false, foundNewest := false }
      let restored := (step fresh (.threadLoaded tp.panelId tp.historyRequestGen false (.ok middle))).state
      assertTrue "fresh thread history restores the anchor"
        (restored.feedMessageIds == #[41, 42, 43, 44] && restored.messageRev[43]? == some 24 &&
          restored.feedError.isEmpty)

  for newer in [true, false] do
    let initialIds := if newer then #[42, 44] else #[46, 48]
    let nextIds := if newer then #[46, 47] else #[42, 43]
    let expected := if newer then #[42, 44, 45, 46, 47] else #[42, 43, 45, 46, 48]
    let window (ids : Array Nat) : MessagesResponse := { page 10 q with
      messages := ids.map fun id => { reply with id }, foundOldest := false, foundNewest := false }
    for route in [ViewRoute.channel 8, .topic 8 "Q", .near initialIds[0]!] do
      let start := (step opened (.navigate route)).state
      let feed := (step start (feedPage start (window initialIds))).state
      let pending := (step feed (if newer then .loadNewerHistory else .loadOlderFeed)).state
      let continuation := feedPage pending (window nextIds)
      let thread := history { q with id := 45 }
      for (a, b) in [(thread, continuation), (continuation, thread)] do
        let done := (step (step pending a).state b).state
        assertEq "public thread fills the gap between pages without a poll" done.feedMessageIds expected
        assertEq "only server pages advance the anchors" (done.feedHistoryAnchor, done.newestHistoryAnchor)
          (expected[0]?, expected.back?)
      let marked := { pending with csrfToken := "token", unreadIds := #[initialIds[0]!] }
      assertTrue "pagination leaves a previously visible row marked unread"
        (readKeys (step marked continuation).plan).isEmpty
      if newer && route == .topic 8 "Q" then
        let live := State.applyEvent { feed with csrfToken := "token", unreadIds := #[46] } (Json.mkObj [
          ("rev", toJson 22), ("type", toJson "message"), ("flags", toJson #["read"]),
          ("message", (messageJson 47 8 "live").setObjValAs! "subject" "Q")])
        let marked := State.applyEvent live (Json.mkObj [("rev", toJson 23), ("type", toJson "update_message_flags"),
          ("messages", toJson #[47]), ("flag", toJson "read"), ("op", toJson "remove")])
        assertTrue "the live row is visible and marked unread beyond the gap"
          (marked.feedMessageIds == #[42, 44, 47] && State.isMessageUnread marked 47)
        let caughtUp := step (step marked .loadNewerHistory).state continuation
        assertRead caughtUp.plan "mark-read:46" #[46]
      let complete := feedPage pending { window nextIds with foundOldest := !newer, foundNewest := newer }
      let beyond := history { q with id := if newer then 49 else 40 }
      for (a, b) in [(beyond, complete), (complete, beyond)] do
        let done := (step (step pending a).state b).state
        assertEq "thread history extends a completed end in either response order" done.feedMessageIds
          (if newer then #[42, 44, 46, 47, 49] else #[40, 42, 43, 46, 48])
        assertEq "thread history leaves the server boundaries intact" (done.feedHistoryAnchor, done.newestHistoryAnchor)
          (expected[0]?, expected.back?)

private def checkProjections (label : String) (m : Model) (cache : Array LipWeb.Message) (feed : Array Nat)
    (thread : Array LipWeb.Message) (qReplies pReplies : Nat) (error : String := "") (stars : Array Nat := #[]) :
    IO Unit := do
  assertEq s!"{label} cache" m.messages cache
  assertEq s!"{label} feed" m.feedMessageIds feed
  assertEq s!"{label} panel" (m.threadPanel.map (·.messages)) (some thread)
  assertEq s!"{label} root" (m.threadPanel.bind (·.rootMessageId)) (thread[0]?.map (·.id))
  assertEq s!"{label} warning" m.feedError error
  assertEq s!"{label} stars" m.starredIds stars
  let count (sid : Nat) (topic : String) :=
    let root : LipWeb.Message := { id := 42, senderId := 2, senderFullName := "Bob", streamId := some sid, subject := topic }
    ((State.threadSummaryFor m sid root).map (·.replyCount)).getD 0
  assertEq s!"{label} channel replies" (count 8 "Q", count 7 "P") (qReplies, pReplies)

private def testMissingAnchorOrder : IO Unit := do
  let step := Update.update ()
  let p : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 7, subject := "P" }
  let q := { p with streamId := some 8, subject := "Q", lastMovedTimestamp := some 20 }
  let page : MessagesResponse := { snapshotRev := 20, messages := #[q], foundAnchor := true, foundOldest := true, foundNewest := true }
  let empty := { page with snapshotRev := 22, messages := #[], foundAnchor := false }
  let window := { empty with messages := #[{ q with id := 42 }, { q with id := 44 }] }
  let removal := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 20), ("type", toJson "delete_message"), ("message_ids", toJson #[43]),
    ("message_type", toJson "stream"), ("stream_id", toJson 7), ("topic", toJson "P")]])
  let row := ((messageJson 43 8 "live").setObjValAs! "subject" "Q").setObjValAs! "last_moved_timestamp" 20
  let delivery := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 23), ("type", toJson "message"), ("message", row)]])
  let move := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 23), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 7), ("orig_subject", toJson "P"), ("new_stream_id", toJson 8),
    ("subject", toJson "Q"), ("edit_timestamp", toJson 20), ("message", row)]])
  for route in [ViewRoute.topic 8 "Q" (some 43), .channel 8 (some 43), .near 43] do
    let start (rows : Array LipWeb.Message) :=
      (step (step { messages := rows } (.openThread 8 "Q" none)).state (.navigate route)).state
    let pending := start #[p]
    let some tp := pending.threadPanel | throw (IO.userError "missing Q thread")
    let older := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok page)
    let feed := feedPage pending window
    let checkMissing (m : Model) : IO Unit := do
      assertTrue "the feed owns the missing link" (m.absentRev.contains 43 && m.feedSnapshotRev == 22 && m.route == route)
      assertEq "an older thread cannot restore the anchor" m.feedMessageIds (if route == .near 43 then #[] else #[42, 44])
      assertEq "the missing link warning survives" m.feedError State.unavailableAnchorError
    let provisional := (step pending older).state
    assertEq "older thread temporarily installs Q" provisional.messageRev[43]? (some 20)
    assertEq "the provisional move is visible before the feed arrives" provisional.feedMessageIds #[43]
    -- Q supersedes P even when the miss already ruled out displaying Q.
    for threadFirst in [true, false] do
      let finish (resp : MessagesResponse) :=
        let miss := feedPage pending resp
        if threadFirst then (step provisional miss).state else (step (step pending miss).state older).state
      let done := finish window
      checkMissing done
      let global := route == .near 43
      checkProjections "provisional Q omitted" done window.messages (if global then #[] else #[42, 44])
        window.messages 1 0 State.unavailableAnchorError
      assertTrue "both orders retain Q ownership without its body" ((State.findMessage done 43).isNone &&
        done.messageRev[43]? == some 20 && done.lastConversation[43]? == some (.topic 8 "q"))
      assertTrue "omitted anchor is discarded" (done.absentRev.contains 43)
      checkProjections "omitted provisional root" (finish empty) #[] #[] #[] 0 0 State.unavailableAnchorError
    for rows in [#[p], #[]] do
      let missing := (step (start rows) feed).state
      let evicted := (step missing removal).state
      assertTrue "source cache was evicted" ((State.findMessage evicted 43).isNone && evicted.deletedRev[43]? == some 20)
      checkMissing evicted
      checkMissing (step evicted older).state
    let missing := (step (start #[]) (feedPage pending empty)).state
    assertTrue "complete empty feed has no pagination anchors" (missing.absentRev.contains 43 &&
      missing.feedSnapshotRev == 22 && missing.route == route &&

      missing.feedFoundOldest && missing.feedFoundNewest && missing.feedHistoryAnchor.isNone &&
      missing.newestHistoryAnchor.isNone && missing.feedError == State.unavailableAnchorError)
    assertTrue "navigation drops the missing link warning" (step missing (.navigate .saved)).state.feedError.isEmpty
    let fresh := (step missing (.openThread 8 "Q" none)).state
    assertTrue "newer thread request" (fresh.threadPanel.any (·.loading))
    let some panel := fresh.threadPanel | throw (IO.userError "missing fresh Q thread")
    let thread (response : MessagesResponse) := Msg.threadLoaded panel.panelId panel.historyRequestGen false (.ok response)
    let root := (step fresh (thread { empty with foundOldest := false })).state
    let concurrent := (step pending (.openThread 8 "Q" none)).state
    let newerFirst := (step concurrent (thread { page with snapshotRev := 23 })).state
    let neighbor := { q with id := 44 }
    let withNeighbor := (step (start #[neighbor]) (.openThread 8 "Q" none)).state
    let partialPage := thread { page with snapshotRev := 23, foundNewest := false }
    for done in bothOrders withNeighbor partialPage (feedPage withNeighbor empty) do
      checkProjections "newer thread confirms only 43" done #[q, neighbor]
        (if route == .near 43 then #[] else #[43]) #[q, neighbor] 2 0
      assertTrue "only 43 was refreshed" (done.messageRev[43]? == some 23 && !done.messageRev.contains 44)
      assertTrue "restored target has no warning" done.feedError.isEmpty
    for done in bothOrders withNeighbor (thread { page with snapshotRev := 23 }) (feedPage withNeighbor empty) do
      checkProjections "complete thread omits 44" done #[q] (if route == .near 43 then #[] else #[43]) #[q] 1 0
    for result in [step fresh (thread { page with snapshotRev := 23 }), step root (.threadRootLoaded panel.panelId panel.historyRequestGen (.ok { page with snapshotRev := 23 })),
        step missing delivery, step missing move, step newerFirst (feedPage pending empty)] do
      let restored := result.state
      assertTrue "fresh evidence clears the warning" (restored.feedError.isEmpty && restored.messageRev[43]? == some 23)

      if route == .near 43 then
        assertTrue "unresolved link reloads at Q" (restored.feedLoad == .initial && restored.nearConversation.isNone &&
          restored.nearPreview == some (.topic 8 "q") && restored.feedMessageIds.isEmpty)
        let .request (.inl op) _ ← taskFor result.plan "load-feed" | throw (IO.userError "missing near reload")
        assertTrue "reload requests the centered link" (op.request.url.contains "anchor=43&num_before=100&num_after=100" &&
          op.request.url.contains (Util.urlEncode (Api.narrowJson route).compress))
        let centered := (step restored (feedPage restored { page with snapshotRev := 24, messages := window.messages.insertIdx! 1 q })).state
        assertEq "fresh center resolves the conversation" centered.feedMessageIds #[42, 43, 44]
      else
        assertEq "fresh evidence restores an empty feed" restored.feedMessageIds #[43]
    if route != .near 43 then
      for event in [delivery, move] do
        let live := (step pending event).state
        let done := (step live feed).state
        assertTrue "live delivery survives an older feed" (done.feedMessageIds == #[42, 43, 44] &&
          done.messageRev[43]? == some 23 && done.feedError.isEmpty)

private def checkCenterReload (before : Model) (result : Web.Step Api.AppEffects Model Msg Unit) : IO Unit := do
  let next := result.state
  assertEq "omitted center is evicted" (State.findMessage next 43) none
  assertTrue "omitting the center invalidates the entire page" (next.route == .near 43 &&
    next.historyRequestGen > before.historyRequestGen && next.feedLoad == .initial &&
    next.nearConversation.isNone && next.nearPreview.isNone && next.feedMessageIds.isEmpty &&
    next.feedHistoryAnchor.isNone && next.newestHistoryAnchor.isNone)
  let .request (.inl op) _ ← taskFor result.plan "load-feed" | throw (IO.userError "missing center reload")
  assertTrue "reload requests the same centered link" (op.request.url.contains "anchor=43&num_before=100&num_after=100&include_anchor=true" &&
    op.request.url.contains (Util.urlEncode (Api.narrowJson (.near 43)).compress))

private def testOmittedNearCenter : IO Unit := do
  let step := Update.update ()
  let route := ViewRoute.near 43
  let start := (step (step {} (.navigate route)).state (.openThread 8 "R" none)).state
  let some tp := start.threadPanel | throw (IO.userError "missing R panel")
  let row (topic : String) (id : Nat) : LipWeb.Message :=
    { id, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := topic }
  let page : MessagesResponse := {
    snapshotRev := 22, messages := #[42, 43, 44].map (row "R")
    foundAnchor := true, foundOldest := false, foundNewest := false }
  let complete := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok {
    snapshotRev := 23, messages := #[row "R" 42, row "R" 44]
    foundAnchor := true, foundOldest := true, foundNewest := true })
  let early := (step start complete).state
  let retry := step early (feedPage start page)
  assertTrue "a delayed centered page also reloads after the omission" (retry.state.feedLoad == .initial &&
    retry.state.feedMessageIds.isEmpty && retry.state.nearConversation.isNone && (State.findMessage retry.state 43).isNone)
  let _ ← taskFor retry.plan "load-feed"
  let loaded := (step start (feedPage start page)).state
  let pending := (step loaded .loadOlderFeed).state
  assertTrue "R is centered with pagination in flight" (pending.nearConversation == some (.topic 8 "r") &&
    pending.feedMessageIds == #[42, 43, 44] && pending.feedLoad == .older &&
    pending.feedHistoryAnchor == some 42 && pending.newestHistoryAnchor == some 44)
  let reload := step pending complete
  let fresh := reload.state
  assertEq "complete R evicts the center" (State.findMessage fresh 43) none
  assertEq "omitting the center invalidates the entire page"
    (fresh.historyRequestGen, fresh.nearConversation, fresh.feedMessageIds)
    (pending.historyRequestGen + 1, none, #[])
  assertTrue "center reload discards both anchors" (fresh.route == route && fresh.feedLoad == .initial &&
    fresh.feedHistoryAnchor.isNone && fresh.newestHistoryAnchor.isNone)
  let stale := feedPage pending { page with messages := #[row "R" 41] }
  let waiting := step fresh stale
  assertTrue "stale pagination cannot finish the reload" (waiting.state.feedLoad == .initial &&
    waiting.state.historyRequestGen == fresh.historyRequestGen && waiting.state.feedMessageIds.isEmpty &&
    !waiting.state.messageRev.contains 41 && waiting.plan.directives.isEmpty)
  let .request (.inl op) reply ← taskFor reload.plan "load-feed" | throw (IO.userError "missing center reload")
  assertTrue "reload resolves the near link again" (op.request.url.contains (Util.urlEncode (Api.narrowJson route).compress) &&
    op.request.url.contains "anchor=43&num_before=100&num_after=100&include_anchor=true")
  for moved in [false, true] do
    let rows := if moved then #[(messageJson 43 8 "moved").setObjValAs! "subject" "S"] else #[]
    let body := Json.mkObj [("snapshot_rev", toJson 23), ("messages", Json.arr rows), ("found_anchor", toJson moved)]
    let .pure result := reply (.ok { status := 200, body := body.compress.toUTF8 })
      | throw (IO.userError "missing center response")
    let done := (step waiting.state result).state
    assertTrue "replacement page completed" (!done.feedLoading)
    if moved then
      assertTrue "moved center resolves in S" (done.nearConversation == some (.topic 8 "s") &&
        done.feedMessageIds == #[43] && done.feedError.isEmpty)
    else
      assertTrue "deleted center leaves no neighbors" (done.nearConversation.isNone &&
        done.feedMessageIds.isEmpty && done.feedError == State.unavailableAnchorError)
  for response in [{ page with snapshotRev := 24 }, { page with messages := #[41, 43, 45].map (row "S") }] do
    let before := (step start (feedPage start response)).state
    let after := step before complete
    assertTrue "a newer center or a different topic keeps its page" (after.state.nearConversation == before.nearConversation &&
      after.state.feedMessageIds == before.feedMessageIds && after.state.messageRev[43]? == some response.snapshotRev &&
      State.findMessage after.state 43 == response.messages[1]? && after.state.historyRequestGen == before.historyRequestGen &&
      !after.state.feedLoading && !(after.plan.keys.map (·.value)).contains "load-feed")

  let q := (step start (feedPage start { page with snapshotRev := 21, messages := #[42, 43, 44].map (row "Q") })).state
  let empty := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok {
    snapshotRev := 23, messages := #[], foundAnchor := false, foundOldest := true, foundNewest := true })
  let before := (step q empty).state
  assertTrue "complete R leaves the Q center in place" (before.nearConversation == some (.topic 8 "q") &&
    before.feedMessageIds == #[42, 43, 44] && before.feedHistoryAnchor == some 42 && before.newestHistoryAnchor == some 44)
  let move := Json.mkObj [("rev", toJson 22), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson "Q"), ("subject", toJson "R")]
  let deletion := Json.mkObj [("rev", toJson 23), ("type", toJson "delete_message"), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("topic", toJson "R")]
  let deleteOnly := Msg.pollDone (.ok #[deletion])
  let deleted := step q deleteOnly
  checkCenterReload q deleted
  assertEq "deletion without the move reloads once" deleted.state.historyRequestGen (q.historyRequestGen + 1)
  let newer := (step start (feedPage start { page with snapshotRev := 24, messages := #[42, 43, 44].map (row "S") })).state
  let kept := step newer deleteOnly
  assertTrue "an older R deletion leaves the newer S center intact" (State.findMessage kept.state 43 == some (row "S" 43) &&
    kept.state.nearConversation == some (.topic 8 "s") && kept.state.feedMessageIds == #[42, 43, 44] &&
    kept.state.historyRequestGen == newer.historyRequestGen && !kept.plan.keys.any (·.value == "load-feed"))
  let unavailable := step { q with feedError := State.unavailableAnchorError } deleteOnly
  assertTrue "deletion does not retry an unavailable link" (unavailable.state.feedError == State.unavailableAnchorError &&
    unavailable.state.historyRequestGen == q.historyRequestGen && !unavailable.plan.keys.any (·.value == "load-feed"))
  let moved := step before (.pollDone (.ok #[move]))
  checkCenterReload before moved
  checkCenterReload moved.state (step moved.state (.pollDone (.ok #[deletion])))
  checkCenterReload before (step before (.pollDone (.ok #[move, deletion])))
  checkCenterReload before (step before (.threadStarted before.queueEpoch 8 "R" 43 (.ok (22, some 8))))
  let refreshing := State.resetFeed before route
  let delayed := { page with messages := #[row "R" 43] }
  checkCenterReload refreshing (step refreshing (feedPage refreshing delayed))
  for prior in [early, { before with feedError := State.unavailableAnchorError }] do
    let after := step prior (.pollDone (.ok #[move]))
    assertTrue "an uncached or unavailable center needs no new request"
      (after.state.historyRequestGen == prior.historyRequestGen && !(after.plan.keys.map (·.value)).contains "load-feed")

private def testCompleteThreadRoot : IO Unit := do
  let step := Update.update ()
  let .ok registration := JsonCodec.decodeBootstrap (Json.mkObj [
    ("snapshot_rev", toJson 20), ("unread_msgs", Json.mkObj [("mentions", toJson #[42]),
      ("streams", Json.arr #[Json.mkObj [("stream_id", toJson 8), ("topic", toJson "R"),
        ("unread_message_ids", toJson #[42])]])])]) | throw (IO.userError "missing root registration")
  let registered := State.installRegistration { route := .near 43, csrfToken := "token" } registration
  let start := (step registered (.openThread 8 "R" none)).state
  let some tp := start.threadPanel | throw (IO.userError "missing R panel")
  let row (id : Nat) : LipWeb.Message := { id, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "R" }
  let mention := { row 42 with flags := #["mentioned"] }
  let recent : MessagesResponse := {
    snapshotRev := 21, messages := #[row 43, row 44], foundAnchor := true, foundOldest := false, foundNewest := true }
  let feed := (step start (feedPage start recent)).state
  let history := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok { recent with snapshotRev := 22 })
  let partialPage := step feed history
  let _ ← taskFor partialPage.plan "load-thread-root"
  let pending := partialPage.state
  assertTrue "partial thread waits for its root" (pending.completeTopicSnapshots.isEmpty &&
    pending.threadPanel.any fun t => t.loadingRoot && !t.foundOldest && t.messages == recent.messages)
  let singleton : MessagesResponse := {
    snapshotRev := 23, messages := #[mention], foundAnchor := false, foundOldest := true, foundNewest := true }
  let partialResponse := Msg.threadRootLoaded tp.panelId tp.historyRequestGen (.ok { singleton with foundNewest := false })
  let partialRoot := step pending partialResponse
  assertTrue "partial root keeps earlier pagination and existing replies" (partialRoot.state.completeTopicSnapshots.isEmpty &&
    partialRoot.state.threadPanel.any fun t => !t.loadingRoot && !t.foundOldest && t.messages.map (·.id) == #[42, 43, 44])
  assertTrue "partial root defers the unread mention" ((readKeys partialRoot.plan).isEmpty &&
    State.isUnreadFor partialRoot.state mention && State.totalMentionUnreads partialRoot.state == 1)
  let _ ← taskFor (step partialRoot.state .loadEarlierThread).plan "load-thread"
  let cached := (State.acceptBackgroundHistory pending (.topic 8 "R") { singleton with snapshotRev := 22 } #[]).1
  let linked := (step cached (.navigate (.topic 8 "R" (some 42)))).state
  let topicPage := feedPage linked { singleton with foundAnchor := true }
  let provisional := step linked partialResponse
  assertTrue "partial root exposes the anchor without reading it" (provisional.state.feedMessageIds == #[42] &&
    provisional.state.feedHandledReadIds.isEmpty && (readKeys provisional.plan).isEmpty)
  assertRead (step provisional.state topicPage).plan "mark-read:42" #[42]
  let feedFirst := step linked topicPage
  assertRead feedFirst.plan "mark-read:42" #[42]
  assertEq "a later partial root does not repeat the feed read" (readKeys (step feedFirst.state partialResponse).plan) []
  let complete := step linked (.threadRootLoaded tp.panelId tp.historyRequestGen (.ok singleton))
  assertRead complete.plan "mark-thread-read:42" #[42]
  assertEq "the initial feed respects a complete root read" (readKeys (step complete.state topicPage).plan) []
  let arrival := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 24), ("type", toJson "message"),
    ("message", (messageJson 45 8 "new reply").setObjValAs! "subject" "R")]])
  for rows in [#[], #[mention]] do
    let root := Msg.threadRootLoaded tp.panelId tp.historyRequestGen (.ok { singleton with messages := rows })
    let result := step pending root
    assertEq "complete root removes stale replies from the cache" result.state.messages rows
    assertEq "complete root records only the server snapshot"
      (result.state.completeTopicSnapshots.getD (8, "r") #[]) #[(23, rows.map (·.id))]
    assertTrue "complete root finishes the panel" (result.state.threadPanel.any fun t =>
      !t.loadingRoot && t.foundOldest && t.messages == rows && t.rootMessageId == rows[0]?.map (·.id) &&
      t.emptyAtRev == (if rows.isEmpty then some 23 else none))
    checkCenterReload pending result
    if rows.isEmpty then
      assertEq "empty root has nothing to read" (readKeys result.plan) []
    else
      assertRead result.plan "mark-thread-read:42" #[42]
      assertEq "the pending feed remembers the root read" result.state.feedHandledReadIds #[42]
      let paused := { pending with threadPanel := pending.threadPanel.map fun t => { t with markReadPaused := true } }
      for blocked in [State.suppressReads pending #[42], { pending with csrfToken := "" }, paused] do
        assertEq "complete root respects read controls" (readKeys (step blocked root).plan) []
      let overlap := State.resetFeed start (.topic 8 "R")
      let topic := feedPage overlap singleton
      for (a, b) in [(topic, history), (history, topic)] do
        let first := step overlap a
        let second := step first.state b
        assertEq "the feed reads the root once" (readKeys first.plan ++ readKeys second.plan) ["mark-read:42"]
        let done := step second.state root
        assertEq "complete root does not repeat the feed read" (readKeys done.plan) []
        assertTrue "root completion clears handled IDs" (done.state.threadPanel.any (·.handledReadIds.isEmpty))
    for done in bothOrders pending root arrival do
      assertTrue "a newer reply survives a complete root in either order"
        (done.messages.map (·.id) == (rows.map (·.id)).push 45 && done.messageRev[45]? == some 24 &&
          done.threadPanel.any fun t => t.messages == done.messages && t.emptyAtRev.isNone)

private def checkNoUnreads (m : Model) : IO Unit := do
  assertTrue "no unread IDs or conversation buckets"
    (m.unreadIds.isEmpty && m.unreadStreamEntries.isEmpty && m.unreadTopics.isEmpty &&
      m.unreadDmEntries.isEmpty && State.totalAllUnreads m == 0)
  assertTrue "no direct or wildcard mentions"
    (m.unreadMentionIds.isEmpty && m.unreadWildcards.isEmpty && State.totalMentionUnreads m == 0)

private def testCompleteTopicHistory : IO Unit := do
  let .ok registration := JsonCodec.decodeBootstrap (Json.mkObj [
    ("snapshot_rev", toJson 21), ("starred_messages", toJson #[43]), ("unread_msgs", Json.mkObj [
      ("mentions", toJson #[43]), ("streams", Json.arr #[Json.mkObj [("stream_id", toJson 8),
        ("topic", toJson "R"), ("unread_message_ids", toJson #[43])]])])])
    | throw (IO.userError "missing R registration")
  let pending := State.installRegistration {
    route := .channel 8, threadPanel := some { streamId := 8, topic := "R" } } registration
  assertTrue "registration has a starred mention without its body" (pending.messages.isEmpty &&
    pending.unreadRev[43]? == some 21 && pending.unreadTopics[43]? == some "r" &&
    pending.unreadMentionIds == #[43] && pending.starredIds == #[43])
  let some tp := pending.threadPanel | throw (IO.userError "missing R panel")
  let row (id : Nat) : LipWeb.Message := {
    id, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "R"
    flags := if id == 43 then #["mentioned", "starred"] else #[] }
  let page : MessagesResponse := {
    snapshotRev := 22, messages := #[row 42, row 43], foundAnchor := true, foundOldest := true, foundNewest := true }
  for kept in [#[row 42], #[]] do
    let complete := Msg.threadLoaded tp.panelId tp.historyRequestGen false
      (.ok { page with snapshotRev := 23, messages := kept })
    let omitted := if kept.isEmpty then #[42, 43] else #[43]
    for done in bothOrders pending (feedPage pending page) complete do
      let some panel := done.threadPanel | throw (IO.userError "lost R panel")
      checkNoUnreads done
      assertTrue "omission drops all star evidence for 43" (done.starredIds.isEmpty && done.liveStars.isEmpty)
      assertEq "both orders retain only the confirmed unstar for 42" done.starredRev
        (.ofList [(42, if kept.isEmpty then 22 else 23)])
      assertEq "both orders retain the same cache" done.messages kept
      assertEq "both orders retain R ownership" done.lastConversation (.ofArray (page.messages.map (·.id, .topic 8 "r")))
      assertEq "both orders retain the same revisions" done.messageRev
        (.ofArray (page.messages.map fun m => (m.id, if omitted.contains m.id then 22 else 23)))
      assertEq "complete R wins in either arrival order" panel.messages kept
      assertEq "only confirmed rows remain in the feed" done.feedMessageIds (kept.map (·.id))
      assertEq "both orders retain the same move evidence" panel.prunedMovedIds omitted
      for id in omitted do
        assertTrue "omitted row retains only its prior revision and owner" ((State.findMessage done id).isNone &&
          done.messageRev[id]? == some 22 && done.lastConversation[id]? == some (.topic 8 "r"))
    for (topic, rev) in [("r", 24), ("s", 21), ("s", 22), ("s", 23)] do
      let prior := { pending with
        unreadTopics := .ofList [(43, topic)], unreadRev := .ofList [(43, rev)]
        starredRev := .ofList [(43, rev)], liveStars := .ofList [(43, ⟨43, rev, some (.topic 8 topic)⟩)] }
      for done in bothOrders prior (feedPage prior page) complete do
        assertTrue "newer or differently scoped mentions survive" (done.unreadIds == #[43] &&
          done.unreadMentionIds == #[43] && done.unreadStreamEntries == #[(8, #[43])] &&
          done.unreadTopics == prior.unreadTopics && done.unreadRev == prior.unreadRev)
        assertEq "a star newer than the omission or in S after the R body survives"
          (done.starredIds, done.starredRev[43]?, done.liveStars[43]?)
          (if rev > 22 then (#[43], some rev, prior.liveStars[43]?) else (#[], none, none))
    let newer := feedPage pending { page with snapshotRev := 24, messages := kept.push (row 45) }
    for done in bothOrders pending newer complete do
      assertTrue "a newer reply survives either arrival order" (done.messageRev[45]? == some 24 &&
        (State.findMessage done 45) == some (row 45) && done.threadPanel.any (·.messages == kept.push (row 45)))
  let snapshot (m : Model) (rev : Nat) (rows : Array LipWeb.Message) :=
    (State.acceptThreadHistory m (m.threadPanel.getD tp) { page with snapshotRev := rev, messages := rows } true).1
  let gone := snapshot pending 23 #[row 42]
  checkNoUnreads gone
  assertTrue "the omission includes revision 23 only in R" (!State.canOpenThreadAt gone 43 8 "R" 23 &&
    State.canOpenThreadAt gone 43 8 "S" 23 && State.canOpenThreadAt gone 43 8 "R" 24)
  let back := snapshot (snapshot gone 24 page.messages) 24 page.messages
  assertEq "a return preserves earlier coverage and a retry adds no duplicate"
    (back.completeTopicSnapshots.getD (8, "r") #[]) #[(23, #[42]), (24, #[42, 43])]

private def testOmittedDestinationHistory : IO Unit := do
  let step := Update.update ()
  let root : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 7 }
  let q := State.startThread { messages := #[root] } 43 7 "Q" 22 (some 7)
  let opened := (step q (.openThread 7 "Q" (some 43))).state
  let route := ViewRoute.topic 7 "R" (some 43)
  let pending := (step opened (.navigate route)).state
  let miss : MessagesResponse := {
    snapshotRev := 24, messages := #[], foundAnchor := false, foundOldest := true, foundNewest := true }
  let missing := (step pending (feedPage pending miss)).state
  let retry := State.resetFeed missing route
  let visible := (State.reconcileFeed (State.resetFeed missing (.channel 7)) #[43]).1
  assertTrue "Q is still provisional in the panel, channel and retry"
    (missing.provisionalContentIds == #[43] && missing.threadPanel.any (·.messages == q.messages) &&
      visible.feedMessageIds == #[43] && retry.outsideAnchor.any (·.2 == 22))
  let r := { root with subject := "R" }
  let neighbor := { r with id := 44 }
  let page := { miss with snapshotRev := 23, messages := #[r, neighbor], foundAnchor := true }
  for before in [visible, retry] do
    let done := (State.reconcileHistory before route page #[]).cache
    assertTrue "merging a neighbor cannot restore the superseded Q row"
      (done.messages == #[neighbor] && done.messageRev[43]? == some 23 && done.lastConversation[43]? == some (.topic 7 "r") &&
        done.feedMessageIds.isEmpty && done.provisionalContentIds.isEmpty && done.outsideAnchor.isNone &&
        done.threadPanel.any fun tp => tp.messages.isEmpty && tp.rootMessageId.isNone && tp.prunedMovedIds == #[43])

private def topicMove (rev id : Nat) (source destination mode : String) : Json :=
  Json.mkObj [("rev", toJson rev), ("type", toJson "update_message"), ("message_id", toJson id),
    ("stream_id", toJson 7), ("orig_subject", toJson source), ("subject", toJson destination),
    ("propagate_mode", toJson mode)]

private def testMovedUnreadOrders : IO Unit := do
  let step := Update.update ()
  let .ok registration := JsonCodec.decodeBootstrap (Json.mkObj [
    ("snapshot_rev", toJson 20), ("unread_msgs", Json.mkObj [("mentions", toJson #[43]),
      ("streams", Json.arr #[Json.mkObj [("stream_id", toJson 7), ("topic", toJson "P"),
        ("unread_message_ids", toJson #[43])]])])]) | throw (IO.userError "missing unread registration")
  let route := ViewRoute.topic 8 "Q" (some 43)
  let pending := (step { route, csrfToken := "token" } (.reRegisterDone (.ok registration))).state
  assertTrue "P owns the registered mention" (pending.unreadTopics[43]? == some "p" &&
    pending.unreadRev[43]? == some 20 && State.totalMentionUnreads pending == 1)
  let wire := (messageJson 43 8 "moved").setObjValAs! "subject" "Q"
  let move := Json.mkObj [("rev", toJson 21), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 7), ("orig_subject", toJson "P"), ("new_stream_id", toJson 8),
    ("subject", toJson "Q"), ("flags", toJson #["mentioned"]), ("message", wire)]
  let removal := Json.mkObj [("rev", toJson 22), ("type", toJson "delete_message"), ("message_id", toJson 43),
    ("message_type", toJson "stream"), ("stream_id", toJson 8), ("topic", toJson "Q")]
  let missing : MessagesResponse := {
    snapshotRev := 22, messages := #[], foundAnchor := false, foundOldest := true, foundNewest := true }
  let redelivery := Json.mkObj [("rev", toJson 21), ("type", toJson "message"),
    ("message", wire.setObjValAs! "flags" #["mentioned"])]
  for event in [move, redelivery] do
    for done in bothOrders pending (feedPage pending missing) (.pollDone (.ok #[event, removal])) do
      checkNoUnreads done
      assertTrue "missing Q cannot restore the deleted body" ((State.findMessage done 43).isNone &&
        done.feedMessageIds.isEmpty && done.feedError == State.unavailableAnchorError)
  let absent := (step pending (feedPage pending missing)).state
  let transferred := State.applyEvent absent redelivery
  assertTrue "redelivery transfers the unread without reviving the missing body"
    (transferred.unreadStreamEntries == #[(8, #[43])] && transferred.unreadTopics[43]? == some "q" &&
      transferred.unreadRev[43]? == some 21 && (State.findMessage transferred 43).isNone)
  let some q := JsonCodec.decodeMessage wire #["mentioned"] | throw (IO.userError "missing Q")
  let history := feedPage pending { missing with messages := #[q], foundAnchor := true }
  let poll := Msg.pollDone (.ok #[move])
  for (a, b) in [(history, poll), (poll, history)] do
    let first := step pending a
    let second := step first.state b
    if let .feedLoaded .. := a then
      assertTrue "history cannot mark P's unread in Q" (readKeys first.plan).isEmpty
    let reads := [first, second].filter fun result => !(readKeys result.plan).isEmpty
    let [read] := reads | throw (IO.userError "expected exactly one mark-read for Q")
    assertRead read.plan "mark-read:43" #[43]
    assertTrue "43 is visible and owned by Q" (second.state.feedMessageIds == #[43] &&
      second.state.unreadTopics[43]? == some "q" && State.isUnreadFor second.state q)
  let unread := Json.mkObj [("rev", toJson 23), ("type", toJson "update_message_flags"),
    ("messages", toJson #[43]), ("flag", toJson "read"), ("op", toJson "remove")]
  for before in [pending, (step pending history).state] do
    let marked := step before (.pollDone (.ok #[move, unread]))
    assertTrue "explicit mark-unread wins even when the move reveals 43"
      (State.isMessageUnread marked.state 43 && (readKeys marked.plan).isEmpty)

  let opened := (step pending (.openThread 8 "Q" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing destination thread")
  let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false
    (.ok { missing with messages := #[q], foundAnchor := true })
  let loaded := step opened thread
  assertTrue "thread history cannot mark P's unread in Q" (readKeys loaded.plan).isEmpty
  for before in [opened, loaded.state] do
    let arrived := step before poll
    assertRead arrived.plan "mark-read:43" #[43]
    let done := step arrived.state thread
    assertTrue "thread history does not repeat the poll's read request" (readKeys done.plan).isEmpty
    assertTrue "Q owns the visible thread unread" (done.state.threadPanel.any (·.messages == #[q]) && State.isUnreadFor done.state q)
    let paused := { before with threadPanel := before.threadPanel.map fun t => { t with markReadPaused := true } }
    for kept in [step paused poll, step before (.pollDone (.ok #[move, unread]))] do
      assertTrue "paused and explicitly unread threads suppress both auto-reads"
        (State.isUnreadFor kept.state q && (readKeys kept.plan).isEmpty)
      for (a, b) in [(history, thread), (thread, history)] do
        let first := step kept.state a
        let second := step first.state b
        assertTrue "neither delayed history reverses the decision"
          ((readKeys first.plan).isEmpty && (readKeys second.plan).isEmpty && State.isUnreadFor second.state q)

  let channel := (step { route := .channel 7, csrfToken := "token" } (.reRegisterDone (.ok registration))).state
  let r := { q with streamId := some 7, subject := "R" }
  let page := { missing with messages := #[r], foundAnchor := true }
  let cached := (step channel (feedPage channel page)).state
  assertTrue "channel history caches R while P owns the unread"
    (cached.messageRev[43]? == some 22 && cached.unreadTopics[43]? == some "p" && !State.isUnreadFor cached r)
  let feed := (step cached (.navigate (.topic 7 "R"))).state
  let opened := (step cached (.openThread 7 "R" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing R panel")
  let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok page)
  for (pending, history, key) in [(feed, feedPage feed page, "mark-read:43"), (opened, thread, "mark-thread-read:43")] do
    let first := step pending (.pollDone (.ok #[topicMove 21 43 "P" "Q" "change_one"]))
    assertEq "Q's unread cannot be read in R" (readKeys first.plan) []
    assertEq "the intermediate move transfers ownership to Q" first.state.unreadTopics[43]? (some "q")
    let second := step first.state (.pollDone (.ok #[topicMove 22 43 "Q" "R" "change_one"]))
    assertRead second.plan key #[43]
    let done := step second.state history
    assertEq "R history does not repeat the poll read" (readKeys done.plan) []
    assertTrue "R history finished with the transferred unread" (!done.state.feedLoading &&
      done.state.threadPanel.all (!·.loading) && State.isUnreadFor done.state r)

private def testPendingReadsAcrossRename : IO Unit := do
  let advance (model : Model) (msg : Msg) : IO Model := do
    let result := Update.update () model msg
    assertEq s!"no auto-read on {repr result.state.route} during rename" (readKeys result.plan) []
    return result.state
  let p : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 7, subject := "P" }
  let openBoth (route : ViewRoute) : IO Model := do
    let feed ← advance { csrfToken := "token", messages := #[p], messageRev := .ofList [(43, 20)] } (.navigate route)
    advance feed (.openThread 7 "P" (some 43))
  let loadThread (m : Model) (page : MessagesResponse) : IO Model := do
    let some tp := m.threadPanel | throw (IO.userError "missing rename panel")
    advance m (.threadLoaded tp.panelId tp.historyRequestGen false (.ok page))
  let unread := Json.mkObj [("rev", toJson 21), ("type", toJson "update_message_flags"),
    ("messages", toJson #[43]), ("flag", toJson "read"), ("op", toJson "remove")]
  let rename := topicMove 22 43 "P" "Q" "change_all"
  let q := { p with subject := "Q" }
  let page : MessagesResponse := {
    snapshotRev := 22, messages := #[q], foundAnchor := true, foundOldest := true, foundNewest := true }
  let near ← openBoth (.near 43)
  let marked ← advance near (.pollDone (.ok #[unread]))
  let threadFirst ← loadThread marked { page with snapshotRev := 21, messages := #[p] }
  assertTrue "P history finishes while the centered feed is pending" (threadFirst.feedLoading &&
    threadFirst.threadPanel.any fun tp => !tp.loading && tp.messages == #[p] && State.isUnreadFor threadFirst p)
  let topic ← openBoth (.topic 7 "Q")
  let markedTopic ← advance topic (.pollDone (.ok #[unread]))
  let feedFirst ← advance markedTopic (feedPage markedTopic { page with snapshotRev := 21, messages := #[] })
  assertTrue "Q history finishes while P is pending" (!feedFirst.feedLoading && feedFirst.feedMessageIds.isEmpty &&
    feedFirst.threadPanel.any (·.loading) && State.isUnreadFor feedFirst p)
  for (before, events) in [(threadFirst, #[rename]), (feedFirst, #[rename]), (marked, #[rename]), (near, #[unread, rename])] do
    let current ← advance before (.pollDone (.ok events))
    let some tp := current.threadPanel | throw (IO.userError "missing redirected panel")
    assertTrue "rename reloads Q with the unread root" (tp.topic == "Q" && tp.loading && tp.messages == #[q] &&
      tp.historyRequestGen > 0 && State.isUnreadFor current q)
    assertTrue "both views retain the unread without recording an issued read"
      (tp.suppressedReadIds == #[43] && current.suppressedReadIds == #[43] &&
        tp.handledReadIds.isEmpty && current.feedHandledReadIds.isEmpty)
    let centered := current.route == .near 43
    assertTrue "only the centered feed reloads" (current.feedLoading == centered &&
      (if centered then current.historyRequestGen > before.historyRequestGen else current.feedMessageIds == #[43]))
    let thread ← loadThread current page
    let done ← if centered then advance thread (feedPage thread page) else pure thread
    assertTrue "both histories finish without reversing the unread" (State.isUnreadFor done q &&
      !done.feedLoading && done.feedMessageIds == #[43] && done.threadPanel.any fun t => !t.loading && t.messages == #[q])
    assertTrue "both views still suppress 43 after history" (done.suppressedReadIds == #[43] &&
      done.threadPanel.any (·.suppressedReadIds == #[43]))

  let same ← advance marked (.navigate (.near 43))
  assertEq "same-route navigation keeps the feed decision" same.suppressedReadIds #[43]
  let changed ← advance marked (.navigate (.topic 7 "P"))
  assertTrue "navigation resets only the feed decision" (changed.suppressedReadIds.isEmpty &&
    changed.threadPanel.any (·.suppressedReadIds == #[43]))
  let pPage := { page with snapshotRev := 21, messages := #[p] }
  let _ ← advance changed (feedPage changed pPage)
  let closed ← advance marked .closeThread
  let reopened ← advance closed (.openThread 7 "P" (some 43))
  assertTrue "reopening resets only the panel decision" (reopened.suppressedReadIds == #[43] &&
    reopened.threadPanel.any (·.suppressedReadIds.isEmpty))
  let _ ← loadThread reopened pPage
  let fresh := State.replaceQueue marked "fresh"
  assertTrue "queue replacement clears both decisions" (fresh.suppressedReadIds.isEmpty &&
    fresh.threadPanel.any (·.suppressedReadIds.isEmpty))
  let read := (unread.setObjValAs! "op" "add").setObjValAs! "rev" 22
  let allRead := (read.setObjValAs! "all" true).setObjValAs! "messages" (#[] : Array Nat)
  for event in [read, allRead] do
    let cleared ← advance marked (.pollDone (.ok #[event]))
    assertTrue "read confirmation clears both decisions" (!State.isMessageUnread cleared 43 &&
      cleared.suppressedReadIds.isEmpty && cleared.threadPanel.any (·.suppressedReadIds.isEmpty))

  let anchored ← openBoth (.topic 7 "P" (some 43))
  let oldP := { pPage with snapshotRev := 20 }
  let loaded ← loadThread anchored oldP
  let miss := { page with messages := #[], foundAnchor := false }
  let missing ← advance anchored (feedPage anchored miss)
  let pruned ← advance loaded (feedPage loaded miss)
  assertTrue "anchored P history evicts 43 only from P" ((State.findMessage missing 43).isNone &&
    missing.absentRev[43]? == some #[(.stream (some 7) (some "p"), 22)] && !missing.deletedRev.contains 43)
  assertTrue "the completed P panel remembers its evicted row" (pruned.threadPanel.any fun tp =>
    !tp.loading && tp.messages.isEmpty && tp.emptyAtRev.isNone && tp.prunedMovedIds == #[43])

  let missP := feedPage loaded { miss with snapshotRev := 23 }
  let toQ := topicMove 21 43 "P" "Q" "change_one"
  let toP := topicMove 22 43 "Q" "P" "change_one"
  let toS := topicMove 23 43 "P" "S" "change_all"
  let sPage := { page with snapshotRev := 23, messages := #[{ p with subject := "S" }] }
  let checkS (source : Model) (events : Array Json) (lateMiss : Bool) : IO Unit := do
    let followed := Update.update () source (.pollDone (.ok events))
    let .request (.inl op) _ ← taskFor followed.plan "load-thread" | throw (IO.userError "missing S reload")
    let current ← if lateMiss then advance followed.state missP else pure followed.state
    assertTrue "the return to P lets the panel follow the rename to S"
      (current.threadPanel.any (fun tp => tp.topic == "S" && tp.loading) &&
        op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 7 "S")).compress))
    assertThreadReply 7 "S" 43 (← loadThread current sPage)
  for missFirst in [true, false] do
    let before ← if missFirst then advance loaded missP else pure loaded
    let away ← advance before (.pollDone (.ok #[toQ]))
    let back ← advance away (.pollDone (.ok #[toP]))
    if missFirst then
      assertTrue "the omitted return restores P's rename evidence without a body"
        (away.threadPanel.any (·.prunedMovedIds.isEmpty) && back.messageRev[43]? == some 22 &&
          back.threadPanel.any fun tp => tp.messages.isEmpty && tp.prunedMovedIds == #[43])
    checkS before #[toQ, toP, toS] (!missFirst)
    checkS back #[toS] (!missFirst)

    let channel ← advance before (.navigate (.channel 7))
    let destination := feedPage channel sPage
    let returned ← advance channel (.pollDone (.ok #[toP]))
    checkS (← advance returned destination) #[toQ, toS] false
    let cached ← advance channel destination
    let leave := Msg.pollDone (.ok #[toQ])
    let delivery := Json.mkObj [("type", toJson "message"), ("rev", toJson 22),
      ("message", (messageJson 43 7 "returned").setObjValAs! "subject" "P")]
    let history ← advance cached (.navigate (.topic 7 "P"))
    for (pending, evidence) in [(cached, Msg.pollDone (.ok #[toP])), (cached, .pollDone (.ok #[delivery])),
        (history, feedPage history { oldP with snapshotRev := 22 })] do
      for returned in bothOrders pending leave evidence do
        assertTrue s!"a delayed return preserves P rename evidence behind S history (miss={missFirst})"
          (returned.messages == sPage.messages && returned.messageRev[43]? == some 23 &&
            returned.lastConversation[43]? == some (.topic 7 "s") &&
            returned.threadPanel.any fun tp => tp.topic == "P" && tp.messages.isEmpty && tp.prunedMovedIds == #[43])
        checkS returned #[toS] false

  let away ← advance loaded (.pollDone (.ok #[toQ]))
  let stale ← advance away (feedPage away oldP)
  assertTrue "P history from before the partial move cannot restore rename evidence"
    (stale.messageRev[43]? == some 21 && (State.findMessage stale 43).any (·.subject == "Q") &&
      stale.threadPanel.any (·.prunedMovedIds.isEmpty))

  let .ok registration := JsonCodec.decodeBootstrap (Json.mkObj [("queue_id", toJson "fresh"), ("snapshot_rev", toJson 20)])
    | throw (IO.userError "missing P registration")
  let fresh ← advance loaded (.reRegisterDone (.ok registration))
  assertTrue "registration clears P while both histories load" (fresh.messages.isEmpty && fresh.feedLoading &&
    fresh.threadPanel.any fun tp => tp.loading && tp.messages.isEmpty && tp.prunedMovedIds.isEmpty)
  let missed ← advance fresh (feedPage fresh miss)
  let delayed ← loadThread missed oldP
  assertTrue "the scoped miss rejects the delayed P row but remembers 43 for the rename"
    ((State.findMessage delayed 43).isNone && delayed.threadPanel.any fun tp =>
      !tp.loading && tp.emptyAtRev.isNone && tp.prunedMovedIds == #[43])
  let restarted ← advance loaded (.reRegisterDone (.ok { registration with snapshotRev := 0 }))
  assertTrue "a restart clears the old P cache at revision zero" (restarted.queueSnapshotRev == 0 &&
    restarted.messages.isEmpty && restarted.feedLoading && restarted.threadPanel.any (·.loading))
  let zeroMiss := feedPage restarted { miss with snapshotRev := 2 }
  let missingZero ← advance restarted zeroMiss
  let zeroPage := { oldP with snapshotRev := 0 }
  let zero ← loadThread missingZero zeroPage
  let zeroFirst ← advance (← loadThread restarted zeroPage) zeroMiss
  for done in [zero, zeroFirst] do
    assertTrue "both orders retain revision-zero ownership and rename evidence without the P row"
      ((State.findMessage done 43).isNone && done.messages.isEmpty && done.messageRev[43]? == some 0 &&
        done.lastConversation[43]? == some (.topic 7 "p") &&
        done.threadPanel.any fun tp => !tp.loading && tp.prunedMovedIds == #[43])
  let details := Json.mkObj [("type", toJson "stream"), ("stream_id", toJson 7), ("topic", toJson "P"),
    ("mentioned", toJson false), ("wildcard_mentioned", toJson false), ("unmuted_stream_msg", toJson true)]
  let remove := (unread.setObjValAs! "all" false).setObjValAs! "message_details" (Json.mkObj [("43", details)])
  let wire := (messageJson 43 7 "moved").mergeObj (Json.mkObj [("subject", toJson "Q"), ("flags", Json.arr #[])])
  let move := rename.mergeObj (Json.mkObj [("message_ids", toJson #[43]), ("affected_message_ids", toJson #[43]),
    ("topic", toJson "Q"), ("flags", Json.arr #[]), ("message", wire)])
  let some row := JsonCodec.decodeMessage wire | throw (IO.userError "missing unread Q row")
  for (source, rev) in [(missing, 22), (pruned, 22), (delayed, 22), (zero, 2), (zeroFirst, 2)] do
    let remove := remove.setObjValAs! "rev" (rev - 1)
    let move := move.setObjValAs! "rev" rev
    let split ← advance source (.pollDone (.ok #[remove]))
    checkNoUnreads split
    assertTrue "the missing source still records the explicit unread" (State.isReadSuppressed split 43)
    for (before, events) in [(source, #[remove, move]), (split, #[move])] do
      let result := Update.update () before (.pollDone (.ok events))
      let current := result.state
      assertEq "the rename does not mark 43 read" (readKeys result.plan) []
      assertTrue "the rename delivers the explicit unread in Q"
        (State.isReadSuppressed current 43 && State.isUnreadFor current row &&
          current.threadPanel.any fun tp => tp.topic == "Q" && tp.loading && tp.messages == #[row])
      let .request (.inl op) _ ← taskFor result.plan "load-thread" | throw (IO.userError "missing Q reload")
      assertTrue "the panel reloads Q" (op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 7 "Q")).compress))
      let done ← loadThread current { page with snapshotRev := rev, messages := #[row] }
      assertTrue "Q history keeps 43 unread" (State.isUnreadFor done row && done.threadPanel.any (!·.loading))
      assertThreadReply 7 "Q" 43 done
  let deleted := Json.mkObj [("type", toJson "delete_message"), ("rev", toJson 22), ("message_id", toJson 43)]
  let unversioned := Json.mkObj [("type", toJson "delete_message"), ("message_id", toJson 43)]
  let ignored ← advance missingZero (.pollDone (.ok #[unversioned]))
  assertTrue "a missing revision cannot manufacture a deletion at zero" (!ignored.deletedRev.contains 43)
  for rev in [0, 2] do
    let removed ← advance missingZero (.pollDone (.ok #[deleted.setObjValAs! "rev" rev]))
    let gone ← loadThread removed zeroPage
    assertTrue s!"deletion at revision {rev} rules out revision-zero rename evidence"
      (gone.deletedRev[43]? == some rev && gone.messages.isEmpty && gone.threadPanel.any fun tp =>
        !tp.loading && tp.messages.isEmpty && tp.prunedMovedIds.isEmpty)
  let gone ← advance loaded (.pollDone (.ok #[deleted]))
  assertTrue "a deletion is not a move" (gone.threadPanel.any fun tp => tp.messages.isEmpty && tp.prunedMovedIds.isEmpty)
  let removed ← advance fresh (.pollDone (.ok #[deleted]))
  let gone ← loadThread removed oldP
  assertTrue "delayed P history cannot turn a deletion into a move" (gone.deletedRev[43]? == some 22 &&
    gone.threadPanel.any fun tp => !tp.loading && tp.messages.isEmpty && tp.prunedMovedIds.isEmpty)
  for newer in [read, allRead, deleted, read.setObjValAs! "rev" 21, deleted.setObjValAs! "rev" 21] do
    let stale ← advance missing (.pollDone (.ok #[newer, remove]))
    assertTrue "a superseded unread cannot suppress reads" (!State.isReadSuppressed stale 43)

private def testPartialMoveBeforeRename : IO Unit := do
  let step := Update.update ()
  let p : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 7, subject := "P" }
  let s := { p with subject := "S" }
  let q := { p with id := 44, subject := "Q" }
  let channel := (step {} (.navigate (.channel 7))).state
  let opened := (step channel (.openThread 7 "P" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing P panel")
  let page : MessagesResponse := {
    snapshotRev := 23, messages := #[s, q], foundAnchor := true, foundOldest := true, foundNewest := true }
  let cached := (step opened (feedPage channel page)).state
  let stale := Msg.threadLoaded tp.panelId tp.historyRequestGen false
    (.ok { page with snapshotRev := 20, messages := #[p, { p with id := 44 }] })
  let split := Msg.pollDone (.ok #[topicMove 21 43 "P" "S" "change_one"])
  let rename := (topicMove 22 44 "P" "Q" "change_all").setObjValAs! "affected_message_ids" #[44]
  let pruned := (step cached stale).state
  assertEq "both P rows were superseded" (pruned.threadPanel.map (·.prunedMovedIds)) (some #[43, 44])
  let moved := (step pruned split).state
  assertEq "the partial move removes 43 from P's rename evidence" (moved.threadPanel.map (·.prunedMovedIds)) (some #[44])
  -- Late P history can still report 43 after the partial move has been processed.
  for before in [moved, (step (step cached split).state stale).state] do
    assertEq "late P history cannot undo the partial move" (before.threadPanel.map (·.prunedMovedIds)) (some #[44])
    let result := step before (.pollDone (.ok #[rename]))
    assertTrue "S/43 cannot veto the rename of P/44" (result.state.threadPanel.any fun t =>
      t.topic == "Q" && t.loading && t.messages == #[q] && t.historyRequestGen > tp.historyRequestGen)
    let .request (.inl op) _ ← taskFor result.plan "load-thread" | throw (IO.userError "missing Q reload")
    assertTrue "the panel requests Q history" (op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 7 "Q")).compress))

private def testAutoReadBatches : IO Unit := do
  let step := Update.update ()
  let openBoth (route : ViewRoute) :=
    let feed := (step { csrfToken := "token" } (.navigate route)).state
    (step feed (.openThread 8 "q" none)).state
  let delivery (id : Nat) := Json.mkObj [("rev", toJson id), ("type", toJson "message"),
    ("message", (messageJson id 8 "text").setObjValAs! "subject" "Q"), ("flags", toJson (#[] : Array String))]
  for (route, key) in [(ViewRoute.topic 8 "Q", "mark-read:"), (.channel 8, "mark-thread-read:")] do
    let first := step (openBoth route) (.pollDone (.ok #[delivery 43]))
    let second := step first.state (.pollDone (.ok #[delivery 44]))
    assertRead first.plan (key ++ "43") #[43]
    assertRead second.plan (key ++ "44") #[44]
    assertTrue "a second poll cannot replace the first read" (readKeys first.plan != readKeys second.plan)
    assertTrue "both views track both deliveries while loading" (second.state.feedMessageIds == #[43, 44] &&
      second.state.threadPanel.any fun t => t.messages.map (·.id) == #[43, 44] && t.handledReadIds == #[43, 44])
    let batch := step second.state (.pollDone (.ok #[delivery 46, delivery 45]))
    assertRead batch.plan (key ++ "45,46") #[45, 46]

  let pending := openBoth (.topic 8 "Q")
  let some tp := pending.threadPanel | throw (IO.userError "missing pending Q panel")
  let q : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "", streamId := some 8, subject := "Q" }
  let page : MessagesResponse := {
    snapshotRev := 22, messages := #[q], foundAnchor := true, foundOldest := true, foundNewest := true }
  let feed := feedPage pending page
  let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok page)
  let unread := Json.mkObj [("rev", toJson 23), ("type", toJson "update_message_flags"),
    ("messages", toJson #[43]), ("flag", toJson "read"), ("op", toJson "remove")]
  let marked := step pending (.pollDone (.ok #[unread]))
  assertTrue "mark-unread arrived before either view saw 43" (marked.state.feedMessageIds.isEmpty &&
    marked.state.threadPanel.any (·.messages.isEmpty) && (readKeys marked.plan).isEmpty)
  let localMark := step { pending with unreadIds := #[43] } (.markUnreadFrom 43 false)
  assertTrue "marking the topic unread pauses its matching thread"
    (localMark.state.threadPanel.any fun t => t.markReadPaused && t.suppressedReadIds == #[43])
  let channel := openBoth (.channel 8)
  for subject in ["Q", "Other"] do
    let visible := { channel with messages := #[{ q with subject }], feedMessageIds := #[43] }
    let marked := step visible (.markUnreadFrom 43 false)
    assertEq "a channel mark pauses only the matching thread" (marked.state.threadPanel.map (·.markReadPaused))
      (some (subject == "Q"))
  for before in [marked.state, localMark.state] do
    assertTrue "an explicit mark is separate from issued reads" (before.suppressedReadIds == #[43] &&
      before.feedHandledReadIds.isEmpty && before.threadPanel.any fun t =>
        t.suppressedReadIds == #[43] && t.handledReadIds.isEmpty)
    for (a, b) in [(feed, thread), (thread, feed)] do
      let first := step before a
      let second := step first.state b
      assertTrue "both histories preserve an explicit mark-unread" ((readKeys first.plan).isEmpty &&
        (readKeys second.plan).isEmpty && State.isUnreadFor second.state q && second.state.feedMessageIds == #[43] &&
        second.state.feedHandledReadIds.isEmpty && second.state.suppressedReadIds == #[43] &&
        second.state.threadPanel.any fun t => t.handledReadIds.isEmpty && t.suppressedReadIds == #[43])
  for (a, b, key) in [(feed, thread, "mark-read:43"), (thread, feed, "mark-thread-read:43")] do
    let first := step { pending with unreadIds := #[43] } a
    assertRead first.plan key #[43]
    assertTrue "the other pending view does not repeat the read" (readKeys (step first.state b).plan).isEmpty

  let linked := (step pending (.navigate (.topic 8 "Q" (some 43)))).state
  let linkedFeed := feedPage linked page
  let edit := Json.mkObj [("rev", toJson 24), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("message", (messageJson 43 8 "mention").setObjValAs! "subject" "Q"), ("flags", toJson #["mentioned"])]
  let poll := Msg.pollDone (.ok #[edit])
  let marked := step linked (.pollDone (.ok #[unread]))
  let revealed := step marked.state poll
  assertTrue "the next poll reveals the explicitly unread mention in both views"
    (marked.state.messages.isEmpty && revealed.state.feedMessageIds == #[43] &&
      revealed.state.unreadMentionIds == #[43] && revealed.state.threadPanel.any (·.messages.map (·.id) == #[43]))
  for (a, b) in [(linkedFeed, thread), (thread, linkedFeed)] do
    let first := step revealed.state a
    let second := step first.state b
    assertTrue "neither poll nor either history reverses the explicit unread"
      ([marked, revealed, first, second].all (fun s => (readKeys s.plan).isEmpty) && State.isUnreadFor second.state q)

  let loaded := step { linked with unreadIds := #[43] } thread
  assertRead loaded.plan "mark-thread-read:43" #[43]
  let arrived := step loaded.state poll
  let done := step arrived.state linkedFeed
  assertTrue "a delayed anchor edit and feed page respect the thread history read"
    (loaded.state.feedMessageIds.isEmpty && arrived.state.feedMessageIds == #[43] &&
      (readKeys arrived.plan).isEmpty && (readKeys done.plan).isEmpty)
  let arrived := step pending poll
  assertRead arrived.plan "mark-thread-read:43" #[43]
  assertTrue "a thread-only poll read also reaches the pending feed"
    (arrived.state.feedMessageIds.isEmpty && (readKeys (step arrived.state feed).plan).isEmpty)
  let other := (step pending (.openThread 8 "P" none)).state
  let arrived := step other (.pollDone (.ok #[delivery 43]))
  assertRead arrived.plan "mark-read:43" #[43]
  assertTrue "a feed-only poll read reaches the pending thread before the row does"
    (arrived.state.threadPanel.any fun t => t.messages.isEmpty && t.handledReadIds == #[43])

  let later := { q with id := 44 }
  let visible := step { channel with unreadIds := #[44] }
    (feedPage channel { page with messages := #[{ q with subject := "P" }, later] })
  let marked := step visible.state (.markUnreadFrom 43 false)
  let some panel := channel.threadPanel | throw (IO.userError "missing channel's Q panel")
  let done := step marked.state (.threadLoaded panel.panelId panel.historyRequestGen false
    (.ok { page with messages := #[later] }))
  assertTrue "the channel tail pauses Q even when only its second row belongs to Q"
    (marked.state.threadPanel.any (fun t => t.markReadPaused && t.suppressedReadIds == #[43, 44]) &&
      done.state.threadPanel.any (fun t => !t.loading && t.messages == #[later]) && State.isUnreadFor done.state later &&
      [visible, marked, done].all (fun s => (readKeys s.plan).isEmpty))
  let opened := (step { pending with messages := #[q], unreadIds := #[43] } (.openThread 8 "Q" (some 43))).state
  let marked := step opened (.markUnreadFrom 43 true)
  let closed := step marked.state .closeThread
  let done := step closed.state feed
  assertTrue "closing the thread preserves its unread action in the pending topic feed"
    (closed.state.threadPanel.isNone && closed.state.suppressedReadIds == #[43] &&
      done.state.feedMessageIds == #[43] && State.isUnreadFor done.state q &&
      [marked, closed, done].all (fun s => (readKeys s.plan).isEmpty))

private def testMissingAnchorScope : IO Unit := do
  let step := Update.update ()
  let p : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 7, subject := "P" }
  let q := { p with streamId := some 8, subject := "Q", lastMovedTimestamp := some 20 }
  let neighbors := #[{ q with id := 42 }, { q with id := 44 }]
  let page : MessagesResponse := { snapshotRev := 20, messages := neighbors, foundAnchor := false, foundNewest := true, foundOldest := true }
  let empty := { page with messages := #[] }
  let topic := ViewRoute.topic 8 "q" (some 43)
  for route in [topic, .channel 8 (some 43), .near 43] do
    for sid in [7, 8] do
      let row := { p with streamId := some sid, flags := #["starred"] }
      let panel := (step {} (.openThread sid "P" none)).state
      let pending := (step panel (.navigate route)).state
      let some tp := pending.threadPanel | throw (IO.userError "missing P thread")
      let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false
        (.ok { page with snapshotRev := 19, messages := #[row], foundAnchor := true })
      let global := route == .near 43
      let keep := !global && (route == topic || sid != 8)
      for done in bothOrders pending thread (feedPage pending page) do
        checkProjections "scoped absence" done (if keep then neighbors.insertIdx! 1 row else neighbors)
          (if global then #[] else #[42, 44]) (if keep then #[row] else #[]) 1 (if keep && sid == 7 then 1 else 0)
          State.unavailableAnchorError (if keep then #[43] else #[])
        assertEq "only P keeps its own revision" ((State.findMessage done 43).bind fun _ => done.messageRev[43]?) (if keep then some 19 else none)
        assertTrue "P never confirms a missing Q link" (done.absentRev.contains 43 && done.route == route)

    let unrelated := { p with id := 45 }
    let wire (name : String) (ts : Nat) :=
      ((messageJson 43 8 "delivery").setObjValAs! "subject" name).setObjValAs! "last_moved_timestamp" ts
    let delivery (row : Json) := Json.mkObj [("rev", toJson 19), ("type", toJson "message"), ("message", row)]
    let edit := Json.mkObj [("rev", toJson 19), ("type", toJson "update_message"), ("message_id", toJson 43),
      ("stream_id", toJson 8), ("orig_subject", toJson "Q"), ("edit_timestamp", toJson 19),
      ("message", wire "Q" 19)]
    for same in [true, false] do
      let openPanel := if same then Msg.openThread 8 "Q" none else .openThread 7 "P" none
      let opened := (step { messages := #[q, unrelated], messageRev := .ofList [(43, 20)] } openPanel).state
      let pending := (step opened (.navigate route)).state
      for stale in [delivery (wire "Q" 19), delivery (wire "R" 20), edit] do
        let poll := Msg.pollDone (.ok #[stale.setObjValAs! "flags" #["wildcard_mentioned"]])
        assertEq "live freshness rejects the stale snapshot" (step pending poll).state.messages pending.messages
        for done in bothOrders pending poll (feedPage pending page) do
          checkProjections "rejected delivery" done (neighbors.push unrelated)
            (if route == .near 43 then #[] else #[42, 44]) (if same then neighbors else #[unrelated]) 1 1
            State.unavailableAnchorError
          assertTrue "rejected delivery cannot confirm an omission" (done.absentRev.contains 43 &&
            done.messageRev[43]? == some 20 && !done.feedLoading)
          if route == topic && stale == delivery (wire "R" 20) then
            assertTrue "missing Q leaves R unread in the same stream"
              (done.unreadIds == #[43] && done.unreadStreamEntries == #[(8, #[43])] &&
                done.unreadTopics[43]? == some "r" && done.unreadDmEntries.isEmpty &&
                done.unreadWildcards[43]? == some (8, "r") && State.totalMentionUnreads done == 1)
          else checkNoUnreads done
      if route != .near 43 then
        let neighbor := { q with id := 44 }
        let opened := (step { messages := #[neighbor, unrelated] } openPanel).state
        let pending := (step opened (.navigate route)).state
        let live := Msg.pollDone (.ok #[(delivery (wire "Q" 21)).setObjValAs! "rev" 21])
        let fresh := { q with senderFullName := "", content := "delivery", lastMovedTimestamp := some 21 }
        for done in bothOrders pending live (feedPage pending empty) do
          checkProjections "live restoration of an empty feed" done #[fresh, neighbor, unrelated] #[43]
            (if same then #[fresh, neighbor] else #[unrelated]) 2 1
        if same then
          let some tp := pending.threadPanel | throw (IO.userError "missing overlapping Q thread")
          let older := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok { page with messages := #[neighbor] })
          for done in bothOrders (step pending live).state older (feedPage pending empty) do
            checkProjections "older neighbor cannot join restored feed" done #[fresh, neighbor, unrelated] #[43]
              #[fresh, neighbor] 2 1

private def scopedStar (op : String) (topic : String := "Q") (id : Nat := 43) : Json :=
  let detail := Json.mkObj [("type", toJson "stream"), ("stream_id", toJson 8), ("topic", toJson topic)]
  Json.mkObj [("rev", toJson (if op == "add" then 21 else 22)), ("type", toJson "update_message_flags"), ("messages", toJson #[id]),
    ("op", toJson op), ("flag", toJson "starred"), ("message_details", Json.mkObj [(toString id, detail)])]

private def testGlobalStarOmission : IO Unit := do
  let step := Update.update ()
  let opened := (step {} (.openThread 8 "R" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing R panel")
  let pending := (step opened (.navigate (.near 43))).state
  let star := Msg.pollDone (.ok #[(scopedStar "add" "S").setObjValAs! "rev" 23])
  let miss := feedPage pending {
    snapshotRev := 24, messages := #[], foundAnchor := false, foundOldest := true, foundNewest := true }
  let r : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "R" }
  let delayed := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok {
    snapshotRev := 22, messages := #[r], foundAnchor := true, foundOldest := true, foundNewest := false })
  for omitted in bothOrders pending star miss do
    let late := (step omitted delayed).state
    for done in [omitted, late] do
      assertTrue "a global miss clears the uncached S star even with a delayed R body"
        (done.messages.isEmpty && done.starredIds.isEmpty && done.starredRev.isEmpty && done.liveStars.isEmpty)
    assertEq "the omitted body still identifies its former topic" late.lastConversation[43]? (some (.topic 8 "r"))

private def testUnreadRevisionOrders : IO Unit := do
  let step := Update.update ()
  let pending := (step { selfUserId := 1 } (.navigate .mentions)).state
  let stream := (messageJson 43 8 "original").setObjValAs! "subject" "Q"
  let dm := Json.mkObj [("id", toJson 43), ("type", toJson "private"), ("sender_id", toJson 2),
    ("display_recipient", Json.arr #[Json.mkObj [("id", toJson 1)], Json.mkObj [("id", toJson 2)]])]
  for wire in [stream, dm] do
    let some row := JsonCodec.decodeMessage wire #["mentioned"] | throw (IO.userError "missing mentioned row")
    let edited := { row with content := "edited" }
    let history := feedPage pending {
      snapshotRev := 22, messages := #[edited], foundAnchor := true, foundOldest := true, foundNewest := true }
    let loaded := (step pending history).state
    checkNoUnreads loaded
    for kind in ["message", "update_message"] do
      let event := Json.mkObj [("type", toJson kind), ("rev", toJson 21), ("message_id", toJson 43),
        ("message", wire), ("flags", toJson #["mentioned"])]
      let poll := Msg.pollDone (.ok #[event])
      for done in bothOrders pending history poll do
        assertEq "mentions keeps the newer body" (State.feedMessages done) #[edited]
        assertEq "delivery and body revisions are independent" (done.unreadRev[43]?, done.messageRev[43]?)
          (some 21, some 22)
        assertEq "one unread delivery in either order" done.unreadIds #[43]
        assertEq "stream ownership" done.unreadStreamEntries (if wire == stream then #[(8, #[43])] else #[])
        assertEq "DM ownership" done.unreadDmEntries (if wire == dm then #[("2", #[43])] else #[])
        assertEq "one mention in either order" (done.unreadMentionIds, State.totalMentionUnreads done) (#[43], 1)
      let read := Msg.pollDone (.ok #[Json.mkObj [("type", toJson "update_message_flags"), ("rev", toJson 23),
        ("messages", toJson #[43]), ("op", toJson "add"), ("flag", toJson "read")]])
      for done in bothOrders loaded read poll do checkNoUnreads done

private def reactionOn43 (rev : Nat) : Reaction × Msg :=
  let reaction : Reaction := { emojiName := "thumbs_up", emojiCode := "1f44d", userId := 1 }
  let react := Msg.pollDone (.ok #[Json.mkObj [("type", toJson "reaction"), ("rev", toJson rev),
    ("op", toJson "add"), ("message_id", toJson 43), ("user_id", toJson reaction.userId),
    ("emoji_name", toJson reaction.emojiName), ("emoji_code", toJson reaction.emojiCode),
    ("reaction_type", toJson reaction.reactionType)]])
  (reaction, react)

private def testRevisionOrders : IO Unit := do
  let step := Update.update ()
  let p : LipWeb.Message := { id := 43, streamId := some 7, subject := "P", senderId := 2, senderFullName := "" }
  let q := { p with streamId := some 8, subject := "Q", content := "delivered" }
  let page (snapshotRev : Nat) (messages : Array LipWeb.Message) : MessagesResponse :=
    { snapshotRev, messages, foundAnchor := messages.any (·.id == 43), foundOldest := true, foundNewest := true }
  let link := ViewRoute.topic 8 "Q" (some 43)
  let publicP := { p with flags := #["read", "historical"] }
  let opened := (step { messages := #[publicP], messageRev := .ofList [(43, 10)] } (.openThread 7 "P" none)).state
  let pending := (step opened (.navigate link)).state
  let (reaction, react) := reactionOn43 22
  let patched := (step pending react).state
  assertTrue "reaction patches both copies without certifying the stale body" (patched.messageRev[43]? == some 10 &&
    patched.messages == #[{ publicP with reactions := #[reaction] }] && patched.threadPanel.any (·.messages == patched.messages))
  let reacted := { q with reactions := #[reaction] }
  for done in bothOrders pending react (feedPage pending (page 22 #[reacted])) do
    assertEq "Q history wins with one reaction" (State.feedMessages done) #[reacted]
    assertTrue "Q replaces the stale P copy" (done.messages == #[reacted] && done.messageRev[43]? == some 22 &&
      done.threadPanel.any (·.messages.isEmpty))
  let delivery (rev : Nat) := Json.mkObj [("type", toJson "message"), ("rev", toJson rev),
    ("message", (messageJson 43 8 "delivered").setObjValAs! "subject" "Q")]
  let edit := Json.mkObj [("type", toJson "update_message"), ("rev", toJson 22), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson "Q"), ("rendered_content", toJson "edited")]
  let pending := (step {} (.navigate link)).state
  let poll := Msg.pollDone (.ok #[delivery 21, edit])
  let alreadyEdited := { q with content := "newer" }
  let reflected := State.reconcileHistory {} link (page 22 #[alreadyEdited]) #[delivery 21, edit]
  assertEq "events at or before a snapshot cannot overwrite it" reflected.cacheMessages #[alreadyEdited]
  let deletion := Json.mkObj [("type", toJson "delete_message"), ("message_id", toJson 43),
    ("rev", toJson 23), ("stream_id", toJson 8), ("topic", toJson "Q")]
  let replay := State.reconcileHistory {} link (page 22 #[alreadyEdited]) #[deletion]
  assertTrue "replay carries absence even when no rows survive" (replay.cacheMessages.isEmpty &&
    replay.feedMessages.isEmpty && replay.cache.deletedRev[43]? == some 23)
  for neighbors in [#[], #[{ q with id := 42 }, { q with id := 44 }]] do
    for done in bothOrders pending poll (feedPage pending (page 20 neighbors)) do
      assertEq "delivery and edit survive an older omission" (State.findMessage done 43) (some { q with content := "edited" })
      assertTrue "edited anchor remains visible" (done.messageRev[43]? == some 22 &&
        done.feedMessageIds.contains 43 && done.feedError.isEmpty)
    for initial in [#[p], #[]] do
      let opened := (step { messages := initial, messageRev := .ofArray (initial.map (·.id, 10)) }
        (.openThread 8 "Q" none)).state
      let pending := (step opened (.navigate link)).state
      let some tp := pending.threadPanel | throw (IO.userError "missing Q panel")
      let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 20 #[q]))
      let feed := feedPage pending (page 22 neighbors)
      for rev in [19, 22] do
        let stale := Msg.pollDone (.ok #[(delivery rev).setObjValAs! "flags" #["mentioned"]])
        -- Exercise all six interleavings of both reads and the queued delivery.
        for (first, a, b) in [(feed, thread, stale), (thread, feed, stale), (stale, thread, feed)] do
          for done in bothOrders (step pending first).state a b do
            assertTrue "the latest Q revision supersedes P in every order" ((State.findMessage done 43).isNone &&
              done.messageRev[43]? == some (max rev 20) && done.lastConversation[43]? == some (.topic 8 "q"))
            assertEq "omission keeps warning" done.feedError State.unavailableAnchorError
            assertEq "no resurrection in feed" done.feedMessageIds (neighbors.map (·.id))
            assertEq "no resurrection in thread" (done.threadPanel.map (·.messages)) (some neighbors)
            checkNoUnreads done
            let fresh := State.applyEvent done (delivery 23)
            assertTrue "later Q restores the link" (fresh.feedError.isEmpty && fresh.feedMessageIds.contains 43)
      for (name, rev) in [("P", 19), ("Q", 23)] do
        let row := (messageJson 43 (if name == "P" then 7 else 8) "delivery").setObjValAs! "subject" name
        let event := ((delivery rev).setObjValAs! "message" row).setObjValAs! "flags" #["wildcard_mentioned"]
        for done in bothOrders pending feed (.pollDone (.ok #[event])) do
          let sid := if name == "P" then 7 else 8
          assertTrue "a narrow omission preserves unrelated or newer unread deliveries"
            (done.unreadIds == #[43] && done.unreadStreamEntries == #[(sid, #[43])] &&
              done.unreadDmEntries.isEmpty && done.unreadTopics[43]? == some name.toLower &&
              done.unreadWildcards[43]? == some (sid, name.toLower) && State.totalMentionUnreads done == 1)
  let star := { q with flags := #["starred"] }
  let remove := Json.mkObj [("type", toJson "delete_message"), ("message_id", toJson 43),
    ("rev", toJson 21), ("stream_id", toJson 8), ("topic", toJson "Q")]
  let pending := (step {
      messages := #[{ p with flags := #["starred"] }], starredIds := #[43],
      messageRev := .ofList [(43, 10)], starredRev := .ofList [(43, 10)] } (.navigate .saved)).state
  for done in bothOrders pending (feedPage pending (page 20 #[star])) (.pollDone (.ok #[remove])) do
    assertTrue "Q deletion clears Saved and cache" (done.messages.isEmpty && done.starredIds.isEmpty &&
      done.feedMessageIds.isEmpty && done.starredRev[43]? == some 21)
  let sourceLoss := ((remove.setObjValAs! "stream_id" 7).setObjValAs! "topic" "P").setObjValAs! "rev" 20
  for done in bothOrders pending (feedPage pending (page 20 #[star])) (.pollDone (.ok #[sourceLoss])) do
    assertTrue "same-commit public destination survives source removal"
      (State.feedMessages done == #[star] && done.starredIds == #[43] && !done.deletedRev.contains 43)
  let sourceDelete := (sourceLoss.setObjValAs! "rev" 21).setObjValAs! "message_type" "stream"
  let globalDelete := Json.mkObj [("type", toJson "delete_message"), ("message_id", toJson 43), ("rev", toJson 21)]
  let linkP := ViewRoute.topic 7 "P" (some 43)
  for (event, row, route, allowed) in [(sourceDelete, q, link, true), (sourceDelete, p, link, false),
      (globalDelete, q, link, false), (sourceDelete, p, linkP, false), (globalDelete, q, .near 43, false)] do
    let deleted := (step {} (.pollDone (.ok #[event]))).state
    let linked := (step deleted (.navigate route)).state
    let pending := (step linked (.openThread (row.streamId.getD 0) row.subject none)).state
    let some tp := pending.threadPanel | throw (IO.userError "missing panel after deletion")
    let history := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 21 #[row]))
    for done in bothOrders pending history (feedPage pending (page 22 #[])) do
      assertTrue s!"only a same-commit destination survives as ownership evidence after a miss on {repr route}"
        (done.messages.isEmpty && done.messageRev[43]? == (if allowed then some 21 else none) &&
          done.lastConversation[43]? == (if allowed then some (.topic 8 "q") else none) &&
          done.threadPanel.any fun t => t.prunedMovedIds == (if allowed then #[43] else #[]) &&
            t.pendingRenameHops.isEmpty)
  let pending := (step {} (.navigate linkP)).state
  let opened := (step pending (.openThread 7 "P" (some 43))).state
  let some panel := opened.threadPanel | throw (IO.userError "missing P panel before deletion")
  let loaded (rev : Nat) := (step opened
    (.threadLoaded panel.panelId panel.historyRequestGen false (.ok (page rev #[p])))).state
  let miss := feedPage opened (page 22 #[])
  let rename := topicMove 24 43 "P" "S" "change_all"
  for (rev, event, keep) in [(20, sourceDelete, false), (20, globalDelete, false),
      (21, sourceDelete, false), (21, remove, true)] do
    for done in bothOrders (loaded rev) miss (.pollDone (.ok #[event])) do
      assertEq s!"P at {rev} after a miss and deletion {event.compress}"
        (done.threadPanel.map (·.prunedMovedIds)) (some (if keep then #[43] else #[]))
      assertEq "only surviving evidence can follow a whole-thread rename"
        ((State.applyEvent done rename).threadPanel.map (·.topic)) (some (if keep then "S" else "P"))
  let deletion := Msg.pollDone (.ok #[sourceDelete])
  let back := Msg.pollDone (.ok #[(topicMove 22 43 "Q" "P" "change_one").setObjValAs! "message"
    ((messageJson 43 7 "returned").setObjValAs! "subject" "P")])
  let miss := feedPage opened (page 23 #[])
  for (first, a, b) in [(deletion, back, miss), (back, deletion, miss), (miss, deletion, back)] do
    for done in bothOrders (step (loaded 20) first).state a b do
      assertTrue "a genuine return to P after deletion survives the later miss"
        (done.threadPanel.any fun t => t.messages.isEmpty && t.panelReturnRev[43]? == some 22 &&
          t.prunedMovedIds == #[43])
      assertEq "the returned row lets P follow the rename"
        ((State.applyEvent done rename).threadPanel.map (·.topic)) (some "S")
  let linked := (step (State.applyEvent {} sourceDelete) (.navigate linkP)).state
  let pending := (step linked (.openThread 8 "Q" none)).state
  let some tp := pending.threadPanel | throw (IO.userError "missing Q panel after P deletion")
  let history := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 21 #[q]))
  for done in bothOrders pending history (feedPage pending (page 22 #[])) do
    assertTrue "a later P miss still permits Q at the revision of the source deletion"
      (done.messages == #[q] && done.messageRev[43]? == some 21 &&
        done.lastConversation[43]? == some (.topic 8 "q") && !done.deletedRev.contains 43)
    let opened := (step done (.openThread 7 "P" none)).state
    let some panel := opened.threadPanel | throw (IO.userError "missing deleted P panel")
    let stale := (step opened (.threadLoaded panel.panelId panel.historyRequestGen false (.ok (page 21 #[p])))).state
    assertTrue "Q at the same revision does not turn deleted P history into rename evidence"
      (stale.messages == #[q] && stale.threadPanel.any (·.prunedMovedIds.isEmpty))
  let missed := (step linked (feedPage linked (page 22 #[]))).state
  let pending := (step missed (.navigate link)).state
  let r := { p with streamId := some 9, subject := "R" }
  for (row, rev) in [(p, 21), (r, 20)] do
    let opened := (step pending (.openThread (row.streamId.getD 0) row.subject none)).state
    let some panel := opened.threadPanel | throw (IO.userError "missing panel for delayed history")
    let delayed := Msg.threadLoaded panel.panelId panel.historyRequestGen false (.ok (page rev #[row]))
    for done in bothOrders opened (feedPage opened (page 22 #[q])) delayed do
      assertEq s!"Q at 22 cannot revive {row.subject} at {rev} as rename evidence"
        (done.threadPanel.map (·.prunedMovedIds)) (some #[])
      assertTrue "the destination survives without a stale panel return"
        (done.messages == #[q] && done.messageRev[43]? == some 22 && !done.deletedRev.contains 43 &&
          done.threadPanel.any fun t => t.messages.isEmpty && !t.panelReturnRev.contains 43)
  let omitted := State.recordMissingAnchor { route := linkP } 43 22
  let replayed := (State.reconcileHistory omitted linkP (page 20 #[p]) #[sourceDelete]).cache
  assertEq "a later P miss cannot suppress a replayed P deletion" replayed.deletedRev[43]? (some 21)
  let opened := (step { route := .saved } (.openThread 7 "P" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing P panel")
  let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 19 #[p]))
  let pending := step opened (.pollDone (.ok #[scopedStar "add"]))
  let .request (.inl op) reply ← taskFor pending.plan "saved-messages" | throw (IO.userError "missing Saved GET")
  assertTrue "Saved fetch is bounded to 43" (op.request.url.contains ("message_ids=" ++ Util.urlEncode "[43]"))
  let body := Json.mkObj [("snapshot_rev", toJson 21), ("messages", Json.arr #[
    (((delivery 21).getObjValD "message").setObjValAs! "flags" #["starred"])])]
  let .pure get := reply (.ok { status := 200, body := body.compress.toUTF8 })
    | throw (IO.userError "missing Saved result")
  let provisional := (step pending.state thread).state
  assertTrue "Q star stays pending without making P visible"
    (provisional.starredIds == #[43] && provisional.feedMessageIds.isEmpty)
  let threadFirst := step (step opened thread).state (.pollDone (.ok #[scopedStar "add"]))
  assertTrue "a star in Q requests Q even with P cached" (threadFirst.plan.keys.any (·.value == "saved-messages"))
  for done in (step threadFirst.state get).state :: bothOrders pending.state get thread do
    checkProjections "older P cannot unstar or replace Q" done #[star] #[43] #[] 1 0 "" #[43]
    assertEq "Saved row and star share the snapshot" (done.messageRev[43]?, done.starredRev[43]?) (some 21, some 21)

private def testReplayMembership : IO Unit := do
  let step := Update.update ()
  for route in [ViewRoute.saved, .mentions] do
    let saved := route == .saved
    let p : LipWeb.Message := {
      id := 43, senderId := 2, senderFullName := "Bob", streamId := some 7
      subject := "P", flags := #[if saved then "starred" else "mentioned"] }
    let q := { p with streamId := some 8, subject := "Q", lastMovedTimestamp := some 20 }
    let page : MessagesResponse := { snapshotRev := 20, messages := #[q], foundAnchor := true, foundOldest := true, foundNewest := true }
    let cleared := { q with flags := #[] }
    let event := if saved then scopedStar "remove" else
      Json.mkObj [("rev", toJson 21), ("type", toJson "update_message"), ("message_id", toJson 43), ("stream_id", toJson 8),
        ("orig_subject", toJson "Q"), ("flags", Json.arr #[])]
    for same in [true, false] do
      let start : Model := { messages := #[p], starredIds := if saved then #[43] else #[] }
      let opened := (step start (if same then .openThread 8 "Q" none else .openThread 7 "P" none)).state
      let pending := (step opened (.navigate route)).state
      let poll := Msg.pollDone (.ok #[event])
      assertEq "scoped change cannot edit P" (step pending poll).state.messages #[p]
      for done in bothOrders pending poll (feedPage pending page) do
        checkProjections "replayed loss of membership" done #[cleared] #[] (if same then #[cleared] else #[]) 1 0
        assertEq "only the edit advances the body revision" done.messageRev[43]? (some (if saved then 20 else 21))
        if saved then assertEq "unstar advances its own revision" done.starredRev[43]? (some 22)
        assertEq "rechecking the cache cannot restore lost membership" (State.reconcileFeed done #[43]).1.feedMessageIds #[]

private def savedWire (topic : String) (id : Nat) :=
  ((messageJson id 8 "saved").setObjValAs! "subject" topic).setObjValAs! "flags" #["starred"]

private def savedGet (topic : String) (rev : Nat) (plan : Web.Plan Api.AppEffects Msg) (ids returned : Array Nat)
    (limited : Bool := false) (delayed : Bool := false) : IO Msg := do
  let task ← taskFor plan "saved-messages"
  let task ← if !delayed then pure task else do
    let .request (.inr (.inl (.sleep ms))) resume := task | throw (IO.userError "missing Saved retry sleep")
    assertTrue "Saved retry waits before the GET" (ms > 0)
    pure (resume (.ok ()))
  let .request (.inl op) reply := task | throw (IO.userError "missing Saved GET")
  assertTrue "bounded Saved ID request" (op.request.method == "GET" && ids.size <= 100 &&
    op.request.url.startsWith ("/json/messages?message_ids=" ++ Util.urlEncode (toJson ids).compress ++ "&"))
  let body := Json.mkObj [("snapshot_rev", toJson rev), ("messages", Json.arr (returned.map (savedWire topic))),
    ("history_limited", toJson limited)]
  let .pure result := reply (.ok { status := 200, body := body.compress.toUTF8 })
    | throw (IO.userError "missing Saved result")
  return result

private def testLiveSavedFetch : IO Unit := do
  let step := Update.update ()
  let p : LipWeb.Message := { id := 45, senderId := 2, senderFullName := "Bob", streamId := some 7, subject := "P" }
  let q : LipWeb.Message := {
    id := 43, senderId := 2, senderFullName := "", streamId := some 8, subject := "Q"
    content := "saved", flags := #["starred"] }
  let star := Msg.pollDone (.ok #[(scopedStar "add").setObjValAs! "id" 1])
  let unstar := Msg.pollDone (.ok #[(scopedStar "remove").setObjValAs! "id" 2])
  let cancelled := step { route := .saved } (.pollDone (.ok #[scopedStar "add", scopedStar "remove"]))
  assertTrue "an unstar in the same poll cancels the fetch"
    (cancelled.plan.directives.isEmpty && cancelled.state.pendingStars.isEmpty && cancelled.state.starredIds.isEmpty)
  assertTrue "no background star fetch outside Saved" (step { route := .mentions } star).plan.directives.isEmpty
  let getAt := savedGet "Q"
  let get := getAt 21
  let opened := (step { route := .saved } (.openThread 7 "P" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing P thread")
  let previous := { p with id := 43, flags := #["starred"] }
  let oldPage := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok {
    snapshotRev := 10, messages := #[previous], foundAnchor := true, foundOldest := true, foundNewest := true })
  for historyFirst in [true, false] do
    let before := if historyFirst then (step opened oldPage).state else opened
    let request := step before star
    let response ← get request.plan #[43] #[43]
    let pending := if historyFirst then request.state else (step request.state oldPage).state
    assertEq "Saved requires Q at the star revision" pending.pendingStars #[⟨43, 21, some (.topic 8 "q")⟩]
    assertTrue "a previously starred P cannot satisfy Q" (pending.feedMessageIds.isEmpty &&
      State.findMessage pending 43 == some previous && pending.messageRev[43]? == some 10)
    let done := (step pending response).state
    assertEq "the bounded GET installs Q in Saved" (State.feedMessages done) #[q]
    assertTrue "Q completes revalidation" (done.pendingStars.isEmpty && done.messageRev[43]? == some 21)
    let moved := { q with subject := "R" }
    let later := Msg.savedMessagesLoaded pending.queueEpoch pending.savedGen #[43] (.ok {
      snapshotRev := 22, messages := #[moved], foundAnchor := true, foundOldest := true, foundNewest := true })
    assertEq "the GET can already reflect a move after the star" (State.feedMessages (step pending later).state) #[moved]
    let collapsed := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 22), ("type", toJson "update_message_flags"),
      ("messages", toJson #[43]), ("op", toJson "add"), ("flag", toJson "collapsed")]])
    assertEq "a flag cannot certify P's body" (step pending collapsed).state.messageRev[43]? (some 10)
    let current := { q with flags := #["starred", "collapsed"] }
    let getQ := Msg.savedMessagesLoaded pending.queueEpoch pending.savedGen #[43] (.ok {
      snapshotRev := 22, messages := #[current], foundAnchor := true, foundOldest := true, foundNewest := true })
    for done in bothOrders pending collapsed getQ do
      assertEq "collapsed and the authoritative Q GET agree" (State.feedMessages done) #[current]
      assertTrue "Q replaces P in the cache and clears the pending star" (done.messages == #[current] &&
        done.messageRev[43]? == some 22 && done.pendingStars.isEmpty && done.threadPanel.any (·.messages.isEmpty))
  let initial := (step {} (.navigate .saved)).state
  let ids := (Array.range 200).map (· + 101)
  let page : MessagesResponse := {
    snapshotRev := 20, messages := ids.map fun id => { q with id }
    foundAnchor := true, foundOldest := false, foundNewest := true }
  let cached := { initial with
    messages := #[q], starredIds := #[43]
    messageRev := .ofList [(43, 10)], starredRev := .ofList [(43, 10)] }
  let edit := Json.mkObj [("rev", toJson 21), ("type", toJson "update_message"), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson "Q"), ("rendered_content", toJson "edited"),
    ("flags", toJson #["starred"])]
  let delivery := Json.mkObj [("rev", toJson 21), ("type", toJson "message"),
    ("message", (savedWire "Q" 43).setObjValAs! "content" "edited")]
  for event in [edit, delivery, edit.setObjValAs! "rev" 22, delivery.setObjValAs! "rev" 22] do
    for done in bothOrders cached (feedPage cached { page with snapshotRev := 21 }) (.pollDone (.ok #[event])) do
      assertTrue "retaining a star does not extend the bounded Saved page" (done.feedMessageIds == ids &&
        State.findMessage done 43 == some { q with content := "edited" } && done.starredIds.contains 43)
  for (pageRev, starRev, getRev) in [(20, 21, 21), (21, 21, 21), (21, 21, 22), (20, 22, 22)] do
    let request := step initial (.pollDone (.ok #[(scopedStar "add").setObjValAs! "rev" starRev]))
    let response ← getAt getRev request.plan #[43] #[43]
    for done in bothOrders request.state (feedPage initial { page with snapshotRev := pageRev }) response do
      assertEq "only strictly later stars extend a bounded page" done.feedMessageIds
        (if starRev > pageRev then #[43] ++ ids else ids)
      assertEq "the live star leaves the server anchors intact" (done.feedHistoryAnchor, done.newestHistoryAnchor)
        (some 101, some 300)
      assertTrue "Saved still has older history" (!done.feedFoundOldest && done.feedFoundNewest)
  let trailing := { q with id := 44 }
  let previous := (step initial (feedPage initial { page with snapshotRev := 23, messages := #[trailing] })).state
  let pair := ((scopedStar "add").setObjValAs! "rev" 24).setObjValAs! "messages" #[43, 44]
  let batch := step previous (.pollDone (.ok #[pair]))
  for limited in [false, true] do
    let response ← savedGet "Q" 24 batch.plan #[43, 44] #[43] limited
    let next := step batch.state response
    assertEq "only a byte limit leaves the trailing ID pending" (next.state.pendingStars.map (·.id))
      (if limited then #[44] else #[])
    assertEq "a complete lookup records global absence for the omitted suffix" next.state.absentRev[44]?
      (if limited then none else some #[(.global, 24)])
    assertEq "only a complete lookup evicts the stale Saved row" (State.feedMessages next.state)
      (if limited then #[q, trailing] else #[q])
    assertEq "trailing cache entry" (State.findMessage next.state 44) (if limited then some trailing else none)
    assertEq "only a truncated batch resumes" (next.plan.keys.any (·.value == "saved-messages")) limited
  let bounded := (step initial (feedPage initial page)).state
  let r := { q with subject := "R", flags := #[] }
  let s := { q with subject := "S" }
  let openR (base : Model) :=
    let cachedR := (State.acceptBackgroundHistory base (.topic 8 "R")
      { page with snapshotRev := 21, messages := #[r] } #[]).1
    (step cachedR (.openThread 8 "R" none)).state
  let openedR := openR bounded
  let some panel := openedR.threadPanel | throw (IO.userError "missing R thread")
  let omitR (rev : Nat) := Msg.threadLoaded panel.panelId panel.historyRequestGen false (.ok {
    snapshotRev := rev, messages := #[], foundAnchor := false, foundOldest := true, foundNewest := true })
  let complete := omitR 24
  let add (topic : String) := Msg.pollDone (.ok #[(scopedStar "add" topic).setObjValAs! "rev" 23])
  let request := step openedR (add "S")
  let _ ← taskFor request.plan "saved-messages"
  let pending := request.state
  assertEq "the S star needs a newer body" pending.pendingStars #[⟨43, 23, some (.topic 8 "s")⟩]
  let lookup := Msg.savedMessagesLoaded pending.queueEpoch pending.savedGen #[43] (.ok {
    snapshotRev := 23, messages := #[s], foundAnchor := true, foundOldest := true, foundNewest := true })
  for done in bothOrders pending complete lookup do
    assertTrue "omitting R preserves the newer S star outside the Saved window" (done.hasLiveStar 43 &&
      done.feedMessageIds == #[43] ++ ids && (State.visibleFeedMessages done).map (·.id) == #[43] ++ ids &&
      State.findMessage done 43 == some s && done.pendingStars.isEmpty)
  let moving := (step openedR (add "R")).state
  for cleared in [(step moving complete).state, State.recordMissingAnchor pending 43 24] do
    assertTrue "same-topic and global omissions clear the star" (!cleared.liveStars.contains 43 &&
      !cleared.starredIds.contains 43 && !cleared.starredRev.contains 43 && cleared.feedMessageIds == ids)
  assertEq "the pending star starts in R" moving.pendingStars #[⟨43, 23, some (.topic 8 "r")⟩]
  let lookupAt (rev : Nat) (rows : Array LipWeb.Message) (historyLimited : Bool := false) :=
    Msg.savedMessagesLoaded moving.queueEpoch moving.savedGen #[43] (.ok {
      snapshotRev := rev, messages := rows, historyLimited, foundAnchor := true, foundOldest := true, foundNewest := true })
  for response in [lookupAt 0 #[], lookupAt 23 #[] true] do
    let stalled := step moving response
    assertEq "a stale or truncated empty lookup retains the star" stalled.state.pendingStars moving.pendingStars
    let .request (.inr (.inl (.sleep ms))) _ ← taskFor stalled.plan "saved-messages"
      | throw (IO.userError "missing delay after a Saved lookup without progress")
    assertTrue "an empty lookup without progress cannot spin" (ms > 0)
  let stale := step moving (lookupAt 22 #[s])
  assertEq "an older lookup leaves the R star pending" stale.state.pendingStars moving.pendingStars
  assertEq "an older lookup cannot transfer the star" stale.state.liveStars[43]? moving.liveStars[43]?
  let _ ← taskFor stale.plan "saved-messages"
  for rows in [#[s], #[{ s with flags := #[] }], #[]] do
    let starred := rows == #[s]
    for done in bothOrders moving complete (lookupAt 24 rows) do
      assertEq "only a confirmed S star extends the bounded Saved page"
        ((State.visibleFeedMessages done).map (·.id)) (if starred then #[43] ++ ids else ids)
      assertEq "the lookup tracks the star at its destination" done.liveStars[43]?
        (if starred then some ⟨43, 24, some (.topic 8 "s")⟩ else none)
      assertTrue "the lookup resolves the pending R star" (done.pendingStars.isEmpty && done.starredIds.contains 43 == starred)
  let atStar := (step initial (feedPage initial { page with snapshotRev := 23 })).state
  let returning := (step (openR atStar) (add "R")).state
  let back := { r with flags := #["starred"] }
  for done in bothOrders returning complete (lookupAt 25 #[back]) do
    assertEq "returning to R keeps the original star revision" done.liveStars[43]? (some ⟨43, 23, some (.topic 8 "r")⟩)
    assertTrue "a return to R cannot extend the page at the star revision"
      (State.findMessage done 43 == some back && done.messageRev[43]? == some 25 && done.feedMessageIds == ids)

  let missing := (step moving (lookupAt 24 #[])).state
  assertTrue "an empty Saved lookup alone evicts the cached R star"
    ((State.findMessage missing 43).isNone && !missing.starredIds.contains 43 && !missing.starredRev.contains 43 &&
      !missing.liveStars.contains 43 && missing.feedMessageIds == ids && missing.pendingStars.isEmpty)
  assertEq "a Saved miss applies in every conversation" missing.absentRev[43]? (some #[(.global, 24)])
  let newer := (State.acceptBackgroundHistory returning (.topic 8 "R")
    { page with snapshotRev := 25, messages := #[back] } #[]).1
  let kept := (step newer (lookupAt 24 #[])).state
  assertTrue "an older miss neither evicts the newer row nor extends the page"
    (State.findMessage kept 43 == some back && kept.starredRev[43]? == some 25 && kept.feedMessageIds == ids)
  let retry := step moving (.savedMessagesLoaded moving.queueEpoch moving.savedGen #[43] (.error (.message "offline")))
  let failed := retry.state
  assertEq "a failed lookup leaves the batch pending" failed.pendingStars moving.pendingStars
  let .request (.inr (.inl (.sleep ms))) _ ← taskFor retry.plan "saved-messages"
    | throw (IO.userError "missing Saved retry delay")
  assertTrue "a failed lookup cannot spin" (ms > 0)
  assertTrue "a failed lookup proves no absence" (!failed.absentRev.contains 43 &&
    State.findMessage failed 43 == State.findMessage moving 43 && failed.liveStars[43]? == moving.liveStars[43]?)

  let add44 := Msg.pollDone (.ok #[(scopedStar "add").setObjValAs! "messages" #[44]])
  let first := step openedR add44
  let finish ← getAt 24 first.plan #[44] #[]
  let queued := step first.state (add "R")
  assertTrue "43 waits behind the lookup for 44" (queued.state.pendingStars.map (·.id) == #[44, 43] &&
    !queued.plan.keys.any (·.value == "saved-messages"))
  let remove := (scopedStar "remove" "R").setObjValAs! "rev" 24
  for cancelled in bothOrders queued.state (.pollDone (.ok #[remove])) (omitR 25) do
    assertTrue "a scoped omission preserves the unstar in either order"
      (cancelled.starredRev[43]? == some 24 && State.starInvalidated cancelled 43 23)
    let stopped := step cancelled finish
    assertTrue "the unstar cancels the queued lookup despite the omission"
      (stopped.state.pendingStars.isEmpty && !stopped.plan.keys.any (·.value == "saved-messages"))
  let delete := Json.mkObj [("type", toJson "delete_message"), ("message_id", toJson 43), ("rev", toJson 24)]
  let moveToS := (topicMove 24 43 "R" "S" "change_one").setObjValAs! "stream_id" 8
  let move := moveToS.setObjValAs! "message" (savedWire "S" 43)
  let history (base : Model) (topic : String) (messages : Array LipWeb.Message) :=
    (State.acceptThreadHistory base { streamId := 8, topic }
      { page with snapshotRev := 24, messages, foundOldest := true } true).1
  let omitted := history bounded "R" #[]
  let cachedS := history omitted "S" #[s]
  let starR := (scopedStar "add" "R").setObjValAs! "rev" 23
  let poll := Msg.pollDone (.ok #[starR, move])
  let polled := step omitted (.pollDone (.ok #[starR, moveToS]))
  assertEq "a move without a body leaves the delayed R star pending" polled.state.pendingStars
    #[⟨43, 23, some (.topic 8 "r")⟩]
  let lookupS ← savedGet "S" 24 polled.plan #[43] #[43]
  let historyFirst := step cachedS poll
  let fullMove := step omitted poll
  for confirmed in [historyFirst, fullMove] do
    assertTrue "a full destination confirms the delayed star without a lookup"
      (confirmed.state.pendingStars.isEmpty && !confirmed.plan.keys.any (·.value == "saved-messages"))
  let historyLast := history polled.state "S" #[s]
  let pollFirst := history (history (step bounded poll).state "R" #[]) "S" #[s]
  for done in [historyFirst.state, historyLast, fullMove.state, history fullMove.state "S" #[s],
      pollFirst, (step historyLast lookupS).state] do
    assertTrue "history and poll agree on the starred S body" (done.messages == #[s] ++ page.messages &&
      done.messageRev[43]? == some 24 && done.starredRev[43]? == some 24 && done.starredIds == ids.push 43)
    assertTrue "the delayed star extends Saved in either order" (done.hasLiveStar 43 && done.pendingStars.isEmpty &&
      done.liveStars[43]? == some ⟨43, 24, some (.topic 8 "s")⟩ &&
      (State.visibleFeedMessages done).map (·.id) == #[43] ++ ids)
  let mut afterHistory := historyLast
  for _ in [:5] do
    let failed := step afterHistory (.savedMessagesLoaded afterHistory.queueEpoch afterHistory.savedGen #[43]
      (.error (.message "offline")))
    afterHistory := failed.state
    assertTrue "late lookup failures cannot restart a history-confirmed star"
      (afterHistory.pendingStars.isEmpty && !failed.plan.keys.any (·.value == "saved-messages") &&
        afterHistory.statusBanner == historyLast.statusBanner && afterHistory.savedBatchLimit == messageIdBatchSize &&
        afterHistory.hasLiveStar 43 && afterHistory.feedMessageIds == #[43] ++ ids)

  let t := { s with subject := "T" }
  let moveToT := (topicMove 25 43 "S" "T" "change_one").setObjValAs! "stream_id" 8
  let moveT := moveToT.setObjValAs! "message" (savedWire "T" 43)
  let toT := Msg.pollDone (.ok #[moveT])
  let fetching := step omitted (add "R")
  assertEq "the delayed R star waits for a body" fetching.state.pendingStars #[⟨43, 23, some (.topic 8 "r")⟩]
  let delayedS ← savedGet "S" 24 fetching.plan #[43] #[43]
  let waitingS := (step fetching.state (.openThread 8 "S" none)).state
  let some tp := waitingS.threadPanel | throw (IO.userError "missing S thread before the moves")
  let threadHistory (panel : ThreadPanelState) (rev : Nat) (messages : Array LipWeb.Message) :=
    Msg.threadLoaded panel.panelId panel.historyRequestGen false (.ok {
      page with snapshotRev := rev, messages, foundAnchor := !messages.isEmpty, foundOldest := true })
  let omitS := threadHistory tp 25 #[]
  for hidden in bothOrders waitingS omitS delayedS do
    assertTrue "an omitted S lookup preserves the star without showing the body"
      (hidden.omittedLiveStars.contains 43 && !hidden.hasLiveStar 43 && (State.findMessage hidden 43).isNone &&
        hidden.pendingStars.isEmpty && hidden.feedMessageIds == ids)
    let done := (step hidden (.pollDone (.ok #[move, moveT]))).state
    assertTrue "the delayed R to S to T poll restores the star in either order"
      (State.findMessage done 43 == some t && done.messageRev[43]? == some 25 && done.starredRev[43]? == some 25 &&
        done.hasLiveStar 43 && done.pendingStars.isEmpty && (State.visibleFeedMessages done).map (·.id) == #[43] ++ ids)

  let historyS := threadHistory tp 24 #[s]
  let miss ← savedGet "S" 25 fetching.plan #[43] #[]
  for done in bothOrders waitingS historyS miss do
    assertTrue "a complete lookup miss supersedes older S history in either order"
      ((done.absentRev.getD 43 #[]).contains (.global, 25) && (State.findMessage done 43).isNone &&
        !done.hasLiveStar 43 && done.pendingStars.isEmpty && (State.visibleFeedMessages done).map (·.id) == ids)
  let confirmedS := (step waitingS historyS).state
  assertTrue "S history satisfies the outstanding lookup" (confirmedS.pendingStars.isEmpty && confirmedS.hasLiveStar 43)
  let unstarred := { s with flags := #[] }
  let done := (step confirmedS (lookupAt 25 #[unstarred])).state
  assertTrue "the newer lookup applies an unstar after history confirmation"
    (State.findMessage done 43 == some unstarred && done.messageRev[43]? == some 25 && done.starredRev[43]? == some 25 &&
      !done.hasLiveStar 43 && !done.starredIds.contains 43 && done.feedMessageIds == ids)
  let consumed := (step confirmedS delayedS).state
  let reopened := (step (step confirmedS (.navigate .mentions)).state (.navigate .saved)).state
  for stale in [consumed, reopened] do
    let ignored := (step stale miss).state
    assertTrue "completion and navigation invalidate the lookup generation"
      (State.findMessage ignored 43 == some s && !(ignored.absentRev.getD 43 #[]).contains (.global, 25))

  let requestR := step bounded (add "R")
  let waitingR := (step requestR.state (.openThread 8 "R" none)).state
  let some tpR := waitingR.threadPanel | throw (IO.userError "missing R thread during Saved lookup")
  let historyR := threadHistory tpR 23 #[back]
  let confirmedR := (step waitingR historyR).state
  assertTrue "R history confirms 43 before its lookup returns"
    (confirmedR.pendingStars.isEmpty && confirmedR.savedInFlight && confirmedR.hasLiveStar 43 &&
      confirmedR.feedMessageIds == #[43] ++ ids)
  let missR ← savedGet "R" 25 requestR.plan #[43] #[]
  let star44 := Msg.pollDone (.ok #[(scopedStar "add" "Q" 44).setObjValAs! "rev" 24])
  let queued44 := step confirmedR star44
  assertTrue "44 waits for the original lookup even after history confirms 43"
    (queued44.state.savedGen == confirmedR.savedGen && queued44.state.pendingStars.map (·.id) == #[44] &&
      !queued44.plan.keys.any (·.value == "saved-messages"))
  let earlierMiss := bothOrders waitingR historyR missR
  for next in (step queued44.state missR) :: earlierMiss.map (fun m => step m star44) do
    let found44 ← savedGet "Q" 26 next.plan #[44] #[44]
    let done := (step next.state found44).state
    assertTrue "a complete miss evicts 43 and leaves 44 visible in either order"
      (done.absentRev[43]? == some #[(.global, 25)] && (State.findMessage done 43).isNone &&
        !done.hasLiveStar 43 && done.pendingStars.isEmpty && !done.savedInFlight &&
        (State.visibleFeedMessages done).map (·.id) == #[44] ++ ids)

  let (reaction, react) := reactionOn43 26
  let foundR ← savedGet "R" 25 requestR.plan #[43] #[43]
  let reacted := { back with reactions := #[reaction] }
  for done in bothOrders confirmedR react foundR do
    assertTrue "a reaction after thread confirmation survives the older Saved lookup in either order"
      (done.messageRev[43]? == some 25 && State.findMessage done 43 == some reacted &&
        done.threadPanel.any (·.messages == #[reacted]) && !done.savedInFlight && done.savedChanges.isEmpty)

  let neighbors := #[{ q with id := 42 }, trailing]
  let older := (step confirmedR .loadOlderFeed).state
  let olderPage := { page with snapshotRev := 26, messages := neighbors, foundOldest := true }
  let extension := feedPage older olderPage
  for done in bothOrders older foundR extension do
    assertTrue "the older Saved page supersedes the outstanding lookup in either order"
      (done.messageRev[43]? == some 25 && done.feedRevAt 43 == 26 && !done.hasLiveStar 43 &&
        done.feedMessageIds == #[42, 44] ++ ids && (State.visibleFeedMessages done).map (·.id) == #[42, 44] ++ ids)
    let moved := State.applyEvent done (move.setObjValAs! "rev" 27)
    assertEq "a move cannot promote a star covered by pagination" moved.liveStars[43]?
      (some ⟨43, 23, some (.topic 8 "s")⟩)

  let loadingR := (step initial (.openThread 8 "R" none)).state
  let some panelR := loadingR.threadPanel | throw (IO.userError "missing R thread during Saved load")
  let cachedR := (step loadingR (threadHistory panelR 23 #[back])).state
  let covering := { page with snapshotRev := 26, messages := neighbors ++ page.messages.take 198 }
  for done in bothOrders cachedR (feedPage cachedR covering) (add "R") do
    assertTrue "a delayed star cannot restore a row omitted by newer Saved history"
      (State.findMessage done 43 == some back && done.feedRevAt 43 == 26 && !done.feedMessageIds.contains 43 &&
        (State.visibleFeedMessages done).map (·.id) == covering.messages.map (·.id))

  let unstarredR := (State.acceptBackgroundHistory {} (.topic 8 "R")
    { page with snapshotRev := 19, messages := #[r] } #[]).1
  let loading := (step unstarredR (.navigate .saved)).state
  let first := (step loading (feedPage loading page)).state
  let paging := (step first .loadOlderFeed).state
  let editR := (edit.setObjValAs! "orig_subject" "R").setObjValAs! "rev" 25
  let delayed := Msg.pollDone (.ok #[starR, editR])
  for (request, response, count) in [(paging, olderPage, 202), (loading, covering, 200)] do
    for done in bothOrders request (feedPage request response) delayed do
      assertTrue "the edit satisfies the star but predates the covering Saved page"
        (done.messageRev[43]? == some 25 && done.feedRevAt 43 == 26 && !done.hasLiveStar 43 &&
          done.pendingStars.isEmpty && State.findMessage done 43 == some { back with content := "edited" })
      assertEq "a delayed star and edit cannot undo a Saved omission"
        ((State.visibleFeedMessages done).map (·.id)) ((#[42, 44] ++ ids).take count)

  assertTrue "the cached R star is already outside the bounded page"
    (moving.hasLiveStar 43 && moving.feedMessageIds == #[43] ++ ids)
  let checkingS := (step openedR (.openThread 8 "S" none)).state
  let some checkPanel := checkingS.threadPanel | throw (IO.userError "missing S thread for conflicting star")
  let conflicts := bothOrders checkingS (threadHistory checkPanel 23 #[s]) (add "R")
  for pending in [fetching.state, (step moving complete).state, requestR.state, moving] ++ conflicts do
    let wrong := (step pending (lookupAt 23 #[s])).state
    assertTrue "starred S at the R star revision cannot confirm a move"
      (State.findMessage wrong 43 == some s && !wrong.savedInFlight &&
        !wrong.liveStars.contains 43 && !wrong.hasLiveStar 43 && wrong.feedMessageIds == ids &&
        (State.visibleFeedMessages wrong).map (·.id) == ids)

  let movedS := (step fetching.state (.pollDone (.ok #[move]))).state
  let openedS := (step movedS (.openThread 8 "S" none)).state
  let some panelS := openedS.threadPanel | throw (IO.userError "missing S thread")
  let omitS := threadHistory panelS 25 #[]
  for (first, a, b) in [(toT, omitS, delayedS), (omitS, delayedS, toT), (delayedS, toT, omitS)] do
    for done in bothOrders (step openedS first).state a b do
      assertTrue "the second move preserves the starred T body in all six orders"
        (State.findMessage done 43 == some t && done.messageRev[43]? == some 25 && done.starredRev[43]? == some 25 &&
          done.hasLiveStar 43 && done.pendingStars.isEmpty && (State.visibleFeedMessages done).map (·.id) == #[43] ++ ids)

  -- A partial move can advance the cached body while the ID lookup is still pending.
  let oldS := (State.acceptBackgroundHistory polled.state (.topic 8 "S")
    { page with snapshotRev := 22, messages := #[s] } #[]).1
  let movedT := State.applyEvent oldS moveToT
  let omittedS := (State.acceptThreadHistory movedT { streamId := 8, topic := "S" }
    { page with snapshotRev := 25, messages := #[], foundOldest := true } true).1
  assertEq "the partial move still needs confirmation" omittedS.pendingStars polled.state.pendingStars
  let done := (step omittedS lookupS).state
  assertTrue "the omitted lookup source cannot hide a newer cached destination"
    (State.findMessage done 43 == some t && done.messageRev[43]? == some 25 && done.hasLiveStar 43 &&
      done.pendingStars.isEmpty && done.feedMessageIds == #[43] ++ ids)
  let unstarS := (scopedStar "remove" "S").setObjValAs! "rev" 25
  for cleared in [State.applyEvent cachedS unstarS, State.applyEvent cachedS (delete.setObjValAs! "rev" 25),
      State.recordGlobalAbsence cachedS 43 25] do
    let done := (step cleared poll).state
    assertTrue "the delayed poll cannot undo an unstar, deletion or global absence"
      (!done.liveStars.contains 43 && !done.starredIds.contains 43 && done.pendingStars.isEmpty && done.feedMessageIds == ids)

  let editS := Msg.pollDone (.ok #[(edit.setObjValAs! "orig_subject" "S").setObjValAs! "rev" 25])
  for done in bothOrders polled.state editS lookupS do
    assertTrue "the edit and lookup preserve the edited S star in either order"
      (State.findMessage done 43 == some { s with content := "edited" } && done.messageRev[43]? == some 25 &&
        done.starredRev[43]? == some 25 && done.hasLiveStar 43 && done.pendingStars.isEmpty &&
        (State.visibleFeedMessages done).map (·.id) == #[43] ++ ids)
  let edited := (step polled.state editS).state
  assertEq "confirmation follows the newer cached destination" (step edited lookupS).state.liveStars[43]?
    (some ⟨43, 25, some (.topic 8 "s")⟩)
  let confirmed := history edited "S" #[s]
  let unrelated := edit.setObjValAs! "message_id" 44
  let replayed := (step (State.applyEvent confirmed unrelated) lookupS).state
  assertTrue "history leaves the overlapping edit for the outstanding lookup to replay"
    (confirmed.pendingStars.isEmpty && !confirmed.savedChanges.isEmpty && replayed.savedChanges.isEmpty &&
      State.findMessage replayed 43 == some { s with content := "edited" } && replayed.messageRev[43]? == some 25)
  let cancelled := (step (State.applyEvent polled.state unstarS) lookupS).state
  assertTrue "a newer S unstar still rules out confirmation" (cancelled.pendingStars.isEmpty &&
    !cancelled.liveStars.contains 43 && !cancelled.starredIds.contains 43 && cancelled.feedMessageIds == ids)

  let loading := step initial (add "R")
  let lookupR ← savedGet "R" 23 loading.plan #[43] #[43]
  let confirmed := (step loading.state lookupR).state
  assertTrue "R is confirmed while Saved is still loading" (confirmed.feedLoad == .initial &&
    confirmed.pendingStars.isEmpty && State.findMessage confirmed 43 == some back)
  for rev in [23, 20] do
    for done in bothOrders confirmed (.pollDone (.ok #[move])) (feedPage initial { page with snapshotRev := rev }) do
      assertTrue "only the original star revision determines membership across the initial page"
        (State.findMessage done 43 == some s && done.messageRev[43]? == some 24 && done.hasLiveStar 43 == (rev < 23) &&
          (State.visibleFeedMessages done).map (·.id) == (if rev < 23 then #[43] ++ ids else ids))
  for base in [moving, returning] do
    let confirmed := (step base (lookupAt 23 #[back])).state
    let live := base.feedSnapshotRev < 23
    assertTrue "the R lookup has already finished before the move" (confirmed.pendingStars.isEmpty &&
      confirmed.liveStars[43]? == some ⟨43, 23, some (.topic 8 "r")⟩)
    for done in bothOrders confirmed complete (.pollDone (.ok #[move])) do
      assertEq "the star follows R to S in either order without promoting a pre-page star"
        done.liveStars.toList [(43, ⟨43, if live then 24 else 23, some (.topic 8 "s")⟩)]
      assertTrue "both orders cache the same starred S row" (done.messages == #[s] ++ page.messages &&
        done.starredIds == ids.push 43 && done.starredRev[43]? == some 24 && done.omittedLiveStars.isEmpty)
      assertTrue "only a live star keeps S outside the bounded page" (done.hasLiveStar 43 == live &&
        done.feedMessageIds == (if live then #[43] ++ ids else ids))
    let omitted := (step confirmed complete).state
    assertEq "the omission keeps the original star hidden" omitted.omittedLiveStars[43]? confirmed.liveStars[43]?
    for cleared in [State.applyEvent omitted remove, State.applyEvent omitted delete,
        State.recordGlobalAbsence omitted 43 24] do
      let later := State.applyEvent cleared (move.setObjValAs! "rev" 25)
      assertTrue "unstar, deletion and global absence prevent restoring the omitted live star"
        (!cleared.omittedLiveStars.contains 43 && !later.liveStars.contains 43 && later.feedMessageIds == ids)
  for cancelled in [State.applyEvent queued.state remove, State.applyEvent queued.state delete,
      State.recordMissingAnchor queued.state 43 24] do
    let stopped := step cancelled finish
    assertTrue "unstar, deletion or global absence cancels queued revalidation"
      (stopped.state.pendingStars.isEmpty && !stopped.plan.keys.any (·.value == "saved-messages"))
  let resumed := step (step queued.state complete).state finish
  assertEq "omitting R keeps the queued lookup for 43" resumed.state.pendingStars moving.pendingStars
  for base in [bounded, atStar] do
    let waiting := (step (step (openR base) add44).state (add "R")).state
    let omitted := (step waiting complete).state
    let restored := (State.acceptBackgroundHistory omitted (.topic 8 "R")
      { page with snapshotRev := 25, messages := #[back] } #[]).1
    let done := step restored finish
    assertEq "history satisfies the queued star at its original revision"
      done.state.liveStars[43]? (some ⟨43, 23, some (.topic 8 "r")⟩)
    assertEq "only a star newer than the bounded page extends Saved" done.state.feedMessageIds
      (if base.feedSnapshotRev < 23 then #[43] ++ ids else ids)
    assertTrue "the cached star needs no further lookup"
      (done.state.pendingStars.isEmpty && !done.plan.keys.any (·.value == "saved-messages"))
  let delayed := step (step openedR complete).state (add "R")
  assertEq "a delayed star still requests 43 after R was omitted" delayed.state.pendingStars moving.pendingStars
  for next in [resumed, delayed] do
    assertTrue "revalidation never shows the omitted R body" (next.state.feedMessageIds == ids &&
      (State.findMessage next.state 43).isNone && !next.state.starredIds.contains 43 && !next.state.liveStars.contains 43)
    let response ← savedGet "S" 24 next.plan #[43] #[43]
    let done := (step next.state response).state
    assertTrue "the lookup discovers the same starred S after either ordering"
      (State.findMessage done 43 == some s && done.feedMessageIds == #[43] ++ ids && done.pendingStars.isEmpty &&
        done.liveStars[43]? == some ⟨43, 24, some (.topic 8 "s")⟩ && done.starredRev[43]? == some 24)
  let cachedR := (State.acceptBackgroundHistory openedR (.topic 8 "R")
    { page with snapshotRev := 24, messages := #[back] } #[]).1
  let evicted := (step cachedR (omitR 25)).state
  assertTrue "the omitted R body leaves its newer revision"
    ((State.findMessage evicted 43).isNone && evicted.messageRev[43]? == some 24)
  let delayed := step evicted (add "R")
  assertEq "an evicted newer body cannot satisfy a delayed star" delayed.state.pendingStars moving.pendingStars
  let response ← savedGet "S" 25 delayed.plan #[43] #[43]
  let found := (step delayed.state response).state
  assertTrue "revalidating the evicted row discovers the starred destination"
    (State.findMessage found 43 == some s && found.feedMessageIds == #[43] ++ ids && found.pendingStars.isEmpty)
  let opened := (step bounded (.openThread 8 "Q" none)).state
  let some tp := opened.threadPanel | throw (IO.userError "missing Q thread")
  let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok {
    snapshotRev := 22, messages := #[q], foundAnchor := true, foundOldest := true, foundNewest := false })
  for done in bothOrders opened thread star do
    assertEq "a cached star stays visible after a delayed poll" done.feedMessageIds (#[43] ++ ids)
    assertTrue "thread history owns Q and its flags" (State.findMessage done 43 == some q &&
      done.messageRev[43]? == some 22 && done.starredRev[43]? == some 22)
  for same in [true, false] do
    let initial : Model := { route := .saved, messages := #[p], queueId := "live" }
    let opened := (step initial (if same then .openThread 8 "Q" none else .openThread 7 "P" none)).state
    let stale := step { opened with lastEventId := 1 } star
    assertTrue "an old event cannot start a Saved fetch" (stale.state.pendingStars.isEmpty &&
      !stale.plan.keys.any (·.value == "saved-messages"))
    let pending := step opened star
    checkProjections "star awaiting body" pending.state #[p] #[] (if same then #[] else #[p]) 0 1 "" #[43]
    let response ← get pending.plan #[43] #[43]
    let loaded := (step pending.state response).state
    checkProjections "live star" loaded #[q, p] #[43] (if same then #[q] else #[p]) 1 1 "" #[43]
    for done in bothOrders pending.state unstar response do
      let cleared := { q with flags := #[] }
      checkProjections "unstar overlapping Saved GET" done #[cleared, p] #[] (if same then #[cleared] else #[p]) 1 1
      assertTrue "unstar finishes the request" (done.pendingStars.isEmpty && done.savedChanges.isEmpty)
      assertTrue "repeated stale star cannot fetch" (!(step done star).plan.keys.any (·.value == "saved-messages"))
    for m in [{ pending.state with queueEpoch := pending.state.queueEpoch + 1 },
        { pending.state with savedGen := pending.state.savedGen + 1 },
        (step pending.state (.navigate (.channel 8))).state] do
      let ignored := step m response
      assertTrue "expired Saved GET is inert" (ignored.state.savedInFlight == m.savedInFlight &&
        ignored.state.messages == m.messages && ignored.state.pendingStars == m.pendingStars &&
        ignored.state.feedMessageIds == m.feedMessageIds && ignored.plan.directives.isEmpty)
    let deleted := Msg.pollDone (.ok #[Json.mkObj [("rev", toJson 22), ("type", toJson "delete_message"), ("message_id", toJson 43)]])
    for done in bothOrders pending.state deleted response do
      checkProjections "delete overlapping Saved GET" done #[p] #[] (if same then #[] else #[p]) 0 1

private def testArchivedChannelFeeds : IO Unit := do
  let step := Update.update ()
  let initial := (step { channels := #[{ id := 8, name := "Eight" }] } (.navigate .saved)).state
  let neighbors : Array LipWeb.Message := #[42, 44].map fun id =>
    { id, senderId := 2, senderFullName := "Bob", streamId := some 7, flags := #["starred"] }
  let loaded := (step initial (feedPage initial {
    snapshotRev := 26, messages := neighbors, foundAnchor := true, foundOldest := true, foundNewest := true })).state
  let star := (scopedStar "add" "R").setObjValAs! "rev" 23
  let archive := Json.mkObj [("type", toJson "stream"), ("op", toJson "update"), ("rev", toJson 26),
    ("stream_id", toJson 8), ("property", toJson "is_archived"), ("value", toJson true)]
  let request := step loaded (.pollDone (.ok #[star]))
  let lookup ← savedGet "R" 27 request.plan #[43] #[43]
  let together := step { loaded with channels := #[] } (.pollDone (.ok #[star, archive]))
  let response ← savedGet "R" 27 together.plan #[43] #[43]
  for done in (step together.state response).state :: bothOrders request.state (.pollDone (.ok #[archive])) lookup do
    assertTrue "the archived row remains readable and starred"
      (done.messageRev[43]? == some 27 && done.starredIds.contains 43 && done.pendingStars.isEmpty &&
        (State.findMessage done 43).any (·.flags.contains "starred"))
    assertEq "Saved excludes the archived channel in either lookup order"
      ((State.visibleFeedMessages done).map (·.id)) #[42, 44]
    assertTrue "the newer ID lookup leaves the archive revision alone"
      (done.archivedChannels[8]? == some true && done.channelArchiveRev[8]? == some 26)

  let channel := Json.mkObj [("stream_id", toJson 8), ("name", toJson "Eight"), ("is_archived", toJson true)]
  let .ok data := JsonCodec.decodeBootstrap (Json.mkObj [("subscriptions", Json.arr #[channel])])
    | throw (IO.userError "failed to decode archived subscription")
  let boot := State.applyBootstrap {} data "#narrow/is/starred"
  assertTrue "bootstrap records the channel archive status" ((State.findChannel boot 8).any (·.isArchived))
  let active := Json.arr #[channel.setObjValAs! "is_archived" false]
  for event in [Json.mkObj [("type", toJson "stream"), ("op", toJson "create"), ("streams", active)],
      Json.mkObj [("type", toJson "subscription"), ("op", toJson "add"), ("subscriptions", active)]] do
    let next := State.applyEvent boot (event.setObjValAs! "rev" 27)
    assertTrue "incoming channel data replaces the archived status"
      (next.channelArchiveRev[8]? == some 27 && next.archivedChannels[8]? == some false &&
        (State.findChannel next 8).any (!·.isArchived))
    let late := State.applyEvent (State.applyEvent boot archive) event
    assertTrue "older channel data preserves the archive"
      (late.channelArchiveRev[8]? == some 26 && (State.findChannel late 8).any (·.isArchived))
  let cleared := State.installRegistration boot { data with channels := #[] }
  assertTrue "registration clears old archive data" (cleared.archivedChannels.isEmpty && cleared.channelArchiveRev.isEmpty)

  let registered (route : ViewRoute) (channels : Array Channel := data.channels) :=
    State.applyBootstrap {} { data with snapshotRev := 26, channels } (Util.routeHash route #[])
  let unarchive := (archive.setObjValAs! "value" false).setObjValAs! "rev" 27
  let rearchive := archive.setObjValAs! "rev" 28
  let delete := Json.mkObj [("type", toJson "stream"), ("op", toJson "delete"), ("rev", toJson 28),
    ("streams", Json.arr #[channel])]
  let poll := Msg.pollDone (.ok #[unarchive])
  let row (id : Nat) : LipWeb.Message := {
    id, senderId := 2, senderFullName := "Bob", streamId := some (if id == 43 then 8 else 7)
    subject := "R", flags := #["starred", "mentioned"] }
  let page : MessagesResponse := {
    snapshotRev := 27, messages := #[42, 43, 44].map row, foundAnchor := true, foundOldest := true, foundNewest := true }
  let visibleIds (m : Model) := (State.visibleFeedMessages m).map (·.id)
  for route in [ViewRoute.saved, .mentions] do
    let pending := registered route
    assertEq "bootstrap dates the archive observation" pending.channelArchiveRev[8]? (some 26)
    let response := feedPage pending page
    let first := (step pending response).state
    assertEq "a narrow proves the channel is active before the poll" (visibleIds first) #[42, 43, 44]
    for done in bothOrders pending response poll do
      assertEq "unarchiving and the initial page agree in either order" (visibleIds done) #[42, 43, 44]
    for stale in [archive, delete.setObjValAs! "rev" 26] do
      let late := State.applyEvent first stale
      assertTrue "a delayed archive cannot roll back the narrow"
        (late.channelArchiveRev[8]? == some 27 && (State.findChannel late 8).any (!·.isArchived) &&
          visibleIds late == #[42, 43, 44])
    for ev in [rearchive, delete] do
      for done in bothOrders pending response (.pollDone (.ok #[ev])) do
        let late := State.applyEvent done unarchive
        assertTrue "a newer archive wins over both the page and the delayed unarchive"
          (late.channelArchiveRev[8]? == some 28 && late.archivedChannels[8]? == some true &&
            (State.findChannel late 8).all (·.isArchived) && visibleIds late == #[42, 44])
      let replay := State.reconcileHistory pending route page #[ev]
      assertEq "replay filters channels archived after the snapshot" (replay.feedMessages.map (·.id)) #[42, 44]

  let saved := registered .saved
  let ids := (Array.range 200).map (· + 101)
  let bounded := (step saved (feedPage saved {
    page with snapshotRev := 26, messages := ids.map row, foundOldest := false })).state
  let older := (step bounded .loadOlderFeed).state
  for done in bothOrders older (feedPage older { page with foundNewest := false }) poll do
    assertEq "unarchiving and older Saved history agree in either order" (visibleIds done) (#[42, 43, 44] ++ ids)

  let archiveAt (rev : Nat) := archive.setObjValAs! "rev" rev
  let unarchiveAt (rev : Nat) := unarchive.setObjValAs! "rev" rev
  let cycle := Msg.pollDone (.ok #[archiveAt 27, unarchiveAt 28])
  let full := { page with snapshotRev := 26 }
  for route in [ViewRoute.saved, .mentions] do
    let start := registered route initial.channels
    let response := feedPage start full
    let during := (step (State.applyEvent start (archiveAt 27)) response).state
    assertEq "an in-flight page respects the archive" (visibleIds during) #[42, 44]
    for done in State.applyEvent during (unarchiveAt 28) :: bothOrders start response cycle do
      assertEq s!"an archive cycle preserves {repr route} page rows in any order" (visibleIds done) #[42, 43, 44]

  let start := registered .saved initial.channels
  let rows := ids.map fun id => if id == 150 then { row id with streamId := some 8 } else row id
  let first := (step start (feedPage start { full with messages := rows, foundOldest := false })).state
  let older := (step (State.applyEvent first (archiveAt 27)) .loadOlderFeed).state
  let response := feedPage older { page with snapshotRev := 28, foundNewest := false }
  for done in (step older response).state :: bothOrders older response (.pollDone (.ok #[unarchiveAt 28])) do
    assertEq "the older page restores both pages with or without the unarchive poll" (visibleIds done) (#[42, 43, 44] ++ ids)

  let delivered := (step start (feedPage start full)).state
  let hidden := State.applyEvent delivered (archiveAt 27)
  assertEq "archiving hides the page row" (visibleIds hidden) #[42, 44]
  let unstar := (scopedStar "remove" "R").setObjValAs! "rev" 28
  assertEq "unarchiving respects an intervening unstar"
    (visibleIds (State.applyEvents hidden #[unstar, unarchiveAt 29])) #[42, 44]
  let restored := State.applyEvent hidden (unarchiveAt 28)
  let hiddenAgain := State.applyEvent restored (archiveAt 29)
  assertEq "a second archive hides the restored row" (visibleIds hiddenAgain) #[42, 44]
  assertEq "unarchiving restores the row again" (visibleIds (State.applyEvent hiddenAgain (unarchiveAt 30))) #[42, 43, 44]
  let cached := (State.acceptBackgroundHistory start (.topic 8 "R") { full with messages := #[row 43] } #[]).1
  let omitted := (step cached (feedPage cached { full with messages := neighbors })).state
  assertEq "the omitted star is cached at the page revision" (State.findMessage omitted 43) (some (row 43))
  assertEq "an archive cycle cannot restore a cached row omitted by the page" (visibleIds (step omitted cycle).state) #[42, 44]
  let refreshed := State.resetFeed restored .saved
  let omitted := (step refreshed (feedPage refreshed { full with snapshotRev := 29, messages := neighbors })).state
  assertEq "a later page omission supersedes earlier membership"
    (visibleIds (State.applyEvents omitted #[archiveAt 30, unarchiveAt 31])) #[42, 44]

  let archived := State.applyEvent loaded archive
  for (rev, flags) in [(23, #[]), (23, #["starred"]), (26, #["starred"])] do
    let old := { row 43 with flags }
    let cached := (State.acceptBackgroundHistory archived (.topic 8 "R")
      { page with snapshotRev := rev, messages := #[old] } #[]).1
    assertTrue "unarchiving cannot restore a cached row omitted by Saved history"
      (State.findMessage cached 43 == some old && visibleIds (step cached poll).state == #[42, 44])

  let omitted := (step saved (feedPage saved { page with snapshotRev := 26, messages := neighbors })).state
  let pending := step omitted (.pollDone (.ok #[star.setObjValAs! "rev" 27]))
  let lookup ← savedGet "R" 27 pending.plan #[43] #[43]
  let hidden := (step pending.state lookup).state
  assertTrue "an ID lookup confirms the live star without proving unarchive"
    (hidden.hasLiveStar 43 && hidden.archivedChannels[8]? == some true && visibleIds hidden == #[42, 44])
  for done in bothOrders pending.state lookup poll do
    assertEq "unarchiving restores the live Saved lookup in either order" (visibleIds done) #[42, 43, 44]
  let opened := (step pending.state poll).state
  for ev in [rearchive, delete] do
    let replayed := (step { opened with savedChanges := #[ev] } lookup).state
    assertEq "a later archive in Saved lookup replay hides the row" (visibleIds replayed) #[42, 44]

  let delivery := Json.mkObj [("type", toJson "message"), ("rev", toJson 25),
    ("message", (savedWire "R" 43).setObjValAs! "flags" #["starred", "mentioned"])]
  let start := registered .mentions initial.channels
  let bounded := (step start (feedPage start { full with messages := ids.map row, foundOldest := false })).state
  let live := State.applyEvent bounded (delivery.setObjValAs! "rev" 27)
  assertTrue "a live mention is visible outside the page" ((visibleIds live).contains 43)
  let older := (step (State.applyEvent live (archiveAt 28)) .loadOlderFeed).state
  let missed := feedPage older { page with snapshotRev := 29, messages := #[42, 44].map row, foundNewest := false }
  let covered := (step older missed).state
  assertEq "an older page covering the evicted mention supersedes it"
    (visibleIds (State.applyEvent covered (unarchiveAt 30))) (#[42, 44] ++ ids)

  for route in [ViewRoute.saved, .mentions] do
    let empty := { boot with route }
    let ready (snapshotRev : Nat) := (step empty (feedPage empty {
      snapshotRev, messages := #[], foundAnchor := false, foundOldest := true, foundNewest := true })).state
    let hidden := State.applyEvent (ready 20) delivery
    assertEq "bootstrap excludes archived channels" hidden.feedMessageIds #[]
    assertEq "unarchiving reveals a delivery newer than the page" (State.applyEvent hidden unarchive).feedMessageIds #[43]
    let restored := State.applyEvent (State.applyEvent (ready 26) delivery) unarchive
    assertEq "unarchiving alone does not restore omitted rows" restored.feedMessageIds #[]
    let visible := State.applyEvent restored (delivery.setObjValAs! "rev" 27)
    assertEq "a new event can restore the unarchived row" visible.feedMessageIds #[43]
    for ev in [rearchive, delete] do
      let removed := State.applyEvent visible ev
      assertEq "archiving or deleting the channel evicts the visible row" removed.feedMessageIds #[]
      assertEq "the cached row stays hidden" (State.reconcileFeed removed #[43]).1.feedMessageIds #[]

private def testSavedBatches : IO Unit := do
  let step := Update.update ()
  let get := savedGet "Q" 21
  let ids := (Array.range 103).map (· + 43)
  let many := (scopedStar "add").setObjValAs! "messages" ids
  let batch := step { route := .saved } (.pollDone (.ok #[many]))
  let first ← savedGet "Q" 21 batch.plan (ids.take 100) (ids.take 40) true
  let another := (scopedStar "add").setObjValAs! "messages" #[200]
  let queued := step batch.state (.pollDone (.ok #[another]))
  assertTrue "new stars queue behind the current GET" (!queued.plan.keys.any (·.value == "saved-messages"))
  let rest := (ids.extract 40).push 200
  let next := step queued.state first
  assertTrue "the byte-limited suffix is still pending, never absent"
    (rest.all fun id => !next.state.absentRev.contains id && next.state.pendingStars.any (·.id == id))
  assertEq "a byte-limited batch halves the Saved limit" next.state.savedBatchLimit 50
  let half ← get next.plan (rest.take 50) (rest.take 50)
  let resumed := step next.state half
  let last ← get resumed.plan (rest.drop 50) (rest.drop 50)
  let done := (step resumed.state last).state
  assertEq "byte-limited Saved GET resumes and drains queued stars" done.feedMessageIds (ids.push 200)
  assertTrue "finished Saved batch" (done.pendingStars.isEmpty && done.savedChanges.isEmpty)

  -- Only one row fits. A smaller ID arrives during each of the first two requests.
  let arrivals (ids : Array Nat) (rev : Nat) :=
    Msg.pollDone (.ok #[(many.setObjValAs! "messages" ids).setObjValAs! "rev" rev])
  let pair := step { route := .saved } (arrivals #[198, 200] 21)
  let limited ← savedGet "Q" 21 pair.plan #[198, 200] #[198] true
  let next := step (step pair.state (arrivals #[199] 22)).state limited
  assertEq "the truncated pair splits into singletons" next.state.savedBatchLimit 1
  let high ← savedGet "Q" 22 next.plan #[200] #[200]
  let resumed := step (step next.state (arrivals #[198] 23)).state high
  assertTrue "alternating smaller arrivals cannot starve 200"
    ((State.findMessage resumed.state 200).any (·.flags.contains "starred") && resumed.state.feedMessageIds.contains 200)
  let mut draining := resumed
  for id in [199, 198] do
    let response ← savedGet "Q" 23 draining.plan #[id] #[id]
    draining := step draining.state response
  assertTrue "the remaining arrivals drain and restore the full limit"
    (draining.state.pendingStars.isEmpty && draining.state.savedBatchLimit == 100 &&
      draining.state.feedMessageIds == #[198, 199, 200])

  let ids := (Array.range 100).map (· + 1)
  for queued in [true, false] do
    let all := if queued then ids.push 101 else ids
    let batch := step { route := .saved } (.pollDone (.ok #[many.setObjValAs! "messages" all]))
    let .savedMessagesLoaded epoch gen attempted _ ← get batch.plan ids #[]
      | throw (IO.userError "missing first Saved batch")
    let failed := step batch.state (.savedMessagesLoaded epoch gen attempted (.error (.message "failed batch")))
    let retryIds := if queued then #[101] else ids.drop 50
    let response ← savedGet "Q" 21 failed.plan retryIds retryIds (delayed := true)
    assertEq "a failed batch halves the Saved limit" failed.state.savedBatchLimit 50
    let resumed := step failed.state response
    let resumed ← if queued then do
        assertEq "a separate singleton preserves the subdivided limit" resumed.state.savedBatchLimit 50
        let half ← get resumed.plan (ids.drop 50) (ids.drop 50)
        pure (step resumed.state half)
      else pure resumed
    assertEq "a successful half preserves the limit until the queue drains" resumed.state.savedBatchLimit 50
    let rest := ids.take 50
    let finish ← get resumed.plan rest rest
    let done := (step resumed.state finish).state
    assertTrue "the independent lookup and remaining stars all finish at the full limit"
      (done.pendingStars.isEmpty && done.feedMessageIds == all && done.savedBatchLimit == 100)

  -- Fail every request containing 1. In the large queue, add one ID per retry
  -- delay through 108, then three during each failing request.
  for (start, target) in [(2, 10), (101, 117)] do
    let initialIds := (Array.range start).map (· + 1)
    let mut active := step { route := .saved } (.pollDone (.ok #[many.setObjValAs! "messages" initialIds]))
    let mut lastId := start
    for _ in [:40] do
      if lastId >= target && active.state.pendingStars.map (·.id) == #[1] then break
      let task ← taskFor active.plan "saved-messages"
      let (task, delayed) := match task with
        | .request (.inr (.inl (.sleep _))) resume => (resume (.ok ()), true)
        | _ => (task, false)
      let .request (.inl _) reply := task | throw (IO.userError "missing Saved batch request")
      let .pure failed := reply (.error (.network "failed batch")) | throw (IO.userError "missing batch failure")
      let .savedMessagesLoaded _ _ attempted _ := failed | throw (IO.userError "missing Saved batch IDs")
      let mut current := active.state
      let early := start == 101 && lastId < 108
      if (if early then delayed else attempted.contains 1) then
        let count := if start == 2 || early then 1 else 3
        let arrivals := (Array.range count).map (lastId + 1 + ·)
        lastId := lastId + count
        let event := (many.setObjValAs! "messages" arrivals).setObjValAs! "rev" (21 + lastId)
        current := (step current (.pollDone (.ok #[event]))).state
        assertEq "arrivals queue behind earlier Saved requests" (current.pendingStars.map (·.id))
          (active.state.pendingStars.map (·.id) ++ arrivals)
      let response ← if attempted.contains 1 then pure failed else
        savedGet "Q" (21 + lastId) active.plan attempted (Util.sortDedupNat attempted) (delayed := delayed)
      active := step current response
      assertTrue "a persistent backlog cannot grow the batch limit" (active.state.savedBatchLimit <= current.savedBatchLimit)
    assertTrue "arrivals continue across repeated failures" (lastId >= target)
    assertEq "only the failing ID remains pending" (active.state.pendingStars.map (·.id)) #[1]
    assertEq "all healthy IDs and arrivals reach Saved" active.state.feedMessageIds
      ((Array.range (lastId - 1)).map (· + 2))
    let recovered ← savedGet "Q" (21 + lastId) active.plan #[1] #[1]
    let done := (step active.state recovered).state
    assertTrue "emptying the queue restores the full limit" (done.pendingStars.isEmpty && done.savedBatchLimit == 100)

private def testSearchHighlights : IO Unit := do
  let step := Update.update ()
  let row : LipWeb.Message := {
    id := 43, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "Beta", content := "Alpha Beta" }
  let page (m : LipWeb.Message) : MessagesResponse := {
    snapshotRev := 21, messages := #[m], foundAnchor := true, foundOldest := true, foundNewest := true }
  let channel := (step {} (.navigate (.channel 8))).state
  let cached := (step channel (feedPage channel (page row))).state
  let a := { row with matchContent := some "<b>Alpha</b> Beta" }
  let b := { row with matchContent := some "Alpha <b>Beta</b>", matchSubject := some "<b>Beta</b>" }
  let mut model := cached
  for (query, hit) in [("Alpha", a), ("Beta", b), ("sender:bob", row)] do
    let request := (step model (.navigate (.search query))).state
    model := (step request (feedPage request (page hit))).state
    assertEq s!"{query} replaces both cached highlights at the same revision" model.messages #[hit]
    assertEq s!"{query} displays only its own highlights" (State.feedMessages model) #[hit]
  let request := (step cached (.navigate (.search "Alpha"))).state
  let edit := Json.mkObj [("type", toJson "update_message"), ("message_id", toJson 43), ("rev", toJson 22)]
  let changed := Msg.pollDone (.ok #[edit.setObjValAs! "rendered_content" "edited"])
  for done in bothOrders request (feedPage request (page a)) changed do
    assertEq "a newer edit supersedes the highlighted text in either order"
      (State.feedMessages done) #[{ row with content := "edited" }]
  let highlighted := (step {} (.navigate (.search "Beta"))).state
  let search := feedPage highlighted (page b)
  let result := (step highlighted search).state
  for (plain, expected) in [(row, b), ({ row with content := "edited" }, { b with content := "edited", matchContent := none }),
      ({ row with subject := "Gamma" }, { b with subject := "Gamma", matchSubject := none })] do
    let history (model : Model) := (State.acceptBackgroundHistory model (.channel 8)
      { page plain with snapshotRev := 22 } #[]).1
    for done in [history result, (step (history highlighted) search).state] do
      assertEq "plain history preserves each unchanged search field" (State.feedMessages done) #[expected]
  let raw := State.applyEvent result (edit.setObjValAs! "content" "new raw text")
  assertEq "a raw edit clears only the content highlight" (State.feedMessages raw)
    #[{ b with rawContent := some "new raw text", matchContent := none }]
  let renamed := State.applyEvent result (edit.setObjValAs! "subject" "Gamma")
  assertEq "a rename clears only the subject highlight" (State.feedMessages renamed)
    #[{ b with subject := "Gamma", matchSubject := none }]
  let alpha := (step renamed (.navigate (.search "Alpha"))).state
  let late := State.reconcileHistory alpha (.search "Alpha") (page a) #[]
  let current := #[{ a with subject := "Gamma" }]
  assertEq "a later query can still highlight unchanged content after a rename" late.cache.messages current
  assertEq "both history projections use the updated cache" (late.cacheMessages, late.feedMessages) (current, current)
  let plain := { row with subject := "Alpha", content := "Alpha" }
  let hit := { plain with matchSubject := some "<b>Alpha</b>", matchContent := some "<b>Alpha</b>" }
  let request := (step {} (.navigate (.search "Alpha"))).state
  let found := (step request (feedPage request (page hit))).state
  let opened := (step found (.openThread 8 "Alpha" (some 43))).state
  let some tp := opened.threadPanel | throw (IO.userError "missing Alpha thread")
  let history (rev : Nat) := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok {
    page plain with snapshotRev := rev })
  let check (label : String) (model : Model) (expected : LipWeb.Message) := do
    assertEq label (State.findMessage model 43) (some expected)
    assertEq label (model.threadPanel.map (·.messages)) (some #[expected])
  check "plain thread history keeps both active Alpha highlights" (step opened (history 22)).state hit
  let beta := (step opened (.navigate (.search "Beta"))).state
  let empty := (step beta (feedPage beta { page plain with snapshotRev := 22, messages := #[] })).state
  check "switching to Beta clears both Alpha highlights" empty plain
  check "plain thread history cannot restore Alpha highlights" (step empty (history 23)).state plain
  for rev in [21, 23] do
    let delayed := State.reconcileHistory empty (.search "Alpha") { page hit with snapshotRev := rev } #[]
    check "a delayed Alpha result cannot highlight the Beta thread" delayed.cache plain

private def testConcurrentHistoryEdits : IO Unit := do
  let step := Update.update ()
  let old : LipWeb.Message := {
    id := 43, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "Q"
    content := "original mention", flags := #["mentioned"], lastMovedTimestamp := some 20 }
  let edited := { old with content := "edited", flags := #[], lastEditTimestamp := some 21 }
  let page (rev : Nat) (rows : Array LipWeb.Message) : MessagesResponse :=
    { snapshotRev := rev, messages := rows, foundAnchor := true, foundOldest := true, foundNewest := true }
  for route in [ViewRoute.mentions, .channel 8] do
    let feed := (step {} (.navigate route)).state
    let pending := (step feed (.openThread 8 "Q" none)).state
    let some tp := pending.threadPanel | throw (IO.userError "missing concurrent Q panel")
    let channel := feedPage feed (page (if route == .mentions then 20 else 21) #[if route == .mentions then old else edited])
    let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false
      (.ok (page (if route == .mentions then 21 else 20) #[if route == .mentions then edited else old]))
    for (first, second) in [(thread, channel), (channel, thread)] do
      let done := (step (step pending first).state second).state
      assertEq "same-topic edit wins in cache" done.messages #[edited]
      assertEq "same-topic edit revalidates the feed" done.feedMessageIds (if route == .mentions then #[] else #[43])
      assertEq "same-topic edit refreshes the thread" (done.threadPanel.map (·.messages)) (some #[edited])

  let added := { edited with flags := #["mentioned"] }
  let feed := (step { messages := #[{ old with flags := #[] }] } (.navigate .mentions)).state
  let pending := (step feed (.openThread 8 "Q" none)).state
  let some tp := pending.threadPanel | throw (IO.userError "missing Q panel for a new mention")
  let thread := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok (page 21 #[added]))
  let empty := feedPage feed (page 20 #[])
  for (first, second) in [(thread, empty), (empty, thread)] do
    let done := (step (step pending first).state second).state
    assertEq "thread edit adds a mention in either order" (State.feedMessages done) #[added]

private def testThreadStartedDestination : IO Unit := do
  let step := Update.update ()
  let root : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "Bob", streamId := some 7, content := "Q" }
  let initial : Model := {
    channels := #[{ id := 7, name := "Source", subscribed := true }, { id := 8, name := "Public" }]
    route := .channel 7, csrfToken := "token", messages := #[root], feedMessageIds := #[43], messageRev := .ofList [(43, 20)] }
  let patch := step initial (.channelTopicsForThread 43 7 (.ok #[]))
  let .request (.inl op) reply ← taskFor patch.plan "start-thread-move" | throw (IO.userError "missing thread PATCH")
  assertTrue "thread creation changes only the topic" (op.request.method == "PATCH" && op.request.url == "/json/messages/43" &&
    (String.fromUTF8? op.request.body).any fun body => body.contains "topic=Q" && !body.contains "stream_id")
  let body := (Json.mkObj [("rev", toJson 22), ("stream_id", toJson 8)]).compress.toUTF8
  let .pure ack := reply (.ok { status := 200, body }) | throw (IO.userError "missing PATCH result")
  let row := messageJson 43 8 "Q"
  let moved := Msg.pollDone (.ok #[Json.mkObj [("type", toJson "update_message"), ("rev", toJson 21),
    ("message_id", toJson 43), ("stream_id", toJson 7), ("orig_subject", toJson ""),
    ("new_stream_id", toJson 8), ("message", row)]])
  let started := Msg.pollDone (.ok #[Json.mkObj [("type", toJson "update_message"), ("rev", toJson 22),
    ("message_id", toJson 43), ("stream_id", toJson 8), ("orig_subject", toJson ""),
    ("subject", toJson "Q"), ("message", row.setObjValAs! "subject" "Q")]])
  let checkReply := assertThreadReply 8 "Q" 43
  let check (model : Model) : IO Unit := do
    checkReply model
    assertTrue "the root leaves stream 7 immediately" (model.feedMessageIds.isEmpty && model.messageRev[43]? == some 22 &&
      model.lastConversation[43]? == some (.topic 8 "q") &&
      (State.findMessage model 43).any fun m => m.streamId == some 8 && m.subject == "Q" &&
        model.threadPanel.any fun t => t.messages == #[m] && t.panelReturnRev[43]? == some 22)
  for (before, after) in [([], [moved, started]), ([moved], [started]), ([moved, started], [])] do
    let pending := before.foldl (fun m msg => (step m msg).state) patch.state
    let mut current := (step pending ack).state
    check current
    for msg in after do
      current := (step current msg).state
      check current
  let .pure legacy := reply (.ok { status := 200, body := (Json.mkObj [("rev", toJson 22)]).compress.toUTF8 })
    | throw (IO.userError "missing legacy PATCH result")
  check (step (step patch.state moved).state legacy).state

  -- A member subscribed only to the source sees a deletion instead of the move.
  let deletion (rev sid : Nat) (topic : String) := Json.mkObj [("type", toJson "delete_message"),
    ("message_type", toJson "stream"), ("message_id", toJson 43), ("message_ids", toJson #[43]),
    ("rev", toJson rev), ("stream_id", toJson sid), ("topic", toJson topic)]
  let removed := Msg.pollDone (.ok #[deletion 21 7 ""])
  let evicted := (step patch.state removed).state
  assertTrue "source deletion evicts 43" ((State.findMessage evicted 43).isNone && evicted.deletedRev[43]? == some 21)
  let opened := step evicted ack
  checkReply opened.state
  let .request (.inl history) _ ← taskFor opened.plan "load-thread" | throw (IO.userError "missing thread history")
  assertTrue "PATCH requests public Q history"
    (history.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 8 "Q")).compress))
  let some tp := opened.state.threadPanel | throw (IO.userError "missing public panel")
  assertTrue "the panel waits for the evicted root" (tp.loading && tp.messages.isEmpty)
  let page : MessagesResponse := {
    snapshotRev := 22, messages := #[{ root with streamId := some 8, subject := "Q" }]
    foundAnchor := true, foundOldest := true, foundNewest := true }
  check (step opened.state (.threadLoaded tp.panelId tp.historyRequestGen false (.ok page))).state
  check (step (step patch.state ack).state removed).state

  let centered := { patch.state with route := .near 43, nearConversation := some (.topic 7 "") }
  let reload := step (step centered removed).state ack
  assertEq "the centered feed follows the PATCH" reload.state.nearPreview (some (.topic 8 "q"))
  let _ ← taskFor reload.plan "load-feed"
  let _ ← taskFor reload.plan "load-thread"
  let globalDelete := Json.mkObj [("type", toJson "delete_message"), ("message_id", toJson 43), ("rev", toJson 23)]
  let narrow := (step evicted (.navigate (.topic 8 "Q" (some 43)))).state
  let missing := (step narrow (feedPage narrow { page with messages := #[], foundAnchor := false })).state
  let inQ := (step (step patch.state moved).state started).state
  let toR := (topicMove 23 43 "Q" "R" "change_one").setObjValAs! "stream_id" 8
  let inR := (step inQ (.pollDone (.ok #[toR]))).state
  assertTrue "43 moved again before the PATCH reply" ((State.findMessage inR 43).any (·.subject == "R"))
  let anchored := (step inR (.navigate (.topic 8 "R" (some 43)))).state
  let early := (step inQ (.navigate (.topic 8 "R" (some 43)))).state
  assertTrue "navigation saves Q before the live move" (early.outsideAnchor.any fun (m, rev) =>
    m.id == 43 && m.subject == "Q" && rev == 22)
  let miss := { page with snapshotRev := 24, messages := #[], foundAnchor := false }
  let missingR := (step early (feedPage early miss)).state
  assertTrue "the R miss alone preserves Q at revision 22"
    (missingR.messageRev[43]? == some 22 && (State.findMessage missingR 43).any (·.subject == "Q"))
  let pendingQ := (step initial (.navigate (.topic 8 "Q"))).state
  let cachedQ := (step pendingQ (feedPage pendingQ { page with snapshotRev := 21 })).state
  let linkedR := (step cachedQ (.navigate (.topic 8 "R" (some 43)))).state
  let missedR := (step linkedR (feedPage linkedR { miss with snapshotRev := 23 })).state
  assertTrue "Q is still cached when the PATCH reply arrives"
    (missedR.messageRev[43]? == some 21 && (State.findMessage missedR 43).any (·.subject == "Q"))
  let late := step missedR (.threadStarted missedR.queueEpoch 7 "R" 43 (.ok (22, some 8)))
  assertTrue "the omitted PATCH destination supersedes Q without opening either thread"
    ((State.findMessage late.state 43).isNone && late.state.messageRev[43]? == some 22 &&
      late.state.lastConversation[43]? == some (.topic 8 "r") &&
      late.state.threadPanel.isNone && late.plan.directives.isEmpty)
  let ackR := Msg.threadStarted evicted.queueEpoch 7 "R" 43 (.ok (22, some 8))
  let linked := (step evicted (.navigate (.topic 8 "R" (some 43)))).state
  let omitted := (step linked (feedPage linked { miss with snapshotRev := 23 })).state
  for (source, canOpen) in [(omitted, false), (evicted, true)] do
    let pending := (step source (.navigate (.topic 8 "Q"))).state
    let history := feedPage pending { page with snapshotRev := 21 }
    for done in bothOrders pending history ackR do
      assertTrue s!"PATCH after eviction supersedes public Q in either order (canOpen={canOpen})"
        (done.messageRev[43]? == some 22 && done.lastConversation[43]? == some (.topic 8 "r") &&
          done.feedMessageIds.isEmpty && (State.findMessage done 43).all (·.subject == "R"))
      if canOpen then
        assertThreadReply 8 "R" 43 done
        let some panel := done.threadPanel | throw (IO.userError "missing R panel")
        let empty := Msg.threadLoaded panel.panelId panel.historyRequestGen false
          (.ok { miss with snapshotRev := 23 })
        let cleared := (step done empty).state
        assertEq "complete R history evicts the provisional PATCH body" (State.findMessage cleared 43) none
        assertTrue "complete R history clears even a bodyless root and records its omission"
          (!cleared.provisionalContentIds.contains 43 && !cleared.feedMessageIds.contains 43 &&
            (cleared.absentRev.getD 43 #[]).contains (.stream (some 8) (some "r"), 23) &&
            cleared.threadPanel.any fun t => t.messages.isEmpty && t.rootMessageId.isNone && t.emptyAtRev == some 23)
        let rename := (topicMove 24 43 "R" "S" "change_all").setObjValAs! "stream_id" 8
        assertEq "the PATCH confirms R for a later rename even without a cached body"
          ((State.applyEvent cleared rename).threadPanel.map (·.topic)) (some "S")
        let live := Json.mkObj [("type", toJson "message"), ("rev", toJson 24),
          ("message", (messageJson 45 8 "reply").setObjValAs! "subject" "R")]
        let arrived := State.applyEvent done live
        assertEq "the panel records the live reply revision" (arrived.threadPanel.bind (·.panelReturnRev[45]?)) (some 24)
        let newer := (step arrived empty).state
        assertTrue "complete R history preserves a newer live reply"
          ((State.findMessage newer 43).isNone && newer.messageRev[45]? == some 24 &&
            newer.threadPanel.any fun t => t.messages.map (·.id) == #[45] &&
              t.rootMessageId == some 45 && t.emptyAtRev.isNone)
      else
        assertTrue "an omitted R stays closed and uncached"
          (done.threadPanel.isNone && (State.findMessage done 43).isNone)
  let evicted := (step anchored (feedPage anchored miss)).state
  for superseded in evicted :: bothOrders early (feedPage early miss) (.pollDone (.ok #[toR])) do
    assertTrue "the R miss evicts 43 but retains the newer move"
      ((State.findMessage superseded 43).isNone && superseded.messageRev[43]? == some 23 &&
        superseded.lastConversation[43]? == some (.topic 8 "r") && superseded.outsideAnchor.isNone)
    let ignored := step superseded ack
    assertTrue "the stale PATCH cannot reopen Q" (ignored.state.threadPanel.isNone && ignored.plan.directives.isEmpty)
  for ignored in [step evicted legacy, step missing ack,
      step (step patch.state (.pollDone (.ok #[deletion 22 7 ""]))).state ack,
      step (step evicted (.pollDone (.ok #[deletion 22 8 "Q"]))).state ack,
      step (step evicted (.pollDone (.ok #[globalDelete]))).state ack] do
    assertTrue "missing, superseded or deleted PATCH destination stays closed"
      (ignored.state.threadPanel.isNone && ignored.plan.directives.isEmpty)

private def testThreadStartedContent : IO Unit := do
  let step := Update.update ()
  let root : LipWeb.Message := { id := 43, senderId := 2, senderFullName := "", streamId := some 8, content := "A" }
  let initial : Model := {
    route := .channel 8, messages := #[root], feedMessageIds := #[43], messageRev := .ofList [(43, 20)] }
  let edit := Json.mkObj [("type", toJson "update_message"), ("rev", toJson 21), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson ""), ("rendered_content", toJson "B")]
  let row := (messageJson 43 8 "B").setObjValAs! "subject" "Q"
  let move := Json.mkObj [("type", toJson "update_message"), ("rev", toJson 22), ("message_id", toJson 43),
    ("stream_id", toJson 8), ("orig_subject", toJson ""), ("subject", toJson "Q"), ("message", row)]
  let patch := Msg.threadStarted initial.queueEpoch 8 "Q" 43 (.ok (22, some 8))
  let expected := { root with content := "B", subject := "Q" }
  let check (m : Model) : IO Unit := do
    assertEq "full move row confirms the edit in the feed" (State.feedMessages m) #[expected]
    assertEq "full move row confirms the edit in the thread" (m.threadPanel.map (·.messages)) (some #[expected])
    assertTrue "content is authoritative at the PATCH revision"
      (m.messageRev[43]? == some 22 && m.provisionalContentIds.isEmpty)
  for done in bothOrders initial patch (.pollDone (.ok #[edit, move])) do check done
  let pending := State.applyEvent (step initial patch).state edit
  assertTrue "the delayed edit cannot revert the confirmed topic"
    (pending.provisionalContentIds == #[43] && (State.findMessage pending 43).any (·.subject == "Q"))
  let some tp := pending.threadPanel | throw (IO.userError "missing patched panel")
  let page : MessagesResponse := {
    snapshotRev := 22, messages := #[expected], foundAnchor := true, foundOldest := true, foundNewest := true }
  let history := Msg.threadLoaded tp.panelId tp.historyRequestGen false (.ok page)
  check (step pending history).state
  for done in bothOrders pending history (.pollDone (.ok #[move])) do check done

private def testThreadStartedOnNeighbor : IO Unit := do
  let step := Update.update ()
  let general (id : Nat) : LipWeb.Message := { id, senderId := 2, senderFullName := "Bob", streamId := some 8 }
  let root := { general 43 with content := "A", lastMovedTimestamp := some 10 }
  let start := (step { channels := #[{ id := 8, name := "Public", subscribed := false }] } (.navigate (.near 42))).state
  let page : MessagesResponse :=
    { messages := #[general 42, root], foundAnchor := true, foundOldest := true, foundNewest := true }
  let loaded := (step start (feedPage start page)).state
  let patch := step loaded (.channelTopicsForThread 43 8 (.ok #[]))
  let .request (.inl _) reply ← taskFor patch.plan "start-thread-move" | throw (IO.userError "missing thread PATCH")
  let .pure ack := reply (.ok { status := 200, body := (Json.mkObj [("rev", toJson 20)]).compress.toUTF8 }) | throw (IO.userError "missing PATCH result")
  let replaced := { loaded with queueEpoch := loaded.queueEpoch + 1 }
  let ignored := step replaced ack
  assertTrue "expired queue cannot start a thread" (ignored.state.messages == loaded.messages &&
    ignored.state.threadPanel.isNone && ignored.plan.directives.isEmpty)
  let opened := (step loaded ack).state
  assertEq "thread start immediately removes the general-chat neighbor" opened.feedMessageIds #[42]
  let some tp := opened.threadPanel | throw (IO.userError "missing new thread")
  let a := { root with subject := "A", lastMovedTimestamp := some 20 }
  let done := (step opened (.threadLoaded tp.panelId tp.historyRequestGen false (.ok { page with snapshotRev := 21, messages := #[a] }))).state
  assertEq "thread PATCH followed by later history"
    (opened.messageRev[43]?, done.messageRev[43]?) (some 20, some 21)
  assertTrue "public thread history needs no move event" (done.feedMessageIds == #[42] &&
    done.historyRequestGen == loaded.historyRequestGen && done.nearConversation == some (.topic 8 "") &&
    done.threadPanel.any (·.messages == #[a]))

  let move (src dest : String) (ts : Nat) := Json.mkObj [("rev", toJson ts), ("type", toJson "update_message"),
    ("message_id", toJson 43), ("stream_id", toJson 8), ("orig_subject", toJson src),
    ("subject", toJson dest), ("edit_timestamp", toJson ts)]
  let confirmed := (step loaded (.pollDone (.ok #[move "" "A" 20, move "A" "B" 21]))).state
  let b := { a with subject := "B", lastMovedTimestamp := some 21 }
  assertEq "poll confirmed the second move" (State.findMessage confirmed 43) (some b)
  let late := (step confirmed ack).state
  assertEq "delayed PATCH preserves the confirmed row" (State.findMessage late 43) (some b)
  assertEq "delayed PATCH keeps general-chat neighbors scoped" late.feedMessageIds #[42]
  assertTrue "delayed PATCH opens B" (late.threadPanel.any fun panel =>
    panel.streamId == 8 && panel.topic == "B" && panel.messages == #[b])

  let returned := (step loaded (.pollDone (.ok #[move "" "A" 20, move "A" "" 21]))).state
  let late := step returned ack
  assertEq "delayed PATCH keeps the round-trip root in general chat" (State.feedMessages late.state)
    #[general 42, { root with lastMovedTimestamp := some 21 }]
  assertTrue "round-trip does not open A" (late.state.threadPanel.isNone && late.plan.directives.isEmpty)
  let tied := State.applyEvents loaded #[move "" "P" 20, (move "P" "" 20).setObjValAs! "rev" 21]
  let patch := step tied (.channelTopicsForThread 43 8 (.ok #[]))
  let .request (.inl _) reply ← taskFor patch.plan "start-thread-move" | throw (IO.userError "missing tied PATCH")
  let .pure tiedAck := reply (.ok { status := 200, body := (Json.mkObj [("rev", toJson 22)]).compress.toUTF8 }) | throw (IO.userError "missing tied result")
  assertEq "PATCH uses its commit revision" ((step tied tiedAck).state.threadPanel.map (·.topic)) (some "A")
  let returned := (step tied (.pollDone (.ok #[
    (move "" "A" 20).setObjValAs! "rev" 22, (move "A" "" 20).setObjValAs! "rev" 23]))).state
  assertEq "every same-second move advances the revision" (tied.messageRev[43]?, returned.messageRev[43]?)
    (some 21, some 23)
  let late := step returned tiedAck
  assertEq "same-second round trip keeps the original general-chat row" (State.feedMessages late.state)
    #[general 42, { root with lastMovedTimestamp := some 20 }]
  assertTrue "same-second round trip cannot open obsolete A" (late.state.threadPanel.isNone && late.plan.directives.isEmpty)
  let pending := (step tied (.navigate (.channel 8))).state
  let edited := { root with lastMovedTimestamp := some 20, lastEditTimestamp := some 21, content := "edited" }
  let history := (step pending (feedPage pending { page with snapshotRev := 24, messages := #[edited] })).state
  assertEq "same-topic history advances the revision" history.messageRev[43]? (some 24)
  let returned := (step history (.pollDone (.ok #[
    (move "" "A" 20).setObjValAs! "rev" 22, (move "A" "" 20).setObjValAs! "rev" 23]))).state
  assertEq "both moves were reflected in the newer edit" returned.messageRev[43]? (some 24)
  let late := step returned tiedAck
  assertEq "delayed PATCH keeps the edited general-chat row" (State.feedMessages late.state) #[edited]
  assertTrue "history before poll cannot reopen obsolete A" (late.state.threadPanel.isNone && late.plan.directives.isEmpty)
  let batch := State.applyEvent history ((move "" "A" 20).setObjValAs! "message_ids" #[42, 43, 44])
  assertEq "batch preserves newer history and only stamps actual rows"
    (batch.messageRev[42]?, batch.messageRev[43]?, batch.messageRev[44]?) (some 20, some 24, none)

  let prior := { edited with content := "A" }
  let pending := (step { messages := #[{ root with subject := "P" }] } (.navigate (.channel 8))).state
  let ready := (step pending (feedPage pending { page with snapshotRev := 21, messages := #[prior] })).state
  let lookup := step ready (.replyInThread 43)
  let patch := step lookup.state (.channelTopicsForThread 43 8 (.ok #["P"]))
  let .request (.inl _) reply ← taskFor patch.plan "start-thread-move" | throw (IO.userError "missing new PATCH")
  let .pure started := reply (.ok { status := 200, body := (Json.mkObj [("rev", toJson 22)]).compress.toUTF8 }) | throw (IO.userError "missing new result")
  for events in [#[move "P" "" 20], #[move "X" "P" 19, move "P" "" 20]] do
    let earlier := (step patch.state (.pollDone (.ok events))).state
    assertEq "history already accounts for the prior moves" earlier.messageRev[43]? ready.messageRev[43]?
    let opened := (step earlier started).state
    assertTrue "delayed moves into general chat cannot cancel a new thread"
      (opened.threadPanel.any fun t =>
        t.topic == "A" && t.messages == #[{ prior with subject := "A" }])
    let confirmed := State.applyEvent earlier (move "" "A" 22)
    assertEq "a move confirmed before the PATCH response also opens A"
      ((step confirmed started).state.threadPanel.map (·.topic)) (some "A")
  for event in [move "A" "" 20, (move "P" "" 20).setObjValAs! "new_stream_id" 9] do
    let moved := State.applyEvent patch.state (event.setObjValAs! "rev" 23)
    assertTrue "leaving the target or changing streams still invalidates the PATCH"
      (step moved started).state.threadPanel.isNone

  let deleted := Json.mkObj [("rev", toJson 23), ("type", toJson "delete_message"), ("message_id", toJson 43)]
  let late := step (step loaded (.pollDone (.ok #[deleted]))).state ack
  assertTrue "deleted root cannot open A" ((State.findMessage late.state 43).isNone &&
    late.state.feedMessageIds == #[42] && late.state.threadPanel.isNone && late.plan.directives.isEmpty)

  let start := (step loaded (.navigate (.near 43))).state
  let centered := (step start (feedPage start page)).state
  for topic in ["B", ""] do
    let row := ((messageJson 43 9 "moved").setObjValAs! "subject" topic).setObjValAs! "last_moved_timestamp" 21
    let away := ((move "A" topic 21).setObjValAs! "new_stream_id" 9).setObjValAs! "message" row
    let pending := (step centered (.pollDone (.ok #[move "" "A" 20, away]))).state
    let late := (step pending ack).state
    assertTrue "late PATCH leaves the cross-stream reload intact" (late.messages == pending.messages &&
      late.nearPreview == some (.topic 9 topic.toLower) && late.historyRequestGen == pending.historyRequestGen &&
      late.feedLoading && late.feedMessageIds.isEmpty)
    assertEq "only a named destination opens a panel" (late.threadPanel.map fun t => (t.streamId, t.topic))
      (if topic.isEmpty then none else some (9, topic))

private def testSameChannelMoves : IO Unit := do
  let step := Update.update ()
  let route := ViewRoute.topic 8 "Dest"
  let ids := (Array.range 200).map (· + 101)
  let page : MessagesResponse := {
    messages := (ids.filter fun id => id < 150 || id > 152).map fun id =>
      { id, senderId := 2, senderFullName := "Bob", streamId := some 8, subject := "Dest" }
    foundAnchor := true, foundOldest := false, foundNewest := true
  }
  let moves := #[150, 151, 152].map fun id => Json.mkObj [
    ("rev", toJson 20), ("type", toJson "update_message"), ("id", toJson id), ("message_ids", toJson #[id]),
    ("stream_id", toJson 8), ("orig_subject", toJson "Source"), ("subject", toJson "Dest"),
    ("flags", toJson (if id == 151 then #["mentioned"] else #["wildcard_mentioned"])),
    ("propagate_mode", toJson (if id == 150 then "change_one" else "change_all")),
    ("message", (messageJson id 8 "moved").setObjValAs! "subject" "Dest")]
  for inFlight in [false, true] do
    let start : Model := {
      route, feedLoad := .initial, threadPanel := some { streamId := 8, topic := "Dest" }
      channels := #[{ id := 8, name := "General", subscribed := false }]
      topicPolicies := Std.HashMap.ofList [((8, "dest"), 1)]
      unreadIds := #[150, 151, 152], unreadMentionIds := #[150, 151, 152]
    }
    let load (m : Model) :=
      let m := (step m (feedPage m page)).state
      (step m (.threadLoaded 0 0 false (.ok { page with foundOldest := true }))).state
    let before := if inFlight then start else load start
    let live := (step before (.pollDone (.ok moves))).state
    if inFlight then
      assertTrue "moves journaled for both reads" (live.feedChanges.size == 3 &&
        live.threadPanel.any (·.historyChanges.size == 3))
    let done := if inFlight then load live else live
    assertEq "same-channel moves fill feed gaps" done.feedMessageIds ids
    assertEq "moves keep contiguous history anchor" done.feedHistoryAnchor (some 101)
    assertEq "same-channel moves fill thread gaps" (done.threadPanel.map (·.messages.map (·.id))) (some ids)
    assertEq "destination received snapshot" ((State.findMessage done 150).map (·.content)) (some "moved")
    assertEq "former subscriber keeps unread deliveries" done.unreadIds #[150, 151, 152]
    assertEq "muted destination matches fresh registration" done.unreadMentionIds #[151]
    assertEq "former subscriber wildcard moves with snapshot" done.unreadWildcards[150]? (some (8, "dest"))

private def testMovingPanel : IO Unit := do
  let step := Update.update ()
  let root : LipWeb.Message := { id := 1, senderId := 2, senderFullName := "Bob", streamId := some 7, subject := "Old" }
  let moved := Json.mkObj [("rev", toJson 1), ("type", toJson "update_message"), ("message_id", toJson 1),
    ("stream_id", toJson 7), ("new_stream_id", toJson 8), ("orig_subject", toJson "Old"),
    ("subject", toJson "New"), ("propagate_mode", toJson "change_all")]
  for kind in ["initial", "earlier", "root", "uncached"] do
    let messages := if kind == "uncached" then #[] else #[root]
    let panel : ThreadPanelState := {
      streamId := 7, topic := "Old", messages, loading := kind == "initial" || kind == "uncached"
      loadingEarlier := kind == "earlier", loadingRoot := kind == "root", historyChanges := #[Json.null]
    }
    let result := step { messages, threadPanel := some panel } (.pollDone (.ok #[moved]))
    let some tp := result.state.threadPanel | throw (IO.userError "lost panel")
    assertTrue "restarted history" (tp.loading && !tp.loadingEarlier && !tp.loadingRoot && tp.historyChanges.isEmpty)
    let [.start key fetch] := result.plan.directives | throw (IO.userError "missing panel reload")
    let .request (.inl op) _ := fetch.task | throw (IO.userError "no panel HTTP request")
    assertTrue "reload moved destination" (key.value == "load-thread" &&
      op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 8 "New")).compress))
    let stale : MessagesResponse := { messages := #[root], foundAnchor := true, foundOldest := true, foundNewest := true }
    let late := if kind == "root" then Msg.threadRootLoaded panel.panelId panel.historyRequestGen (.ok stale)
      else Msg.threadLoaded panel.panelId panel.historyRequestGen (kind == "earlier") (.ok stale)
    let pending := (step result.state late).state
    assertTrue "stale panel response ignored" (pending.threadPanel.any fun t =>
      t.loading && t.messages.all (·.streamId == some 8))
    let dest := { root with streamId := some 8, subject := "New" }
    let fresh := { stale with messages := #[dest, { dest with id := 2 }] }
    let done := (step pending (.threadLoaded tp.panelId tp.historyRequestGen false (.ok fresh))).state
    let next := State.applyEvent done (Json.mkObj [("rev", toJson 4), ("type", toJson "delete_message"), ("message_id", toJson 99)])
    assertTrue "new history finished" (next.threadPanel.any fun t =>
      !t.loading && !t.loadingEarlier && !t.loadingRoot && t.historyChanges.isEmpty &&
        t.messages.map (·.id) == #[1, 2])

  let panel : ThreadPanelState := { panelId := 5, streamId := 7, topic := "Old", messages := #[root] }
  let .ok registration := JsonCodec.decodeBootstrap (Json.mkObj [
      ("queue_id", toJson "fresh"), ("snapshot_rev", toJson 20)])
    | throw (IO.userError "missing registration for thread reload")
  let registered := step { messages := #[root], threadPanel := some { panel with loading := false } }
    (.reRegisterDone (.ok registration))
  let some previous := registered.state.threadPanel | throw (IO.userError "lost reconnected panel")
  assertTrue "re-registration reloads the cleared source" (previous.loading && previous.messages.isEmpty &&
    registered.plan.keys.any (·.value == "load-thread"))
  let empty (rev : Nat) := Msg.threadLoaded previous.panelId previous.historyRequestGen false (.ok {
    snapshotRev := rev, messages := #[], foundAnchor := true, foundOldest := true, foundNewest := true })
  let rename := Msg.pollDone (.ok #[moved.setObjValAs! "rev" 21])
  let earlier := (step registered.state (empty 20)).state
  assertTrue "a pre-move empty snapshot alone cannot redirect a panel"
    ((step earlier rename).state.threadPanel.any (·.topic == "Old"))
  for historyFirst in [true, false] do
    let before := if historyFirst then (step registered.state (empty 21)).state else registered.state
    let redirect := step before rename
    let .request (.inl op) _ ← taskFor redirect.plan "load-thread" | throw (IO.userError "missing destination reload")
    assertTrue "the reconnected panel reloads New in either order"
      (op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 8 "New")).compress))
    let waiting := if historyFirst then redirect.state else (step redirect.state (empty 21)).state
    let some tp := waiting.threadPanel | throw (IO.userError "lost redirected panel")
    assertTrue "empty source history cannot strand the panel" (tp.loading && tp.streamId == 8 && tp.topic == "New" &&
      tp.emptyAtRev.isNone && tp.historyRequestGen == previous.historyRequestGen + 1)
    let dest := { root with streamId := some 8, subject := "New" }
    let done := step waiting (.threadLoaded tp.panelId tp.historyRequestGen false (.ok {
      snapshotRev := 21, messages := #[dest], foundAnchor := true, foundOldest := true, foundNewest := true }))
    assertTrue "destination history restores the moved root" (done.state.threadPanel.any fun t =>
      !t.loading && t.messages == #[dest] && t.rootMessageId == some 1)
  let edit := Json.mkObj [("id", toJson 1), ("rev", toJson 2), ("type", toJson "update_message"),
    ("message_id", toJson 1), ("rendered_content", toJson "edited")]
  let back := Json.mkObj [("id", toJson 2), ("rev", toJson 3), ("type", toJson "update_message"), ("message_id", toJson 1),
    ("stream_id", toJson 8), ("new_stream_id", toJson 7), ("orig_subject", toJson "New"),
    ("subject", toJson "Old"), ("propagate_mode", toJson "change_all")]
  let result := step { messages := #[root], threadPanel := some panel }
    (.pollDone (.ok #[moved.setObjValAs! "id" 0, edit, back]))
  let some tp := result.state.threadPanel | throw (IO.userError "lost round-trip panel")
  assertTrue "both moves invalidate history" (tp.loading && tp.historyRequestGen == 2 && tp.topic == "Old")
  let [.start key fetch] := result.plan.directives | throw (IO.userError "expected one round-trip reload")
  let .request (.inl op) reply := fetch.task | throw (IO.userError "no round-trip HTTP request")
  assertTrue "reload final target" (key.value == "load-thread" &&
    op.request.url.contains (Util.urlEncode (Api.narrowJson (.topic 7 "Old")).compress))
  let stale : MessagesResponse := { messages := #[root], foundAnchor := true, foundOldest := true, foundNewest := true }
  let pending := (step result.state (.threadLoaded panel.panelId panel.historyRequestGen false (.ok stale))).state
  assertTrue "round-trip rejects stale page" (pending.lastEventId == 2 &&
    pending.threadPanel.any fun t => t.loading && t.messages.map (·.content) == #["edited"])
  let fresh := (messageJson 1 7 "edited").setObjValAs! "subject" "Old"
  let body := Json.mkObj [("messages", Json.arr #[fresh])]
  let .pure loaded := reply (.ok { status := 200, body := body.compress.toUTF8 })
    | throw (IO.userError "missing round-trip reload response")
  let done := (step pending loaded).state
  assertTrue "fresh page completes with edit" (done.threadPanel.any fun t =>
    !t.loading && t.messages.map (·.content) == #["edited"])

private def testMoveUnreads : IO Unit := do
  let boot (sid : Option Nat) : IO Model := do
    let streams := sid.toList.map fun id => Json.mkObj [("stream_id", toJson id), ("unread_message_ids", toJson #[27])]
    let .ok data := JsonCodec.decodeBootstrap (Json.mkObj [
      ("user_id", toJson 1), ("unread_msgs", Json.mkObj [("streams", toJson streams)]),
      ("subscriptions", Json.arr #[Json.mkObj [("stream_id", toJson 8), ("name", toJson "Destination")]]),
      ("unsubscribed", Json.arr #[Json.mkObj [("stream_id", toJson 7), ("name", toJson "Source")]])])
      | throw (IO.userError "unread bootstrap failed")
    return State.applyBootstrap {} data "#narrow/channel/7-source"
  let counts := fun (m : Model) => (State.channelUnreadCount m 7, State.channelUnreadCount m 8, State.totalAllUnreads m)
  let fromSource ← boot (some 7)
  let atDest ← boot (some 8)
  let empty ← boot none
  let membership (op : String) := Json.mkObj [("type", toJson "subscription"), ("op", toJson op),
    ("subscriptions", Json.arr #[Json.mkObj [("stream_id", toJson 7), ("name", toJson "Source")]])]
  let delivery := Json.mkObj [("rev", toJson 1), ("type", toJson "message"), ("message", messageJson 27 8 "moved")]
  let move (src dst : Nat) (flags : Array String) := Json.mkObj [
    ("rev", toJson (if src == 7 then 20 else 21)), ("type", toJson "update_message"), ("message_id", toJson 27), ("stream_id", toJson src),
    ("new_stream_id", toJson dst), ("message", (messageJson 27 dst "moved").setObjValAs! "flags" flags)]
  let left := State.applyEvents fromSource #[membership "add", membership "remove", delivery]
  assertEq "redelivery after leaving source" (counts left) (counts atDest)
  let gone := State.applyEvent left (Json.mkObj [("rev", toJson 2), ("type", toJson "delete_message"), ("message_id", toJson 27)])
  assertEq "return to unsubscribed channel" (counts gone) (counts empty)
  let joined := State.applyEvents empty #[membership "add", move 7 8 #[]]
  assertEq "newly delivered after joining source" (counts joined) (counts atDest)
  assertEq "return to subscribed channel" (counts (State.applyEvent joined (move 8 7 #[]))) (counts fromSource)
  let read := State.applyEvent joined (move 8 7 #["read"])
  assertEq "read snapshot clears both buckets" (counts read, read.unreadIds) (counts empty, #[])

  let step := Update.update ()
  let late := (step (State.applyEvent empty (membership "add")) (.navigate (.channel 8))).state
  let row := ((messageJson 27 8 "moved").setObjValAs! "subject" "Q").setObjValAs! "last_moved_timestamp" 20
  let event := ((move 7 8 #[]).setObjValAs! "message" row).setObjValAs! "orig_subject" "Q"
  let poll := Msg.pollDone (.ok #[event.setObjValAs! "edit_timestamp" 20])
  let dest : LipWeb.Message := {
    id := 27, senderId := 2, senderFullName := "Bob", streamId := some 8
    subject := "Q", content := "moved", lastMovedTimestamp := some 20 }
  let history (m : LipWeb.Message) := feedPage late {
    snapshotRev := 21, messages := #[m], foundAnchor := true, foundOldest := true, foundNewest := true }
  for m in [dest, { dest with lastEditTimestamp := some 21, content := "edited" }] do
    for (a, b) in [(history m, poll), (poll, history m)] do
      let done := (step (step late a).state b).state
      assertEq "late subscriber receives the destination unread in either order" (counts done) (0, 1, 1)
      assertEq "delivery keeps the destination history content" (State.feedMessages done) #[m]
  let other := { dest with subject := "R" }
  let conflict := (step (step late (history other)).state poll).state
  assertTrue "a same-second move to Q cannot claim R"
    (State.feedMessages conflict == #[other] && conflict.unreadIds.isEmpty)

  let flagsOnly (flags : Array String) := Json.mkObj [
    ("rev", toJson 20), ("type", toJson "update_message"), ("message_id", toJson 27),
    ("new_stream_id", toJson 8), ("flags", toJson flags)]
  assertEq "flags-only move marks unread" (counts (State.applyEvent empty (flagsOnly #[]))) (counts atDest)
  assertEq "flags-only move marks read" (counts (State.applyEvent fromSource (flagsOnly #["read"]))) (counts empty)

private def testMentionsFeed : IO Unit := do
  let step := Update.update ()
  let original : LipWeb.Message := {
    id := 151, senderId := 2, senderFullName := "Bob"
    streamId := some 8, subject := "Dest", flags := #["mentioned"] }
  let page : MessagesResponse := {
    messages := #[original, { original with id := 155 }]
    foundAnchor := false, foundOldest := true, foundNewest := true
  }
  let row (id : Nat) := (messageJson id 8 "edited").setObjValAs! "subject" "Dest"
  let edit (id : Nat) (flags : Array String) := Json.mkObj [
    ("rev", toJson 21), ("type", toJson "update_message"), ("message_id", toJson id), ("stream_id", toJson 8),
    ("orig_subject", toJson "Dest"), ("rendered_content", toJson "edited"), ("flags", toJson flags)]
  let delivery (id : Nat) (flags : Array String) := Json.mkObj [
    ("rev", toJson 21), ("type", toJson "message"), ("message", row id), ("flags", toJson flags)]
  let start := (step { messages := #[{ original with id := 43, flags := #[] }] } (.navigate .mentions)).state
  let mentions := (Array.range 200).map fun i => { original with id := 101 + i }
  let introduced := edit 43 #["mentioned"]
  for snapshotRev in [21, 22] do
    let bounded := feedPage start { page with snapshotRev, messages := mentions, foundOldest := false }
    for done in bothOrders start bounded (.pollDone (.ok #[introduced])) do
      assertEq "a new mention survives outside the page" done.feedMessageIds (#[43] ++ mentions.map (·.id))
      assertEq "only the mentions page sets the anchors" (done.feedHistoryAnchor, done.newestHistoryAnchor)
        (some 101, some 300)
    let removed := (edit 43 #[]).setObjValAs! "rev" 22
    for done in bothOrders start bounded (.pollDone (.ok #[introduced, removed])) do
      assertEq "a later edit removes the live mention" done.feedMessageIds (mentions.map (·.id))
  let events := #[edit 151 #[], edit 152 #["mentioned"],
    (edit 153 #["wildcard_mentioned"]).setObjValAs! "message" (row 153),
    delivery 154 #["wildcard_mentioned"], delivery 155 #[]]
  for channelMuted in [true, false] do
    let start := (step {
      channels := #[{ id := 8, name := "General", isMuted := channelMuted }]
      topicPolicies := if channelMuted then {} else Std.HashMap.ofList [((8, "dest"), 1)]
      messages := #[{ original with id := 152, flags := #[] }]
      unreadIds := #[151, 155], unreadMentionIds := #[151, 155]
    } (.navigate .mentions)).state
    let response := feedPage start page
    for inFlight in [true, false] do
      let before := if inFlight then start else (step start response).state
      let live := (step before (.pollDone (.ok events))).state
      let done := if inFlight then (step live response).state else live
      assertEq "edited and delivered mentions match the narrow" done.feedMessageIds #[152, 153, 154]
      assertEq "unread policy still mutes wildcards" done.unreadMentionIds #[152]
      assertTrue "only current mentions are visible" ((State.feedMessages done).all fun m =>
        m.content == "edited" && State.messageMatchesRoute done m)
      assertTrue "removing a mention keeps the cached edit" ((State.findMessage done 155).any (·.flags.isEmpty))
      let added := State.applyEvent done (((edit 151 #["mentioned"]).setObjValAs! "message" (row 151)).setObjValAs! "rev" 22)
      assertEq "mention restored exactly once" added.feedMessageIds #[151, 152, 153, 154]

private def testDmMentionEdits : IO Unit := do
  let dm := Json.mkObj [("id", toJson 17), ("type", toJson "private"), ("sender_id", toJson 2),
    ("display_recipient", Json.arr #[Json.mkObj [("id", toJson 1)], Json.mkObj [("id", toJson 2)]])]
  let start := State.applyEvent { selfUserId := 1, route := .mentions }
    (Json.mkObj [("rev", toJson 1), ("type", toJson "message"), ("message", dm)])
  let edit (flags : Array String) := Json.mkObj [("rev", toJson (if flags.isEmpty then 3 else 2)), ("type", toJson "update_message"),
    ("message_id", toJson 17), ("flags", toJson flags)]
  let added := State.applyEvent start ((edit #["mentioned"]).setObjValAs! "message" dm)
  assertEq "DM edit adds a visible unread mention" (added.feedMessageIds, added.unreadMentionIds) (#[17], #[17])
  for model in [added, { added with messages := #[], feedMessageIds := #[] }] do
    let removed := State.applyEvent model (edit #[])
    assertEq "DM edit removes the mention" (removed.feedMessageIds, removed.unreadMentionIds) (#[], #[])
    assertEq "DM stays unread for its participants" (removed.unreadIds, removed.unreadDmEntries) (#[17], #[("2", #[17])])

private def testMutedMentions : IO Unit := do
  let topicPref (policy : Nat) := Json.mkObj [("type", toJson "user_topic"), ("stream_id", toJson 8),
    ("topic_name", toJson "DEST"), ("visibility_policy", toJson policy)]
  let channelMute (muted : Bool) := Json.mkObj [("type", toJson "subscription"), ("op", toJson "update"),
    ("stream_id", toJson 8), ("property", toJson "is_muted"), ("value", toJson muted)]
  let registration (channelMuted : Bool) (atDest : Bool) : IO Model := do
    let entry := Json.mkObj [("stream_id", toJson (if atDest then 8 else 7)), ("topic", toJson "Dest"),
      ("unread_message_ids", toJson #[150, 151]), ("wildcard_mention_ids", toJson #[150])]
    let .ok data := JsonCodec.decodeBootstrap (Json.mkObj [
      ("subscriptions", Json.arr #[Json.mkObj [("stream_id", toJson 8), ("is_muted", toJson channelMuted)]]),
      ("user_topics", Json.arr (if channelMuted then #[] else #[topicPref 1])),
      ("unread_msgs", Json.mkObj [("streams", Json.arr #[entry]),
        ("mentions", toJson (if atDest then #[151] else #[150, 151]))])])
      | throw (IO.userError "muted registration failed")
    return State.applyBootstrap {} data ""
  for channelMuted in [true, false] do
    let before ← registration channelMuted false
    let after ← registration channelMuted true
    for kind in ["message", "update_message", "topic", "update_message_flags"] do
      let event (id : Nat) (flag : String) :=
        if kind == "update_message_flags" then
          let detail := Json.mkObj [("type", toJson "stream"), ("stream_id", toJson 8),
            ("topic", toJson "Dest"), (flag, toJson true)]
          Json.mkObj [("rev", toJson 1), ("type", toJson kind), ("flag", toJson "read"), ("op", toJson "remove"),
            ("messages", toJson #[id]), ("message_details", Json.mkObj [(toString id, detail)])]
        else
          let message := ((messageJson id 8 "moved").setObjValAs! "subject" "Dest").setObjValAs! "flags" #[flag]
          let fields := [("message", message), ("flags", toJson #[flag])]
          if kind == "message" then Json.mkObj (("rev", toJson 1) :: ("type", toJson kind) :: fields)
          else Json.mkObj <| [("rev", toJson 1), ("type", toJson "update_message"), ("message_id", toJson id)] ++ fields ++
            if kind == "topic" then [("stream_id", toJson 8), ("subject", toJson "Dest")]
            else [("stream_id", toJson 7), ("new_stream_id", toJson 8)]
      let live := State.applyEvents before #[event 150 "wildcard_mentioned", event 151 "mentioned"]
      assertEq s!"{kind} muted mention IDs match registration" live.unreadMentionIds after.unreadMentionIds
      assertEq s!"{kind} counts only the direct mention" (State.totalMentionUnreads live) 1
      for model in [live, after] do
        let unmuted := State.applyEvent model (if channelMuted then channelMute false else topicPref 0)
        assertEq "unmute restores wildcard without history" unmuted.unreadMentionIds #[150, 151]
        let muted := State.applyEvent unmuted (channelMute true)
        assertEq "muting keeps direct mention" muted.unreadMentionIds #[151]
        let followed := State.applyEvent muted (topicPref 3)
        assertEq "topic override wins over channel mute" followed.unreadMentionIds #[150, 151]
        let read := State.applyEvent followed (Json.mkObj [("rev", toJson 2), ("type", toJson "update_message_flags"),
          ("flag", toJson "read"), ("op", toJson "add"), ("messages", toJson #[150])])
        assertEq "unmute cannot revive read mentions" (State.applyEvent read (channelMute false)).unreadMentionIds #[151]

private def testTopicResponses : IO Unit := do
  let root : LipWeb.Message := { id := 1, senderId := 1, senderFullName := "Alice", streamId := some 7, content := "Standup" }
  let step := Update.update ()
  let pending := step { route := .channel 7, messages := #[root] } (.replyInThread 1)
  let [.start _ fetch] := pending.plan.directives | throw (IO.userError "no topic lookup")
  let .request (.inl _) reply := fetch.task | throw (IO.userError "no topic request")
  let valid := Json.mkObj [("name", toJson "Standup")]
  let topics := fun (xs : Array Json) => Json.mkObj [("topics", Json.arr xs)]
  let malformed := #[Json.null, Json.mkObj [], toJson "Standup", Json.mkObj [("name", toJson 1)],
    Json.mkObj [("name", toJson "")], Json.mkObj [("name", toJson "  ")]]
  for body in #[Json.mkObj [], Json.mkObj [("topics", toJson "oops")]] ++
      malformed.map (fun bad => topics #[valid, bad]) do
    let .pure response := reply (.ok { status := 200, body := body.compress.toUTF8 })
      | throw (IO.userError "missing topic result")
    let aborted := step pending.state response
    assertTrue "malformed 200 stops thread creation"
      (aborted.state.statusBanner.isSome && aborted.plan.directives.isEmpty && aborted.state.threadPanel.isNone)
  for body in [topics #[], topics #[valid]] do
    let .pure response := reply (.ok { status := 200, body := body.compress.toUTF8 })
      | throw (IO.userError "missing valid topic result")
    assertTrue "valid lookup permits move" ((step pending.state response).plan.keys.any (·.value == "start-thread-move"))

private def testBoundaryCollision : IO Unit := do
  let base := "----LipWasmBoundary47a9f3e"
  let text := s!"start\r\n--{base}--\r\n--{base}0\r\n--{base}1\r\nend"
  let bytes := text.toUTF8
  let file : Web.Forms.File := {
    name := "collision.txt", mediaType := "text/plain", size := bytes.size
    lastModified := 0, handle := some ⟨1, 1⟩
  }
  let .request (.inr (.inl (.fileRead ..))) readFile := Api.uploadSingleFile "token" file 4
    | throw (IO.userError "missing file read")
  let .request (.inl op) _ := readFile (.ok bytes) | throw (IO.userError "missing multipart upload")
  let some ct := op.request.headers.get? "content-type" | throw (IO.userError "missing content type")
  let [_, boundary] := ct.splitOn "boundary=" | throw (IO.userError "missing boundary")
  assertTrue "collision-free boundary" (boundary != base && boundary.length <= 70 && !text.contains boundary)
  let fileLimit := 16 * 1024 * 1024
  assertEq "ordinary request budget" Api.apiClient.requestByteLimit fileLimit
  assertEq "small uploads stay within the Wasm Fetch budget" op.client.requestByteLimit fileLimit
  let some body := String.fromUTF8? op.request.body | throw (IO.userError "invalid multipart encoding")
  let [headers, part] := body.splitOn "\r\n\r\n" | throw (IO.userError "missing multipart headers")
  assertTrue "opening matches header" (headers.startsWith s!"--{boundary}\r\n")
  assertEq "embedded delimiter round trip" (part.splitOn s!"\r\n--{boundary}--\r\n") [text, ""]

  let chunkSize := 512 * 1024
  let chunk := bytes ++ ByteArray.mk (Array.replicate (chunkSize - bytes.size) 0)
  let mut upload := Api.uploadSingleFile "token" { file with size := fileLimit } 4
  for offset in [0:fileLimit:chunkSize] do
    let .request (.inr (.inl (.fileRead _ start count))) next := upload
      | throw (IO.userError "missing full-size file read")
    assertEq "file read range" (start.toNat, count.toNat) (offset, chunkSize)
    upload := next (.ok chunk)
  let .request (.inl op) post := upload | throw (IO.userError "missing full-size multipart upload")
  assertEq "upload request budget matches the server" op.client.requestByteLimit (20 * 1024 * 1024)
  assertTrue "only the upload budget accepts the framed 16 MiB file" (op.request.body.size > fileLimit &&
    (op.client.prepare op.request).isOk && !(Api.apiClient.prepare op.request).isOk)
  let body := (Json.mkObj [("url", toJson "/user_uploads/1/collision.txt")]).compress.toUTF8
  let .pure (.ok link) := post (.ok { status := 200, body }) | throw (IO.userError "full-size upload failed")
  assertEq "uploaded file link" link "[collision.txt](/user_uploads/1/collision.txt)"
  let .pure (.error (.message "File exceeds the upload limit")) :=
    Api.uploadSingleFile "token" { file with size := fileLimit + 1 } 4
    | throw (IO.userError "oversized file must fail before any file read or HTTP request")

private def testPlansAndSubmissions : IO Unit := do
  let step := Update.update ()
  let dm := step { recentDms := #[{ userIds := #[2], maxMessageId := 17 }] } (.selectRail .dms)
  assertTrue "uncached DM preview plan validates" dm.plan.validate.isOk
  assertEq "one preview fetch" (dm.plan.keys.filter (·.value == "dm-previews")).length 1
  let route := ViewRoute.channel 1
  let draft := typeDraft { route } "hello"
  let sent := step draft .sendMainMessage
  let submitted : ComposerSubmission := ⟨none, route, draft.composer⟩
  assertTrue "sent once" (sent.state.composerSending && sent.plan.directives.length == 1)
  assertTrue "repeat while pending" (step sent.state .sendMainMessage).plan.directives.isEmpty
  let ack := Msg.mainMessageSent submitted (.ok 1)
  let done := (step sent.state ack).state
  assertEq "clear sent composer" (editingText done.composer) ""
  assertTrue "no duplicate after confirmation" (step done .sendMainMessage).plan.directives.isEmpty
  let edited := typeDraft sent.state "new text"
  assertEq "keep edits during pending send" (editingText (step edited ack).state.composer) "new text"
  let root : LipWeb.Message := { id := 1, streamId := some 1, senderId := 1, senderFullName := "Alice", content := "general chat" }
  let failed := step { route, messages := #[root] } (.channelTopicsForThread 1 1 (.error (.message "Topic lookup failed")))
  assertTrue "no blind move after lookup failure" failed.plan.directives.isEmpty
  assertEq "lookup failure visible" failed.state.statusBanner (some "Topic lookup failed")
  let noMove := step { route, messages := #[root] } (.threadStarted 0 1 "general chat" 1 (.error (.message "No move")))
  assertTrue "no phantom thread" (noMove.state.threadPanel.isNone && noMove.plan.directives.isEmpty)

private def testFailedDelivery : IO Unit := do
  for failed in [true, false] do
    let json := Json.mkObj [("scheduled_message_id", toJson 3), ("reminder_id", toJson 4),
      ("scheduled_delivery_timestamp", toJson 100), ("content", toJson "note"),
      ("rendered_content", toJson "<p>note</p>"), ("failed", toJson failed)]
    assertEq "scheduled status" ((JsonCodec.decodeScheduled json).map (·.failed)) (some failed)
    assertEq "reminder status" ((JsonCodec.decodeReminder json).map (·.failed)) (some failed)
    let updated := State.applyEvent { reminders := #[{ id := 4, failed := !failed }] }
      (Json.mkObj [("type", toJson "reminders"), ("op", toJson "update"), ("reminder", json)])
    assertEq "reminder live status" (updated.reminders.map (·.failed)) #[failed]

-- Inspect the actual browser operations emitted by the reducer, including cancellation.
private def releasedSlots (task : Web.Task Api.AppEffects Msg) (fuel : Nat) : IO (List UInt32) := do
  match fuel with
  | 0 => throw (IO.userError "release did not terminate")
  | n + 1 =>
    match task with
    | .pure .noop => return []
    | .request (.inr (.inl (.fileRelease handle))) next =>
      return handle.slot :: (← releasedSlots (next (.ok ())) n)
    | _ => throw (IO.userError "unexpected cleanup operation")

private def testPartialUpload : IO Unit := do
  let file (i : UInt32) : Web.Forms.File := {
    name := s!"{i}.txt", mediaType := "text/plain", size := 1, lastModified := 0, handle := some ⟨i, 1⟩
  }
  let step := Update.update ()
  let selected := step { route := .channel 1 } (.composerFilesInput (.observe {
    serial := 1, kind := .edit, snapshot := { draft := .files [file 1, file 2, file 3] }
  }))
  let changed := step selected.state (.composerFilesInput (.observe {
    serial := 2, kind := .change, snapshot := { draft := .files [file 1, file 2, file 3] }
  }))
  assertTrue "change after input does not restart or release in-flight files" changed.plan.directives.isEmpty
  let [.start _ first] := selected.plan.directives | throw (IO.userError "missing first upload")
  let .request (.inr (.inl (.fileRead h _ _))) readFile := first.task | throw (IO.userError "missing first read")
  assertEq "first file" h.slot 1
  let .request (.inl _) post := readFile (.ok "a".toUTF8) | throw (IO.userError "missing first POST")
  let body := (Json.mkObj [("url", toJson "/user_uploads/1/doc.txt")]).compress.toUTF8
  let .pure success := post (.ok { status := 200, body }) | throw (IO.userError "missing first success")
  let progress := step changed.state success
  assertTrue "upload and release plan valid" progress.plan.validate.isOk
  let [.start _ cleanup, .start _ second] := progress.plan.directives | throw (IO.userError "missing next upload")
  assertEq "release successful file" (← releasedSlots cleanup.task 4) [1]
  let .request (.inr (.inl (.fileRead h _ _))) readFile := second.task | throw (IO.userError "missing second read")
  assertEq "second file" h.slot 2
  let .request (.inl _) post := readFile (.ok "b".toUTF8) | throw (IO.userError "missing second POST")
  let .pure failure := post (.error (.network "offline")) | throw (IO.userError "missing second failure")
  let some cancelled := second.cancelled | throw (IO.userError "missing cancellation handler")
  for (msg, expected) in [(failure, "offline"), (cancelled, "Upload cancelled")] do
    let done := step progress.state msg
    assertEq "retain successful link" (editingText done.state.composer) "[1.txt](/user_uploads/1/doc.txt)"
    assertEq "batch error" done.state.composerError expected
    assertTrue "batch stopped" done.state.uploading.isEmpty
    let [.start _ rest] := done.plan.directives | throw (IO.userError "missing cleanup after failure")
    assertEq "release failed and unread handles" (← releasedSlots rest.task 4) [2, 3]

def main : IO Unit := do
  testNormalizedHistoryRoutes
  testHistory
  testQueueRecovery
  testNearHistoryLimit
  testDelayedPreviews
  testPreviewBatches
  testHistoryAnchor
  testNewerHistory
  testNearConversation
  testNearTargetChanges
  testPollAfterMove
  testDelayedSourceEvents
  testChainedMoveUnreads
  testBackgroundHistoryMoves
  testMissingAnchorOrder
  testMissingAnchorScope
  testGlobalStarOmission
  testOmittedNearCenter
  testCompleteTopicHistory
  testCompleteThreadRoot
  testOmittedDestinationHistory
  testMovedUnreadOrders
  testPendingReadsAcrossRename
  testPartialMoveBeforeRename
  testAutoReadBatches
  testUnreadRevisionOrders
  testRevisionOrders
  testReplayMembership
  testLiveSavedFetch
  testArchivedChannelFeeds
  testSavedBatches
  testSearchHighlights
  testConcurrentHistoryEdits
  testMovedAndEditedHistory
  testThreadStartedDestination
  testThreadStartedContent
  testThreadStartedOnNeighbor
  testSameChannelMoves
  testMovingPanel
  testMoveUnreads
  testMentionsFeed
  testDmMentionEdits
  testMutedMentions
  testTopicResponses
  testBoundaryCollision
  testPlansAndSubmissions
  testFailedDelivery
  testPartialUpload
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
