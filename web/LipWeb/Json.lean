import LipProto.Wire
import LipWeb.Model
import LipWeb.Util
import Lean.Data.Json

namespace LipWeb.JsonCodec

open Lean

def getStr (j : Json) (key : String) (default : String := "") : String :=
  match j.getObjValAs? String key with
  | .ok s => s
  | .error _ => default

def getOptStr (j : Json) (key : String) : Option String :=
  match j.getObjValAs? String key with
  | .ok s => some s
  | .error _ => none

def getNat (j : Json) (key : String) (default : Nat := 0) : Nat :=
  match j.getObjValAs? Nat key with
  | .ok n => n
  | .error _ =>
    match j.getObjValAs? Int key with
    | .ok i => if i >= 0 then i.toNat else default
    | .error _ =>
      match j.getObjValAs? Float key with
      | .ok f => if f >= 0 then f.toUInt64.toNat else default
      | .error _ => default

def getOptNat (j : Json) (key : String) : Option Nat :=
  match j.getObjValAs? Nat key with
  | .ok n => some n
  | .error _ => none

def getInt (j : Json) (key : String) (default : Int := 0) : Int :=
  match j.getObjValAs? Int key with
  | .ok i => i
  | .error _ => default

def getBool (j : Json) (key : String) (default : Bool := false) : Bool :=
  match j.getObjValAs? Bool key with
  | .ok b => b
  | .error _ => default

def getArr (j : Json) (key : String) : Array Json :=
  match j.getObjVal? key with
  | .ok (.arr xs) => xs
  | _ => #[]

def getNatArr (j : Json) (key : String) : Array Nat :=
  (getArr j key).filterMap fun item =>
    match fromJson? item with
    | .ok (n : Nat) => some n
    | .error _ => none

def getStrArr (j : Json) (key : String) : Array String :=
  (getArr j key).filterMap fun item =>
    match fromJson? item with
    | .ok (s : String) => some s
    | .error _ => none

def decodeUser (j : Json) : Option UserProfile :=
  match fromJson? (α := LipProto.Wire.UserWire) j with
  | .ok w =>
    if w.user_id == 0 then none
    else some {
      id := w.user_id
      email := w.email
      fullName := w.full_name
      avatarUrl := w.avatar_url
      isActive := w.is_active
      isBot := w.is_bot
      isAdmin := w.is_admin
      isOwner := w.is_owner
      role := w.role
      timezone := w.timezone
    }
  | .error _ =>
    let id := getNat j "user_id" 0
    if id == 0 then none
    else some {
      id
      email := getStr j "email"
      fullName := getStr j "full_name"
      avatarUrl := getStr j "avatar_url"
      isActive := getBool j "is_active" true
      isBot := getBool j "is_bot" false
      isAdmin := getBool j "is_admin" false
      isOwner := getBool j "is_owner" false
      role := getNat j "role" 400
      timezone := getStr j "timezone" "UTC"
    }

def decodeChannel (j : Json) (subscribed : Bool) : Option Channel :=
  let id := getNat j "stream_id" 0
  if id == 0 then none
  else
    let hasSubs := (j.getObjVal? "subscribers").isOk
    let subs := if hasSubs then Util.sortDedupNat (getNatArr j "subscribers") else #[]
    let subCount := if hasSubs then subs.size else getNat j "subscriber_count" 0
    some {
      id
      name := getStr j "name"
      description := getStr j "description"
      renderedDescription := getStr j "rendered_description"
      isPrivate := getBool j "invite_only" false
      isArchived := getBool j "is_archived" false
      color := getStr j "color" "#0c5988"
      isMuted := getBool j "is_muted" false
      pinToTop := getBool j "pin_to_top" false
      subscribers := subs
      subscribersLoaded := hasSubs
      subscriberCount := subCount
      subscribed
      firstMessageId := getOptNat j "first_message_id"
      creatorId := getOptNat j "creator_id"
      dateCreated := getNat j "date_created" 0
    }

def decodeReaction (j : Json) : Option Reaction :=
  match fromJson? (α := LipProto.Wire.ReactionWire) j with
  | .ok w =>
    if w.user_id == 0 || (w.emoji_name.isEmpty && w.emoji_code.isEmpty) then none
    else some {
      emojiName := w.emoji_name
      emojiCode := w.emoji_code
      reactionType := w.reaction_type
      userId := w.user_id
    }
  | .error _ =>
    let userId := getNat j "user_id" 0
    let emojiName := getStr j "emoji_name"
    let emojiCode := getStr j "emoji_code"
    if userId == 0 || (emojiName.isEmpty && emojiCode.isEmpty) then none
    else some {
      emojiName
      emojiCode
      reactionType := getStr j "reaction_type" "unicode_emoji"
      userId
    }

def decodeMessage (j : Json) (extraFlags : Array String := #[]) : Option Message :=
  let id := getNat j "id" 0
  if id == 0 then none
  else
    let msgType := getStr j "type" "stream"
    let (displayRecipientName, dmUserIds) :=
      match j.getObjVal? "display_recipient" with
      | .ok (.str s) => (s, #[])
      | .ok (.arr xs) =>
        let recs := xs.filterMap fun item =>
          match fromJson? (α := LipProto.Wire.DirectRecipientWire) item with
          | .ok w => if w.id == 0 then none else some w
          | .error _ =>
            let uid := getNat item "id" 0
            if uid == 0 then none
            else some { id := uid, email := getStr item "email", full_name := getStr item "full_name" }
        let ids := recs.map (·.id)
        let names := recs.filterMap fun r => if r.full_name.isEmpty then none else some r.full_name
        (String.intercalate ", " names.toList, Util.sortDedupNat ids)
      | _ => ("", #[])
    let streamId := if msgType == "stream" then getOptNat j "stream_id" else none
    let flags :=
      let fromMsg := getStrArr j "flags"
      if fromMsg.isEmpty then extraFlags else fromMsg
    let reactions := (getArr j "reactions").filterMap decodeReaction
    let subject :=
      match getOptStr j "subject" with
      | some s => s
      | none => getStr j "topic" ""
    some {
      id
      senderId := getNat j "sender_id" 0
      senderFullName := getStr j "sender_full_name"
      senderEmail := getStr j "sender_email"
      avatarUrl := getStr j "avatar_url"
      timestamp := getNat j "timestamp" 0
      msgType
      streamId
      displayRecipientName
      dmUserIds
      subject
      content := getStr j "content"
      isMeMessage := getBool j "is_me_message" false
      flags
      reactions
      lastEditTimestamp := getOptNat j "last_edit_timestamp"
      lastMovedTimestamp := getOptNat j "last_moved_timestamp"
      matchContent := getOptStr j "match_content"
      matchSubject := getOptStr j "match_subject"
    }

def decodeDraft (j : Json) : Option Draft :=
  match fromJson? (α := LipProto.Wire.DraftWire) j with
  | .ok w =>
    some {
      id := some w.id
      draftType := w.type
      to := w.to
      topic := w.topic
      content := w.content
      timestamp := w.timestamp
    }
  | .error _ =>
    some {
      id := getOptNat j "id"
      draftType := getStr j "type" "stream"
      to := getNatArr j "to"
      topic := getStr j "topic"
      content := getStr j "content"
      timestamp := getNat j "timestamp" 0
    }

def decodeScheduled (j : Json) : Option ScheduledMessage :=
  let id := getNat j "scheduled_message_id" 0
  if id == 0 then none
  else
    let msgType := getStr j "type" "stream"
    let (streamId, dmUserIds) := match j.getObjVal? "to" with
      | .ok (.num _) => (getOptNat j "to", #[])
      | .ok (.arr _) => (none, Util.sortDedupNat (getNatArr j "to"))
      | _ => (none, #[])
    some {
      id
      msgType
      streamId
      dmUserIds
      topic := getStr j "topic"
      content := getStr j "content"
      renderedContent := getStr j "rendered_content"
      scheduledDeliveryTimestamp := getNat j "scheduled_delivery_timestamp" 0
      failed := getBool j "failed"
    }

def decodeReminder (j : Json) : Option Reminder :=
  match fromJson? (α := LipProto.Wire.ReminderWire) j with
  | .ok w =>
    if w.reminder_id == 0 then none
    else some {
      id := w.reminder_id
      content := w.content
      renderedContent := w.rendered_content
      scheduledDeliveryTimestamp := w.scheduled_delivery_timestamp
      failed := getBool j "failed"
    }
  | .error _ =>
    let id := getNat j "reminder_id" 0
    if id == 0 then none
    else some {
      id
      content := getStr j "content"
      renderedContent := getStr j "rendered_content"
      scheduledDeliveryTimestamp := getNat j "scheduled_delivery_timestamp" 0
      failed := getBool j "failed"
    }

def decodePresenceMap (j : Json) (users : Array UserProfile) : Array (Nat × UserPresence) := Id.run do
  let mut out : Array (Nat × UserPresence) := #[]
  if let .ok obj := j.getObj? then
    for (key, val) in obj.toList do
      -- Key can be user_id string (slim_presence) or email (legacy)
      let uid? := key.toNat?.or ((users.find? (·.email == key)).map (·.id))
      if let some uid := uid? then
        let (status, ts) :=
          match val.getObjVal? "aggregated" with
          | .ok agg => (getStr agg "status" "offline", getNat agg "timestamp" 0)
          | _ =>
            let activeTs := getNat val "active_timestamp" 0
            let idleTs := getNat val "idle_timestamp" 0
            if activeTs >= idleTs && activeTs > 0 then ("active", activeTs)
            else if idleTs > 0 then ("idle", idleTs)
            else ("offline", 0)
        out := out.push (uid, { status, timestamp := ts })
  return out

private def addBucketIds [BEq α] [Inhabited α] (buckets : Array (α × Array Nat)) (key : α) (ids : Array Nat) :
    Array (α × Array Nat) :=
  if ids.isEmpty then buckets
  else match buckets.findIdx? (fun (k, _) => k == key) with
    | some idx =>
      let (k, cur) := buckets[idx]!
      buckets.set! idx (k, Util.sortDedupNat (cur ++ ids))
    | none =>
      buckets.push (key, Util.sortDedupNat ids)

def decodeUnreadBreakdown (selfUserId : Nat) (unreadObj : Json) :
    Array Nat × Array (Nat × Array Nat) × Array (String × Array Nat) × Array Nat := Id.run do
  let mut allIds : Array Nat := #[]
  let mut streamBuckets : Array (Nat × Array Nat) := #[]
  let mut dmBuckets : Array (String × Array Nat) := #[]
  for entry in getArr unreadObj "streams" do
    let sid := getNat entry "stream_id" 0
    let ids := getNatArr entry "unread_message_ids"
    allIds := allIds ++ ids
    if sid != 0 then
      streamBuckets := addBucketIds streamBuckets sid ids
  for entry in getArr unreadObj "pms" do
    let peer :=
      let o := getNat entry "other_user_id" 0
      if o != 0 then o else getNat entry "sender_id" 0
    let ids := getNatArr entry "unread_message_ids"
    allIds := allIds ++ ids
    if peer != 0 then
      let key := Util.dmKey #[peer]
      dmBuckets := addBucketIds dmBuckets key ids
  for entry in getArr unreadObj "huddles" do
    let rawStr := getStr entry "user_ids_string"
    let parsed := ((rawStr.splitOn ",").filterMap (fun s => (Util.trimStr s).toNat?)).toArray
    let ids := getNatArr entry "unread_message_ids"
    allIds := allIds ++ ids
    if !parsed.isEmpty then
      let others := Util.normalizeDmIds selfUserId parsed
      let key := Util.dmKey others
      dmBuckets := addBucketIds dmBuckets key ids
  let mentionIds := Util.sortDedupNat (getNatArr unreadObj "mentions")
  allIds := allIds ++ mentionIds
  return (Util.sortDedupNat allIds, streamBuckets, dmBuckets, mentionIds)

def decodeUnreadIds (unreadObj : Json) : Array Nat :=
  (decodeUnreadBreakdown 0 unreadObj).1

def decodeLinkedIdentity (j : Json) : Option LinkedIdentity :=
  match fromJson? (α := LipProto.Wire.LinkedIdentityWire) j with
  | .ok w =>
    if w.provider.isEmpty then none
    else some { provider := w.provider, issuer := w.issuer, email := w.email, linkedAt := w.linked_at }
  | .error _ =>
    let provider := getStr j "provider"
    let email := getStr j "email"
    if provider.isEmpty then none
    else some {
      provider
      issuer := getStr j "issuer"
      email
      linkedAt := getNat j "linked_at" 0
    }

def decodeOAuthGrantSummary (j : Json) : Option OAuthGrantSummary :=
  match fromJson? (α := LipProto.Wire.OAuthGrantSummaryWire) j with
  | .ok w =>
    if w.provider.isEmpty then none
    else some {
      provider := w.provider
      scopes := w.scopes
      expiresAt := w.expires_at
      updatedAt := w.updated_at
    }
  | .error _ =>
    let provider := getStr j "provider"
    if provider.isEmpty then none
    else some {
      provider
      scopes := getStrArr j "scopes"
      expiresAt := getOptNat j "expires_at"
      updatedAt := getNat j "updated_at" 0
    }

def decodeOAuthStatus (j : Json) : OAuthStatus :=
  match fromJson? (α := LipProto.Wire.OAuthStatusWire) j with
  | .ok w =>
    {
      googleEnabled := w.google_enabled
      identities := w.identities.filterMap fun i =>
        if i.provider.isEmpty then none
        else some { provider := i.provider, issuer := i.issuer, email := i.email, linkedAt := i.linked_at }
      grants := w.grants.filterMap fun g =>
        if g.provider.isEmpty then none
        else some { provider := g.provider, scopes := g.scopes, expiresAt := g.expires_at, updatedAt := g.updated_at }
    }
  | .error _ =>
    {
      googleEnabled := getBool j "google_enabled" false
      identities := (getArr j "identities").filterMap decodeLinkedIdentity
      grants := (getArr j "grants").filterMap decodeOAuthGrantSummary
    }

def decodeBootstrap (root : Json) : Except String BootstrapData := do
  let stateData := match root.getObjVal? "state_data" with
    | .ok sd => sd
    | .error _ => root
  let csrfToken := getStr root "csrf_token"
  let realmName :=
    let r := getStr root "realm_name"
    if r.isEmpty then getStr stateData "realm_name" "Lean Chat in Lean" else r
  let emptyTopicDisplayName := getStr stateData "empty_topic_display_name" defaultEmptyTopicDisplayName
  let topicKey := (Util.topicKey · emptyTopicDisplayName)
  let users := (getArr stateData "realm_users").filterMap decodeUser
  let subs := (getArr stateData "subscriptions").filterMap (decodeChannel · true)
  let unsubs := (getArr stateData "unsubscribed").filterMap (decodeChannel · false)
  let neverSubs := (getArr stateData "never_subscribed").filterMap (decodeChannel · false)
  let allStreams := (getArr stateData "streams").filterMap (decodeChannel · false)
  -- Merge channels by stream_id, prioritizing subscription entries
  let channels := Id.run do
    let mut merged : Array Channel := subs
    for c in unsubs ++ neverSubs ++ allStreams do
      if !merged.any (·.id == c.id) then
        merged := merged.push c
    return merged.qsort (fun a b => a.name.toLower < b.name.toLower)
  let userSettings := match stateData.getObjVal? "user_settings" with
    | .ok obj => obj
    | .error _ => Json.mkObj []
  let presence := match stateData.getObjVal? "presences" with
    | .ok obj => decodePresenceMap obj users
    | .error _ => #[]
  let statuses := Id.run do
    let mut out : Array (Nat × UserStatus) := #[]
    if let .ok (.obj obj) := stateData.getObjVal? "user_status" then
      for (k, v) in obj.toList do
        if let some uid := k.toNat? then
          out := out.push (uid, {
            statusText := getStr v "status_text"
            emojiName := getStr v "emoji_name"
            emojiCode := getStr v "emoji_code"
          })
    return out
  let selfUserId := getNat stateData "user_id" 0
  let recentDms := (getArr stateData "recent_private_conversations").filterMap fun item =>
    let ids := Util.normalizeDmIds selfUserId (getNatArr item "user_ids")
    let maxId := getNat item "max_message_id" 0
    if ids.isEmpty then none else some { userIds := ids, maxMessageId := maxId }
  let (unreadIds, unreadStreamEntries, unreadDmEntries, unreadMentionIds) :=
    match stateData.getObjVal? "unread_msgs" with
    | .ok obj => decodeUnreadBreakdown selfUserId obj
    | .error _ => (#[], #[], #[], #[])
  let topicPolicies := (getArr stateData "user_topics").foldl (init := ({} : Std.HashMap (Nat × String) Nat))
    fun policies entry =>
      policies.insert (getNat entry "stream_id", topicKey (getStr entry "topic_name")) (getNat entry "visibility_policy")
  let streams := getArr (stateData.getObjValD "unread_msgs") "streams"
  let unreadTopics := streams.foldl (init := ({} : Std.HashMap Nat String)) fun acc entry =>
    match getOptStr entry "topic" with
    | some topic => (getNatArr entry "unread_message_ids").foldl (fun m id => m.insert id (topicKey topic)) acc
    | none => acc
  let unreadWildcards := streams.foldl
    (init := ({} : Std.HashMap Nat (Nat × String))) fun acc entry =>
      let key := (getNat entry "stream_id", topicKey (getStr entry "topic"))
      (getNatArr entry "wildcard_mention_ids").foldl (fun m id => m.insert id key) acc
  let starredIds := Util.sortDedupNat (getNatArr stateData "starred_messages")
  let drafts := (getArr stateData "drafts").filterMap decodeDraft
  let scheduledMessages := (getArr stateData "scheduled_messages").filterMap decodeScheduled
  let reminders := (getArr stateData "reminders").filterMap decodeReminder
  let colorScheme := getNat userSettings "color_scheme" 1
  let enterSends := getBool userSettings "enter_sends" true
  let oauthStatus := match root.getObjVal? "oauth_status" with
    | .ok obj => decodeOAuthStatus obj
    | .error _ => {}
  let hasPassword := getBool root "has_password" true
  return {
    csrfToken
    realmName
    realmDescription := getStr stateData "realm_description"
    emptyTopicDisplayName
    queueId := getStr stateData "queue_id"
    snapshotRev := getNat stateData "snapshot_rev"
    lastEventId := getInt stateData "last_event_id" (-1)
    selfUserId
    selfEmail := getStr stateData "email"
    selfFullName := getStr stateData "full_name"
    selfAvatarUrl := getStr stateData "avatar_url"
    selfRole := getNat stateData "role" 400
    selfIsOwner := getBool stateData "is_owner" false
    selfIsAdmin := getBool stateData "is_admin" false || getBool stateData "is_owner" false
    hasPassword
    oauthStatus
    colorScheme
    enterSends
    users
    channels
    presence
    statuses
    recentDms
    unreadIds
    unreadStreamEntries
    unreadTopics
    unreadDmEntries
    unreadMentionIds
    unreadWildcards
    topicPolicies
    starredIds
    drafts
    scheduledMessages
    reminders
    serverTimestamp := getNat stateData "server_timestamp" 0
  }

def decodeChannelTopics (root : Json) : Except String (Array String) := do
  let .ok (.arr topics) := root.getObjVal? "topics" | throw "Invalid topic list"
  topics.mapM fun topic => do
    let .ok name := topic.getObjValAs? String "name" | throw "Invalid topic name"
    if name.trimAscii.isEmpty || name.length > 60 then throw "Invalid topic name"
    return name

def decodeMessagesResponse (root : Json) : Except String MessagesResponse := do
  if getStr root "result" == "error" then
    throw (getStr root "msg" "Failed to load messages")
  let msgs := (getArr root "messages").filterMap (decodeMessage ·)
  return {
    snapshotRev := getNat root "snapshot_rev"
    messages := msgs
    foundAnchor := getBool root "found_anchor" false
    foundOldest := getBool root "found_oldest" true
    foundNewest := getBool root "found_newest" true
    historyLimited := getBool root "history_limited" false
  }

end LipWeb.JsonCodec
