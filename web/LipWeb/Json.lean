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
        let ids := xs.filterMap fun item =>
          let uid := getNat item "id" 0
          if uid == 0 then none else some uid
        let names := xs.filterMap fun item =>
          let n := getStr item "full_name"
          if n.isEmpty then none else some n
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
    }

def decodeReminder (j : Json) : Option Reminder :=
  let id := getNat j "reminder_id" 0
  if id == 0 then none
  else some {
    id
    content := getStr j "content"
    renderedContent := getStr j "rendered_content"
    scheduledDeliveryTimestamp := getNat j "scheduled_delivery_timestamp" 0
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
      let others := Util.dmOtherIds selfUserId parsed
      let key := Util.dmKey others
      dmBuckets := addBucketIds dmBuckets key ids
  let mentionIds := Util.sortDedupNat (getNatArr unreadObj "mentions")
  allIds := allIds ++ mentionIds
  return (Util.sortDedupNat allIds, streamBuckets, dmBuckets, mentionIds)

def decodeUnreadIds (unreadObj : Json) : Array Nat :=
  (decodeUnreadBreakdown 0 unreadObj).1

def decodeLinkedIdentity (j : Json) : Option LinkedIdentity :=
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
  let provider := getStr j "provider"
  if provider.isEmpty then none
  else some {
    provider
    scopes := getStrArr j "scopes"
    expiresAt := getOptNat j "expires_at"
    updatedAt := getNat j "updated_at" 0
  }

def decodeOAuthStatus (j : Json) : OAuthStatus := {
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
    let ids := Util.sortDedupNat (getNatArr item "user_ids")
    let maxId := getNat item "max_message_id" 0
    if ids.isEmpty then none else some { userIds := ids, maxMessageId := maxId }
  let (unreadIds, unreadStreamEntries, unreadDmEntries, unreadMentionIds) :=
    match stateData.getObjVal? "unread_msgs" with
    | .ok obj => decodeUnreadBreakdown selfUserId obj
    | .error _ => (#[], #[], #[], #[])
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
    queueId := getStr stateData "queue_id"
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
    unreadDmEntries
    unreadMentionIds
    starredIds
    drafts
    scheduledMessages
    reminders
    serverTimestamp := getNat stateData "server_timestamp" 0
  }

def decodeMessagesResponse (root : Json) : Except String MessagesResponse := do
  if getStr root "result" == "error" then
    throw (getStr root "msg" "Failed to load messages")
  let msgs := (getArr root "messages").filterMap (decodeMessage ·)
  return {
    messages := msgs
    foundAnchor := getBool root "found_anchor" false
    foundOldest := getBool root "found_oldest" true
    foundNewest := getBool root "found_newest" true
  }

end LipWeb.JsonCodec
