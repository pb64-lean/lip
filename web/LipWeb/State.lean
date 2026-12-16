import LipWeb.Model
import LipWeb.Util
import LipWeb.Json
import Lean.Data.Json

namespace LipWeb.State

open Lean

def findUser (model : Model) (userId : Nat) : Option UserProfile :=
  model.users.find? (·.id == userId)

def userName (model : Model) (userId : Nat) : String :=
  (findUser model userId).map (·.fullName) |>.getD s!"User #{userId}"

def isCustomAvatarUrl (url : String) : Bool :=
  !url.isEmpty && url != "/static/images/default-avatar.png"

def userAvatarUrl (model : Model) (userId : Nat) : String :=
  match findUser model userId with
  | some u => if isCustomAvatarUrl u.avatarUrl then u.avatarUrl else ""
  | none =>
    if userId == model.selfUserId && isCustomAvatarUrl model.selfAvatarUrl then model.selfAvatarUrl
    else ""

def googleIdentity? (model : Model) : Option LinkedIdentity :=
  model.oauthStatus.identities.find? (·.provider == "google")

def googleGrant? (model : Model) : Option OAuthGrantSummary :=
  model.oauthStatus.grants.find? (·.provider == "google")

def selfRoleLabel (model : Model) : Option String :=
  match model.selfRole with
  | 100 => some "Owner"
  | 200 => some "Admin"
  | 300 => some "Moderator"
  | 600 => some "Guest"
  | _ => none

def findChannel (model : Model) (streamId : Nat) : Option Channel :=
  model.channels.find? (·.id == streamId)

def findMessage (model : Model) (msgId : Nat) : Option Message :=
  if let some m := model.messages.find? (·.id == msgId) then some m
  else if let some tp := model.threadPanel then
    tp.messages.find? (·.id == msgId)
  else none

def userPresenceStatus (model : Model) (userId : Nat) : String :=
  if userId == model.selfUserId then "active"
  else (model.presence.find? (·.1 == userId)).map (·.2.status) |>.getD "offline"

def userStatusText (model : Model) (userId : Nat) : Option UserStatus :=
  (model.statuses.find? (·.1 == userId)).map Prod.snd

def subscribedChannels (model : Model) : Array Channel :=
  (model.channels.filter (·.subscribed)).qsort fun a b =>
    if a.pinToTop != b.pinToTop then a.pinToTop
    else a.name.toLower < b.name.toLower

/-- Choose Lean Chat in Lean default channel: `#general` if subscribed, else first subscribed alphabetically. -/
def defaultRoute (model : Model) : ViewRoute :=
  let subs := subscribedChannels model
  if let some general := subs.find? (fun c => c.name.toLower == "general") then
    .channel general.id
  else if let some first := subs[0]? then
    .channel first.id
  else
    .channels "available"

def isMessageUnread (model : Model) (msgId : Nat) : Bool :=
  model.unreadIds.contains msgId

def isMessageStarred (model : Model) (msgId : Nat) : Bool :=
  model.starredIds.contains msgId

def dmLabel (model : Model) (userIds : Array Nat) : String :=
  let others := userIds.filter (· != model.selfUserId)
  let targets := if others.isEmpty then #[model.selfUserId] else others
  String.intercalate ", " (targets.toList.map (userName model))

def dmHeaderLabel (model : Model) (userIds : Array Nat) : String :=
  let others := userIds.filter (· != model.selfUserId)
  let targets := if others.isEmpty then #[model.selfUserId] else others
  match targets.toList.map (userName model) with
  | [a, b] => s!"{a} and {b}"
  | names => String.intercalate ", " names

def mergeMessages (existing incoming : Array Message) : Array Message := Id.run do
  let mut merged := existing
  for msg in incoming do
    if let some idx := merged.findIdx? (·.id == msg.id) then
      let prev := merged[idx]!
      merged := merged.set! idx {
        msg with
        rawContent := msg.rawContent.or prev.rawContent
        matchContent := msg.matchContent.or prev.matchContent
        matchSubject := msg.matchSubject.or prev.matchSubject
      }
    else
      merged := merged.push msg
  return merged.qsort (·.id < ·.id)

def feedMessages (model : Model) : Array Message :=
  let raw := model.feedMessageIds.filterMap fun id => model.messages.find? (·.id == id)
  raw.qsort (·.id < ·.id)

/-- Slack-mode thread collapsing for a single-channel view.
    Visible items are:
    - all general-chat messages (`subject == ""`)
    - the lowest-ID (root) message of each non-empty topic (case-insensitive). -/
def collapsedChannelFeed (msgs : Array Message) : Array Message := Id.run do
  let sorted := msgs.qsort (·.id < ·.id)
  let mut seenTopics : Array String := #[]
  let mut visible : Array Message := #[]
  for m in sorted do
    if m.msgType != "stream" || m.subject.isEmpty then
      visible := visible.push m
    else
      let key := m.subject.toLower
      if !seenTopics.contains key then
        seenTopics := seenTopics.push key
        visible := visible.push m
  return visible

/-- Compute thread summary for a root message in a collapsed channel view. -/
def threadSummaryFor (model : Model) (streamId : Nat) (rootMsg : Message) : Option ThreadSummary :=
  if rootMsg.msgType != "stream" || rootMsg.subject.isEmpty then none
  else
    let key := rootMsg.subject.toLower
    let replies := model.messages.filter fun m =>
      m.msgType == "stream" && m.streamId == some streamId &&
        m.subject.toLower == key && m.id > rootMsg.id
    if replies.isEmpty then none
    else Id.run do
      let sorted := replies.qsort (·.id < ·.id)
      let mut repliers : Array Nat := #[]
      let mut unreadCount : Nat := 0
      let mut lastTs : Nat := rootMsg.timestamp
      for r in sorted do
        if repliers.size < 3 && !repliers.contains r.senderId then
          repliers := repliers.push r.senderId
        if model.unreadIds.contains r.id then
          unreadCount := unreadCount + 1
        if r.timestamp > lastTs then
          lastTs := r.timestamp
      return some {
        topic := rootMsg.subject
        rootMessageId := rootMsg.id
        replyCount := sorted.size
        unreadCount
        replierIds := repliers
        lastReplyTimestamp := lastTs
      }

def visibleFeedMessages (model : Model) : Array Message :=
  let msgs := feedMessages model
  match model.route with
  | .channel _ _ => collapsedChannelFeed msgs
  | _ => msgs

def channelUnreadCount (model : Model) (streamId : Nat) : Nat :=
  let fromBuckets := (model.unreadStreamEntries.find? (·.1 == streamId)).map (·.2.size) |>.getD 0
  if fromBuckets > 0 then fromBuckets
  else (model.messages.filter fun m =>
    m.msgType == "stream" && m.streamId == some streamId && model.unreadIds.contains m.id).size

def dmUnreadCount (model : Model) (otherIds : Array Nat) : Nat :=
  let key := Util.dmKey otherIds
  let fromBuckets := (model.unreadDmEntries.find? (·.1 == key)).map (·.2.size) |>.getD 0
  if fromBuckets > 0 then fromBuckets
  else (model.messages.filter fun m =>
    m.msgType == "private" &&
      Util.dmKey (Util.dmOtherIds model.selfUserId m.dmUserIds) == key &&
      model.unreadIds.contains m.id).size

def totalDmUnreads (model : Model) : Nat :=
  let fromBuckets := model.unreadDmEntries.foldl (init := 0) fun acc (_, ids) => acc + ids.size
  if fromBuckets > 0 then fromBuckets
  else (model.messages.filter fun m =>
    m.msgType == "private" && model.unreadIds.contains m.id).size

def totalMentionUnreads (model : Model) : Nat :=
  if !model.unreadMentionIds.isEmpty then model.unreadMentionIds.size
  else (model.messages.filter fun m =>
    m.flags.contains "mentioned" && model.unreadIds.contains m.id).size

def totalAllUnreads (model : Model) : Nat :=
  let streamTotal := model.unreadStreamEntries.foldl (init := 0) fun acc (sid, ids) =>
    match findChannel model sid with
    | some ch => if ch.isMuted then acc else acc + ids.size
    | none => acc + ids.size
  streamTotal + totalDmUnreads model

def dmPreviewMessage (model : Model) (otherIds : Array Nat) : Option Message :=
  let key := Util.dmKey otherIds
  let fromCache := (model.messages.filter fun m =>
    m.msgType == "private" && Util.dmKey (Util.dmOtherIds model.selfUserId m.dmUserIds) == key)
    |>.qsort (·.id > ·.id)
  if let some latest := fromCache[0]? then some latest
  else
    let recDm := model.recentDms.find? (fun d => Util.dmKey d.userIds == key)
    recDm.bind fun d => (model.dmPreviews.find? (·.1 == d.maxMessageId)).map Prod.snd

def dmPreviewText (model : Model) (msg : Message) : String :=
  let plain := Util.collapseWhitespace (Util.stripHtml msg.content)
  let body := if plain.isEmpty then "(attachment)" else plain
  if msg.senderId == model.selfUserId then s!"You: {body}" else body

inductive NewMsgSuggestion where
  | channel (ch : Channel)
  | user (u : UserProfile)
  deriving BEq, Repr

def newMessageSuggestions (model : Model) (rawQuery : String) : Array NewMsgSuggestion := Id.run do
  let q := Util.trimStr rawQuery
  let forceChannel := q.startsWith "#"
  let forceUser := q.startsWith "@"
  let needle := if forceChannel || forceUser then (q.drop 1).toString else q
  let mut out : Array NewMsgSuggestion := #[]
  if !forceChannel then
    let activeUsers := (model.users.filter fun u =>
      u.isActive && !u.isBot && !model.newMessageRecipients.contains u.id &&
        !(needle.isEmpty && u.id == model.selfUserId))
      |>.qsort (fun a b => a.fullName.toLower < b.fullName.toLower)
    for u in activeUsers do
      if needle.isEmpty || Util.containsCI u.fullName needle || Util.containsCI u.email needle then
        out := out.push (.user u)
  if !forceUser && model.newMessageRecipients.isEmpty then
    for ch in subscribedChannels model do
      if needle.isEmpty || Util.containsCI ch.name needle || Util.containsCI ch.description needle then
        out := out.push (.channel ch)
  return out.extract 0 (min out.size 10)

def messageMatchesRoute (model : Model) (msg : Message) : Bool :=
  match model.route with
  | .channel sid _ => msg.msgType == "stream" && msg.streamId == some sid
  | .topic sid topic _ =>
    msg.msgType == "stream" && msg.streamId == some sid && msg.subject.toLower == topic.toLower
  | .dm ids =>
    msg.msgType == "private" &&
      Util.dmKey (Util.dmOtherIds model.selfUserId msg.dmUserIds) == Util.dmKey ids
  | .mentions => msg.flags.contains "mentioned"
  | .saved => model.starredIds.contains msg.id || msg.flags.contains "starred"
  | .search _ | .drafts | .channels _ | .settings => false

def currentTypingText (model : Model) (targetKey : String) : Option String :=
  let names := (model.typingUsers.filter fun t =>
    t.targetKey == targetKey && t.senderId != model.selfUserId)
    |>.map (fun t => userName model t.senderId)
  let dedup := names.foldl (init := #[]) fun acc n => if acc.contains n then acc else acc.push n
  match dedup.toList with
  | [] => none
  | [a] => some s!"{a} is typing…"
  | [a, b] => some s!"{a} and {b} are typing…"
  | a :: b :: _ => some s!"{a}, {b}, and others are typing…"

def updateRecentDms (recent : Array RecentDm) (userIds : Array Nat) (msgId : Nat) : Array RecentDm :=
  let key := Util.dmKey userIds
  let filtered := recent.filter (fun d => Util.dmKey d.userIds != key)
  let updated := filtered.push { userIds := Util.sortDedupNat userIds, maxMessageId := msgId }
  updated.qsort (·.maxMessageId > ·.maxMessageId)

def removeNat (xs : Array Nat) (val : Nat) : Array Nat :=
  xs.filter (· != val)

def addNatUnique (xs : Array Nat) (val : Nat) : Array Nat :=
  if xs.contains val then xs else xs.push val

private def bucketAdd [BEq α] [Inhabited α] (buckets : Array (α × Array Nat)) (key : α) (msgId : Nat) :
    Array (α × Array Nat) :=
  match buckets.findIdx? (fun (k, _) => k == key) with
  | some idx =>
    let (k, ids) := buckets[idx]!
    buckets.set! idx (k, addNatUnique ids msgId)
  | none =>
    buckets.push (key, #[msgId])

private def bucketRemoveMany [BEq α] (buckets : Array (α × Array Nat)) (rmIds : Array Nat) :
    Array (α × Array Nat) :=
  buckets.filterMap fun (k, ids) =>
    let kept := ids.filter (fun id => !rmIds.contains id)
    if kept.isEmpty then none else some (k, kept)

def applyBootstrap (model : Model) (b : BootstrapData) (initialHash : String) : Model :=
  let base : Model := {
    model with
    bootstrapped := true
    bootError := ""
    csrfToken := b.csrfToken
    realmName := if b.realmName.isEmpty then "Lean Chat in Lean" else b.realmName
    realmDescription := b.realmDescription
    queueId := b.queueId
    lastEventId := b.lastEventId
    selfUserId := b.selfUserId
    selfEmail := b.selfEmail
    selfFullName := b.selfFullName
    selfAvatarUrl := b.selfAvatarUrl
    selfRole := b.selfRole
    selfIsOwner := b.selfIsOwner
    selfIsAdmin := b.selfIsAdmin
    hasPassword := b.hasPassword
    oauthStatus := b.oauthStatus
    colorScheme := b.colorScheme
    enterSends := b.enterSends
    users := b.users
    channels := b.channels
    presence := b.presence
    statuses := b.statuses
    recentDms := b.recentDms
    unreadIds := b.unreadIds
    unreadStreamEntries := b.unreadStreamEntries
    unreadDmEntries := b.unreadDmEntries
    unreadMentionIds := b.unreadMentionIds
    starredIds := b.starredIds
    drafts := b.drafts
    scheduledMessages := b.scheduledMessages
    reminders := b.reminders
    serverTimestamp := b.serverTimestamp
    settingsFullName := replaceText model.settingsFullName b.selfFullName
    settingsStatusText :=
      let cur := (b.statuses.find? (·.1 == b.selfUserId)).map (·.2.statusText) |>.getD ""
      replaceText model.settingsStatusText cur
  }
  let route := (Util.parseHash initialHash).getD (defaultRoute base)
  let railTab := match route with
    | .dm _ => .dms
    | .mentions => .mentions
    | .saved => .saved
    | .drafts => .drafts
    | _ => .home
  { base with route, railTab }

/-- Apply a single Zulip live event from `GET /json/events` to the client `Model`. -/
def applyEvent (model : Model) (ev : Json) : Model :=
  let evId := JsonCodec.getInt ev "id" model.lastEventId
  let model := { model with lastEventId := max model.lastEventId evId }
  match JsonCodec.getStr ev "type" with
  | "heartbeat" => model
  | "message" =>
    let flags := JsonCodec.getStrArr ev "flags"
    match ev.getObjVal? "message" |>.toOption.bind (JsonCodec.decodeMessage · flags) with
    | none => model
    | some msg =>
      let messages := mergeMessages model.messages #[msg]
      let feedMessageIds :=
        if messageMatchesRoute model msg && !model.feedMessageIds.contains msg.id then
          model.feedMessageIds.push msg.id
        else model.feedMessageIds
      let isUnread := !(msg.flags.contains "read" || msg.senderId == model.selfUserId)
      let unreadIds :=
        if isUnread then addNatUnique model.unreadIds msg.id
        else removeNat model.unreadIds msg.id
      let unreadStreamEntries :=
        if isUnread && msg.msgType == "stream" then
          match msg.streamId with
          | some sid => bucketAdd model.unreadStreamEntries sid msg.id
          | none => model.unreadStreamEntries
        else if !isUnread then bucketRemoveMany model.unreadStreamEntries #[msg.id]
        else model.unreadStreamEntries
      let unreadDmEntries :=
        if isUnread && msg.msgType == "private" then
          let key := Util.dmKey (Util.dmOtherIds model.selfUserId msg.dmUserIds)
          bucketAdd model.unreadDmEntries key msg.id
        else if !isUnread then bucketRemoveMany model.unreadDmEntries #[msg.id]
        else model.unreadDmEntries
      let unreadMentionIds :=
        if isUnread && (msg.flags.contains "mentioned" || msg.flags.contains "wildcard_mentioned") then
          addNatUnique model.unreadMentionIds msg.id
        else if !isUnread then removeNat model.unreadMentionIds msg.id
        else model.unreadMentionIds
      let starredIds :=
        if msg.flags.contains "starred" then addNatUnique model.starredIds msg.id
        else model.starredIds
      let recentDms :=
        if msg.msgType == "private" then
          updateRecentDms model.recentDms (Util.dmOtherIds model.selfUserId msg.dmUserIds) msg.id
        else model.recentDms
      let threadPanel := model.threadPanel.map fun tp =>
        if msg.msgType == "stream" && msg.streamId == some tp.streamId &&
            msg.subject.toLower == tp.topic.toLower then
          { tp with messages := mergeMessages tp.messages #[msg] }
        else tp
      let typingUsers := model.typingUsers.filter (·.senderId != msg.senderId)
      { model with
        messages, feedMessageIds, unreadIds, unreadStreamEntries, unreadDmEntries, unreadMentionIds,
        starredIds, recentDms, threadPanel, typingUsers }
  | "update_message" =>
    let msgIds :=
      let arr := JsonCodec.getNatArr ev "message_ids"
      if arr.isEmpty then
        match JsonCodec.getOptNat ev "message_id" with
        | some id => #[id]
        | none => #[]
      else arr
    let newRendered := JsonCodec.getOptStr ev "rendered_content"
    let newRaw := JsonCodec.getOptStr ev "content"
    let newTopic := (JsonCodec.getOptStr ev "subject").or (JsonCodec.getOptStr ev "topic")
    let newStreamId := JsonCodec.getOptNat ev "new_stream_id"
    let editTs := JsonCodec.getOptNat ev "edit_timestamp"
    let updateMsg (m : Message) : Message :=
      if !msgIds.contains m.id then m
      else
        let content := newRendered.getD m.content
        let rawContent := newRaw.or m.rawContent
        let subject := newTopic.getD m.subject
        let streamId := newStreamId.or m.streamId
        let lastEditTimestamp := if newRendered.isSome || newRaw.isSome then editTs.or m.lastEditTimestamp else m.lastEditTimestamp
        let lastMovedTimestamp := if newTopic.isSome || newStreamId.isSome then editTs.or m.lastMovedTimestamp else m.lastMovedTimestamp
        { m with content, rawContent, subject, streamId, lastEditTimestamp, lastMovedTimestamp }
    let messages := model.messages.map updateMsg
    let moved := newTopic.isSome || newStreamId.isSome
    let changed := messages.filter (fun m => msgIds.contains m.id)
    let feedMessageIds := match model.route with
      | .channel .. | .topic .. =>
        if moved then
          Util.sortDedupNat (model.feedMessageIds.filter (!msgIds.contains ·) ++
            (changed.filter (messageMatchesRoute model)).map (·.id))
        else model.feedMessageIds
      | _ => model.feedMessageIds
    let threadPanel := model.threadPanel.map fun tp =>
      if !moved then { tp with messages := tp.messages.map updateMsg }
      else
        -- A single moved reply doesn't rename the thread. Never redirect an unsent draft.
        let follow := JsonCodec.getStr ev "propagate_mode" == "change_all" &&
          JsonCodec.getOptNat ev "stream_id" == some tp.streamId &&
          (JsonCodec.getStr ev "orig_subject").toLower == tp.topic.toLower &&
          !tp.messages.isEmpty && tp.messages.all (fun m => msgIds.contains m.id) &&
          (editingText tp.composer).isEmpty && !tp.sending
        let streamId := if follow then newStreamId.getD tp.streamId else tp.streamId
        let topic := if follow then newTopic.getD tp.topic else tp.topic
        let matchesThread (m : Message) := m.streamId == some streamId && m.subject.toLower == topic.toLower
        let kept := (tp.messages.map updateMsg).filter matchesThread
        let incoming := (if follow then messages else changed).filter matchesThread
        let updated := mergeMessages kept incoming
        { tp with streamId, topic, messages := updated, rootMessageId := updated[0]?.map (·.id) }
    { model with messages, feedMessageIds, threadPanel }
  | "delete_message" =>
    let msgIds :=
      let arr := JsonCodec.getNatArr ev "message_ids"
      if arr.isEmpty then
        match JsonCodec.getOptNat ev "message_id" with
        | some id => #[id]
        | none => #[]
      else arr
    let keep (m : Message) := !msgIds.contains m.id
    let messages := model.messages.filter keep
    let feedMessageIds := model.feedMessageIds.filter (fun id => !msgIds.contains id)
    let unreadIds := model.unreadIds.filter (fun id => !msgIds.contains id)
    let unreadStreamEntries := bucketRemoveMany model.unreadStreamEntries msgIds
    let unreadDmEntries := bucketRemoveMany model.unreadDmEntries msgIds
    let unreadMentionIds := model.unreadMentionIds.filter (fun id => !msgIds.contains id)
    let starredIds := model.starredIds.filter (fun id => !msgIds.contains id)
    let threadPanel := model.threadPanel.map fun tp => { tp with messages := tp.messages.filter keep }
    { model with
      messages, feedMessageIds, unreadIds, unreadStreamEntries, unreadDmEntries, unreadMentionIds,
      starredIds, threadPanel }
  | "reaction" =>
    let op := JsonCodec.getStr ev "op"
    let msgId := JsonCodec.getNat ev "message_id" 0
    match JsonCodec.decodeReaction ev with
    | none => model
    | some reaction =>
      let patch (m : Message) : Message :=
        if m.id != msgId then m
        else if op == "add" then
          if m.reactions.any (fun r => r.userId == reaction.userId && r.emojiCode == reaction.emojiCode && r.reactionType == reaction.reactionType) then m
          else { m with reactions := m.reactions.push reaction }
        else
          { m with reactions := m.reactions.filter fun r =>
            !(r.userId == reaction.userId && r.emojiCode == reaction.emojiCode && r.reactionType == reaction.reactionType) }
      { model with
        messages := model.messages.map patch
        threadPanel := model.threadPanel.map fun tp => { tp with messages := tp.messages.map patch } }
  | "update_message_flags" =>
    let op := JsonCodec.getStr ev "op"
    let flag := JsonCodec.getStr ev "flag"
    let ids := JsonCodec.getNatArr ev "messages"
    let all := JsonCodec.getBool ev "all" false
    let updateFlag (m : Message) : Message :=
      if !all && !ids.contains m.id then m
      else if op == "add" then
        if m.flags.contains flag then m else { m with flags := m.flags.push flag }
      else { m with flags := m.flags.filter (· != flag) }
    let (unreadIds, unreadStreamEntries, unreadDmEntries, unreadMentionIds) :=
      if flag == "read" then
        if all && op == "add" then (#[], #[], #[], #[])
        else if op == "add" then
          (model.unreadIds.filter (fun id => !ids.contains id),
           bucketRemoveMany model.unreadStreamEntries ids,
           bucketRemoveMany model.unreadDmEntries ids,
           model.unreadMentionIds.filter (fun id => !ids.contains id))
        else
          let uIds := ids.foldl addNatUnique model.unreadIds
          let (uS, uD, uM) := ids.foldl (init := (model.unreadStreamEntries, model.unreadDmEntries, model.unreadMentionIds))
            fun (sAcc, dAcc, mAcc) id =>
              match findMessage model id with
              | none => (sAcc, dAcc, mAcc)
              | some m =>
                let sAcc := if m.msgType == "stream" then
                  match m.streamId with | some sid => bucketAdd sAcc sid id | none => sAcc
                  else sAcc
                let dAcc := if m.msgType == "private" then
                  bucketAdd dAcc (Util.dmKey (Util.dmOtherIds model.selfUserId m.dmUserIds)) id
                  else dAcc
                let mAcc := if m.flags.contains "mentioned" || m.flags.contains "wildcard_mentioned" then
                  addNatUnique mAcc id else mAcc
                (sAcc, dAcc, mAcc)
          (uIds, uS, uD, uM)
      else (model.unreadIds, model.unreadStreamEntries, model.unreadDmEntries, model.unreadMentionIds)
    let starredIds :=
      if flag == "starred" then
        if op == "add" then ids.foldl addNatUnique model.starredIds
        else model.starredIds.filter (fun id => !ids.contains id)
      else model.starredIds
    { model with
      messages := model.messages.map updateFlag
      threadPanel := model.threadPanel.map fun tp => { tp with messages := tp.messages.map updateFlag }
      unreadIds
      unreadStreamEntries
      unreadDmEntries
      unreadMentionIds
      starredIds }
  | "typing" =>
    let op := JsonCodec.getStr ev "op"
    let senderId := match ev.getObjVal? "sender" with
      | .ok s => JsonCodec.getNat s "user_id" 0
      | _ => 0
    let msgType := JsonCodec.getStr ev "message_type" "stream"
    let targetKey :=
      if msgType == "stream" then
        let sid := JsonCodec.getNat ev "stream_id" 0
        let topic := JsonCodec.getStr ev "topic"
        s!"stream:{sid}:{topic.toLower}"
      else
        let recips := (JsonCodec.getArr ev "recipients").filterMap fun r =>
          let uid := JsonCodec.getNat r "user_id" 0
          if uid == 0 then none else some uid
        s!"dm:{Util.dmKey (Util.dmOtherIds model.selfUserId recips)}"
    let filtered := model.typingUsers.filter fun t => !(t.senderId == senderId && t.targetKey == targetKey)
    if op == "start" && senderId != 0 then
      { model with typingUsers := filtered.push { senderId, targetKey, seq := model.localSeq + 1 }, localSeq := model.localSeq + 1 }
    else
      { model with typingUsers := filtered }
  | "presence" =>
    let fromSlim := match ev.getObjVal? "presences" with
      | .ok obj => JsonCodec.decodePresenceMap obj model.users
      | _ => #[]
    let updates : Array (Nat × UserPresence) :=
      if !fromSlim.isEmpty then fromSlim
      else
        let uid := JsonCodec.getNat ev "user_id" 0
        match ev.getObjVal? "presence" with
        | .ok p =>
          let clientObj := match p.getObjVal? "aggregated" with
            | .ok agg => some agg
            | _ => (p.getObjVal? "website").toOption
          let (st, ts) := match clientObj with
            | some info => (JsonCodec.getStr info "status" "active", JsonCodec.getNat info "timestamp" 0)
            | none => ("active", JsonCodec.getNat ev "server_timestamp" 0)
          if uid != 0 then #[(uid, { status := st, timestamp := ts })] else #[]
        | _ => #[]
    let presence := updates.foldl (init := model.presence) fun acc (id, entry) =>
      (acc.filter (·.1 != id)).push (id, entry)
    { model with presence }
  | "user_status" =>
    let uid := JsonCodec.getNat ev "user_id" 0
    if uid == 0 then model
    else
      let st : UserStatus := {
        statusText := JsonCodec.getStr ev "status_text"
        emojiName := JsonCodec.getStr ev "emoji_name"
        emojiCode := JsonCodec.getStr ev "emoji_code"
      }
      { model with statuses := (model.statuses.filter (·.1 != uid)).push (uid, st) }
  | "stream" =>
    let op := JsonCodec.getStr ev "op"
    if op == "create" then
      let created := (JsonCodec.getArr ev "streams").filterMap (JsonCodec.decodeChannel · false)
      let channels := created.foldl (init := model.channels) fun acc c =>
        if acc.any (·.id == c.id) then acc else acc.push c
      { model with channels := channels.qsort (fun a b => a.name.toLower < b.name.toLower) }
    else if op == "update" then
      let sid := JsonCodec.getNat ev "stream_id" 0
      let prop := JsonCodec.getStr ev "property"
      let channels := model.channels.map fun c =>
        if c.id != sid then c
        else match prop with
          | "name" => { c with name := JsonCodec.getStr ev "value" c.name }
          | "description" =>
            { c with
              description := JsonCodec.getStr ev "value" c.description
              renderedDescription := JsonCodec.getStr ev "rendered_description" c.renderedDescription }
          | "invite_only" => { c with isPrivate := JsonCodec.getBool ev "value" c.isPrivate }
          | _ => c
      { model with channels }
    else if op == "delete" then
      let deleted := (JsonCodec.getArr ev "streams").filterMap fun s => JsonCodec.getOptNat s "stream_id"
      { model with channels := model.channels.filter (fun c => !deleted.contains c.id) }
    else model
  | "subscription" =>
    let op := JsonCodec.getStr ev "op"
    if op == "add" then
      let added := (JsonCodec.getArr ev "subscriptions").filterMap (JsonCodec.decodeChannel · true)
      let channels := added.foldl (init := model.channels) fun acc c =>
        (acc.filter (·.id != c.id)).push { c with subscribed := true }
      { model with channels := channels.qsort (fun a b => a.name.toLower < b.name.toLower) }
    else if op == "remove" then
      let removed := (JsonCodec.getArr ev "subscriptions").filterMap fun s => JsonCodec.getOptNat s "stream_id"
      let channels := model.channels.map fun c =>
        if !removed.contains c.id then c
        else
          let subs := c.subscribers.filter (· != model.selfUserId)
          let cnt := if c.subscribersLoaded then subs.size else c.subscriberCount - 1
          { c with subscribed := false, subscribers := subs, subscriberCount := cnt }
      { model with channels }
    else if op == "update" then
      let sid := JsonCodec.getNat ev "stream_id" 0
      let prop := JsonCodec.getStr ev "property"
      let channels := model.channels.map fun c =>
        if c.id != sid then c
        else match prop with
          | "is_muted" => { c with isMuted := JsonCodec.getBool ev "value" c.isMuted }
          | "pin_to_top" => { c with pinToTop := JsonCodec.getBool ev "value" c.pinToTop }
          | "color" => { c with color := JsonCodec.getStr ev "value" c.color }
          | _ => c
      { model with channels }
    else if op == "peer_add" then
      let sids := JsonCodec.getNatArr ev "stream_ids"
      let uids := JsonCodec.getNatArr ev "user_ids"
      let channels := model.channels.map fun c =>
        if !sids.contains c.id then c
        else if c.subscribersLoaded then
          let subs := Util.sortDedupNat (c.subscribers ++ uids)
          { c with subscribers := subs, subscriberCount := subs.size }
        else
          { c with subscriberCount := c.subscriberCount + uids.size }
      { model with channels }
    else if op == "peer_remove" then
      let sids := JsonCodec.getNatArr ev "stream_ids"
      let uids := JsonCodec.getNatArr ev "user_ids"
      let channels := model.channels.map fun c =>
        if !sids.contains c.id then c
        else if c.subscribersLoaded then
          let subs := c.subscribers.filter (fun u => !uids.contains u)
          { c with subscribers := subs, subscriberCount := subs.size }
        else
          { c with subscriberCount := c.subscriberCount - uids.size }
      { model with channels }
    else model
  | "realm_user" =>
    let op := JsonCodec.getStr ev "op"
    if op == "add" || op == "update" then
      match ev.getObjVal? "person" |>.toOption.bind JsonCodec.decodeUser with
      | some u =>
        let users := (model.users.filter (·.id != u.id)).push u
        let selfFullName := if u.id == model.selfUserId then u.fullName else model.selfFullName
        let selfAvatarUrl := if u.id == model.selfUserId then u.avatarUrl else model.selfAvatarUrl
        let selfRole := if u.id == model.selfUserId then u.role else model.selfRole
        let selfIsOwner := if u.id == model.selfUserId then u.isOwner else model.selfIsOwner
        let selfIsAdmin := if u.id == model.selfUserId then (u.isAdmin || u.isOwner) else model.selfIsAdmin
        { model with users, selfFullName, selfAvatarUrl, selfRole, selfIsOwner, selfIsAdmin }
      | none => model
    else model
  | "user_settings" =>
    let prop := JsonCodec.getStr ev "property"
    match prop with
    | "color_scheme" => { model with colorScheme := JsonCodec.getNat ev "value" model.colorScheme }
    | "enter_sends" => { model with enterSends := JsonCodec.getBool ev "value" model.enterSends }
    | _ => model
  | "drafts" =>
    let op := JsonCodec.getStr ev "op"
    if op == "add" then
      let added := (JsonCodec.getArr ev "drafts").filterMap JsonCodec.decodeDraft
      let drafts := added.foldl (init := model.drafts) fun acc d =>
        (acc.filter (·.id != d.id)).push d
      { model with drafts }
    else if op == "update" then
      match ev.getObjVal? "draft" |>.toOption.bind JsonCodec.decodeDraft with
      | some d => { model with drafts := (model.drafts.filter (·.id != d.id)).push d }
      | none => model
    else if op == "remove" then
      let id := JsonCodec.getOptNat ev "draft_id"
      { model with drafts := model.drafts.filter (·.id != id) }
    else model
  | "scheduled_messages" =>
    let op := JsonCodec.getStr ev "op"
    if op == "add" then
      let batch := (JsonCodec.getArr ev "scheduled_messages").filterMap JsonCodec.decodeScheduled
      let single := (ev.getObjVal? "scheduled_message" |>.toOption.bind JsonCodec.decodeScheduled).toList.toArray
      let items := if batch.isEmpty then single else batch
      let scheduledMessages := items.foldl (init := model.scheduledMessages) fun acc sm =>
        (acc.filter (·.id != sm.id)).push sm
      { model with scheduledMessages }
    else if op == "update" then
      match ev.getObjVal? "scheduled_message" |>.toOption.bind JsonCodec.decodeScheduled with
      | some sm =>
        { model with scheduledMessages := (model.scheduledMessages.filter (·.id != sm.id)).push sm }
      | none => model
    else if op == "remove" then
      let id := JsonCodec.getNat ev "scheduled_message_id" 0
      { model with scheduledMessages := model.scheduledMessages.filter (·.id != id) }
    else model
  | "reminders" =>
    let op := JsonCodec.getStr ev "op"
    if op == "add" then
      let added := (JsonCodec.getArr ev "reminders").filterMap JsonCodec.decodeReminder
      let reminders := added.foldl (init := model.reminders) fun acc r =>
        (acc.filter (·.id != r.id)).push r
      { model with reminders }
    else if op == "remove" then
      let id := JsonCodec.getNat ev "reminder_id" 0
      { model with reminders := model.reminders.filter (·.id != id) }
    else model
  | _ => model

def applyEvents (model : Model) (events : Array Json) : Model :=
  events.foldl applyEvent model

end LipWeb.State
