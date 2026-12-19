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

def isArchivedChannel (model : Model) (msg : Message) : Bool :=
  msg.streamId.any fun sid =>
    match model.archivedChannels[sid]? with
    | some archived => archived
    | none => (findChannel model sid).any (·.isArchived)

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

-- A delivery can still belong to a source that has already lost the cached row.
def isUnreadFor (model : Model) (m : Message) : Bool :=
  if !model.unreadIds.contains m.id then false
  else if let some (sid, _) := model.unreadStreamEntries.find? (·.2.contains m.id) then
    m.streamId == some sid && model.unreadTopics[m.id]?.all (· == model.topicKey m.subject)
  else if let some (key, _) := model.unreadDmEntries.find? (·.2.contains m.id) then
    m.msgType == "private" && key == Util.dmKey (Util.normalizeDmIds model.selfUserId m.dmUserIds)
  else true

def isMessageUnread (model : Model) (msgId : Nat) : Bool :=
  match findMessage model msgId with
  | some m => isUnreadFor model m
  | none => model.unreadIds.contains msgId

def isReadSuppressed (model : Model) (id : Nat) : Bool :=
  model.suppressedReadIds.contains id || model.threadPanel.any (·.suppressedReadIds.contains id)

private def mapSuppressedReads (model : Model) (f : Array Nat → Array Nat) : Model :=
  { model with
    suppressedReadIds := f model.suppressedReadIds
    threadPanel := model.threadPanel.map fun tp => { tp with suppressedReadIds := f tp.suppressedReadIds } }

def suppressReads (model : Model) (ids : Array Nat) : Model :=
  if ids.isEmpty then model else mapSuppressedReads model fun prior => Util.sortDedupNat (prior ++ ids)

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

def conversation (model : Model) (msg : Message) : Option Conversation :=
  match msg.msgType with
  | "stream" => msg.streamId.map (.topic · (model.topicKey msg.subject))
  | "private" => some (.dm (Util.sortDedupNat (msg.dmUserIds.push msg.senderId)))
  | _ => none

def mergeMessages (model : Model) (existing incoming : Array Message) : Array Message := Id.run do
  let mut merged := existing
  for msg in incoming do
    if let some idx := merged.findIdx? (·.id == msg.id) then
      let prev := merged[idx]!
      -- Only raw text can be reused independently of the search query.
      let same := msg.content == prev.content && conversation model msg == conversation model prev
      merged := merged.set! idx <| if !same then msg else { msg with rawContent := msg.rawContent.or prev.rawContent }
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
def collapsedChannelFeed (model : Model) (msgs : Array Message) : Array Message := Id.run do
  let sorted := msgs.qsort (·.id < ·.id)
  let mut seenTopics : Array String := #[]
  let mut visible : Array Message := #[]
  for m in sorted do
    let key := model.topicKey m.subject
    if m.msgType != "stream" || key.isEmpty then
      visible := visible.push m
    else
      if !seenTopics.contains key then
        seenTopics := seenTopics.push key
        visible := visible.push m
  return visible

/-- Compute thread summary for a root message in a collapsed channel view. -/
def threadSummaryFor (model : Model) (streamId : Nat) (rootMsg : Message) : Option ThreadSummary :=
  let key := model.topicKey rootMsg.subject
  if rootMsg.msgType != "stream" || key.isEmpty then none
  else
    let replies := model.messages.filter fun m =>
      m.msgType == "stream" && m.streamId == some streamId &&
        model.topicKey m.subject == key && m.id > rootMsg.id
    if replies.isEmpty then none
    else Id.run do
      let sorted := replies.qsort (·.id < ·.id)
      let mut repliers : Array Nat := #[]
      let mut unreadCount : Nat := 0
      let mut lastTs : Nat := rootMsg.timestamp
      for r in sorted do
        if repliers.size < 3 && !repliers.contains r.senderId then
          repliers := repliers.push r.senderId
        if isUnreadFor model r then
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
  | .channel _ anchor =>
    let collapsed := collapsedChannelFeed model msgs
    match anchor.bind (fun id => msgs.find? (·.id == id)) with
    | some target => mergeMessages model collapsed #[target]
    | none => collapsed
  | _ => msgs

def channelUnreadCount (model : Model) (streamId : Nat) : Nat :=
  let fromBuckets := (model.unreadStreamEntries.find? (·.1 == streamId)).map (·.2.size) |>.getD 0
  if fromBuckets > 0 then fromBuckets
  else (model.messages.filter fun m =>
    m.msgType == "stream" && m.streamId == some streamId && isUnreadFor model m).size

def dmUnreadCount (model : Model) (otherIds : Array Nat) : Nat :=
  let key := Util.dmKey otherIds
  let fromBuckets := (model.unreadDmEntries.find? (·.1 == key)).map (·.2.size) |>.getD 0
  if fromBuckets > 0 then fromBuckets
  else (model.messages.filter fun m =>
    m.msgType == "private" &&
      Util.dmKey (Util.normalizeDmIds model.selfUserId m.dmUserIds) == key &&
      isUnreadFor model m).size

def totalDmUnreads (model : Model) : Nat :=
  let fromBuckets := model.unreadDmEntries.foldl (init := 0) fun acc (_, ids) => acc + ids.size
  if fromBuckets > 0 then fromBuckets
  else (model.messages.filter fun m =>
    m.msgType == "private" && isUnreadFor model m).size

def totalMentionUnreads (model : Model) : Nat :=
  if !model.unreadMentionIds.isEmpty then model.unreadMentionIds.size
  else (model.messages.filter fun m =>
    m.flags.contains "mentioned" && isUnreadFor model m).size

def totalAllUnreads (model : Model) : Nat :=
  let streamTotal := model.unreadStreamEntries.foldl (init := 0) fun acc (sid, ids) =>
    match findChannel model sid with
    | some ch => if ch.isMuted then acc else acc + ids.size
    | none => acc + ids.size
  streamTotal + totalDmUnreads model

def dmPreviewMessage (model : Model) (otherIds : Array Nat) : Option Message :=
  let key := Util.dmKey otherIds
  let fromCache := (model.messages.filter fun m =>
    m.msgType == "private" && Util.dmKey (Util.normalizeDmIds model.selfUserId m.dmUserIds) == key)
    |>.qsort (·.id > ·.id)
  fromCache[0]?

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

-- A rejected page invalidates ownership even if the target is still cached.
def nearConversation (model : Model) (id : Nat) : Option Conversation :=
  if model.route == .near id then model.nearConversation.or model.nearPreview else none

private def matchesNear (model : Model) (id : Nat) (msg : Message) : Bool :=
  (nearConversation model id).any fun current => conversation model msg == some current

private def inScope (model : Model) (scope : ViewRoute) (owner : Option Conversation) : Bool :=
  match scope, owner with
  | .near _, _ => true
  | .channel sid _, some (.topic stream _) => stream == sid
  | .topic sid topic _, some (.topic stream name) => stream == sid && name == model.topicKey topic
  | .dm ids, some (.dm users) =>
    Util.normalizeDmIds model.selfUserId users == Util.normalizeDmIds model.selfUserId ids
  | _, _ => false

def messageMatchesRoute (model : Model) (msg : Message) : Bool :=
  match model.route with
  | .channel .. | .topic .. | .dm _ => inScope model model.route (conversation model msg)
  | .mentions => !isArchivedChannel model msg &&
      (msg.flags.contains "mentioned" || msg.flags.contains "wildcard_mentioned")
  -- A star can patch an older row in its own conversation. A later full
  -- row can already reflect another move since the star was issued.
  | .saved => !isArchivedChannel model msg && model.starredIds.contains msg.id && msg.flags.contains "starred" &&
      (model.messageRev.getD msg.id 0 >= model.starredRev.getD msg.id 0 ||
        model.liveStars[msg.id]?.any fun req => model.starredRev[msg.id]? == some req.requiredRev &&
          req.requiredConv.all (some · == conversation model msg))
  | .near id => msg.id == id || matchesNear model id msg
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

def updateRecentDms (model : Model) (msg : Message) : Model :=
  if msg.msgType != "private" || msg.dmUserIds.isEmpty then model else
  let userIds := Util.normalizeDmIds model.selfUserId msg.dmUserIds
  if model.recentDms.any (fun d => d.userIds == userIds && d.maxMessageId >= msg.id) then model else
  let others := model.recentDms.filter (·.userIds != userIds)
  let updated := others.push { userIds, maxMessageId := msg.id }
  { model with recentDms := updated.qsort (·.maxMessageId > ·.maxMessageId) }

def removeNat (xs : Array Nat) (val : Nat) : Array Nat :=
  xs.filter (· != val)

def addNatUnique (xs : Array Nat) (val : Nat) : Array Nat :=
  if xs.contains val then xs else xs.push val

def unavailableAnchorError := "The linked message is unavailable."

private def matchesScope (scope : AbsenceScope) (owner : Option Conversation) : Bool :=
  match scope, owner with
  | .global, _ | .direct, some (.dm _) => true
  | .stream sid topic, some (.topic stream name) => sid.all (· == stream) && topic.all (· == name)
  | _, _ => false

-- A new server's first snapshot is at revision zero.
private def newerRev (model : Model) (id rev : Nat) : Bool :=
  model.messageRev[id]?.all (· < rev)

private def notDeletedBy (model : Model) (id rev : Nat) : Bool :=
  model.deletedRev[id]?.all (· < rev)

-- A source deletion at the same revision still allows a row at its destination.
private def deletedFor (model : Model) (id rev : Nat) (owner : Option Conversation) : Bool :=
  model.deletedRev[id]?.any (rev < ·) ||
    (model.deletedScopes.getD id #[]).any fun (scope, atRev) =>
      rev < atRev || (rev == atRev && matchesScope scope owner)

private def omittedRev (model : Model) (id : Nat) (owner : Option Conversation) (rev : Nat) : Option Nat := Id.run do
  let mut latest := none
  for (scope, atRev) in model.absentRev.getD id #[] do
    if rev <= atRev && matchesScope scope owner then latest := max latest (some atRev)
  if let some (.topic sid key) := owner then
    for (atRev, presentIds) in model.completeTopicSnapshots.getD (sid, key) #[] do
      if rev <= atRev && !presentIds.contains id then latest := max latest (some atRev)
  return latest

private def absent (model : Model) (id : Nat) (owner : Option Conversation) (rev : Nat) : Bool :=
  rev < model.queueSnapshotRev || model.deletedRev[id]?.any (rev < ·) ||
    (omittedRev model id owner rev).isSome

-- A topic omission can be a move, so it cannot rule out a star elsewhere.
def starInvalidated (model : Model) (id rev : Nat) : Bool :=
  rev < model.queueSnapshotRev || !notDeletedBy model id rev ||
    (model.absentRev.getD id #[]).any (fun (s, r) => s == .global && rev <= r) ||
    (!model.starredIds.contains id && model.starredRev[id]?.any (rev <= ·))

-- Only a strictly newer body can confirm a move since the star event.
private def matchesStar (model : Model) (req : PendingStar) (owner : Option Conversation) (rev : Nat) : Bool :=
  !starInvalidated model req.id req.requiredRev &&
    (rev > req.requiredRev || (rev == req.requiredRev && req.requiredConv.all (some · == owner)))

def satisfiesStar (model : Model) (req : PendingStar) (m : Message) : Bool :=
  m.flags.contains "starred" && matchesStar model req (conversation model m) (model.messageRev.getD req.id 0)

private def clearHighlights (m : Message) : Message :=
  { m with matchContent := none, matchSubject := none }

def resetFeed (model : Model) (route : ViewRoute) (nearPreview : Option Conversation := none) : Model :=
  let model := if route == model.route then model else
    { model with
      messages := model.messages.map clearHighlights
      threadPanel := model.threadPanel.map fun tp => { tp with messages := tp.messages.map clearHighlights } }
  let outsideAnchor := route.anchor?.bind fun id => do
    let row ← findMessage model id
    guard (!inScope model route (conversation model row))
    return (row, model.messageRev.getD id 0)
  { model with
    route, historyRequestGen := model.historyRequestGen + 1
    feedLoad := if route.hasFeed then .initial else .idle
    feedMessageIds := #[], archiveEvictedFeedIds := {}, outsideAnchor
    feedSnapshotRev := 0, olderSnapshots := [], newerSnapshots := []
    savedGen := model.savedGen + 1, savedInFlight := false, pendingStars := #[], savedChanges := #[]
    savedBatchLimit := messageIdBatchSize, omittedLiveStars := {}
    nearConversation := none, nearPreview, feedChanges := #[], feedError := ""
    feedHandledReadIds := if route == model.route then model.feedHandledReadIds else #[]
    feedHistoryAnchor := none, newestHistoryAnchor := none
    feedFoundOldest := true, feedFoundNewest := true }

private def bucketRemoveMany [BEq α] (buckets : Array (α × Array Nat)) (rmIds : Array Nat) :
    Array (α × Array Nat) :=
  buckets.filterMap fun (k, ids) =>
    let kept := ids.filter (fun id => !rmIds.contains id)
    if kept.isEmpty then none else some (k, kept)

-- Losing the source delivery during a move does not confirm a read.
private def removeUnreadEntries (model : Model) (ids : Array Nat) : Model :=
  { model with
    unreadIds := model.unreadIds.filter (!ids.contains ·)
    unreadStreamEntries := bucketRemoveMany model.unreadStreamEntries ids
    unreadTopics := ids.foldl (·.erase ·) model.unreadTopics
    unreadDmEntries := bucketRemoveMany model.unreadDmEntries ids
    unreadMentionIds := model.unreadMentionIds.filter (!ids.contains ·)
    unreadWildcards := ids.foldl (·.erase ·) model.unreadWildcards }

private def unreadInScope (model : Model) (id : Nat) (scope : AbsenceScope) : Bool :=
  match scope with
  | .global => true
  | .direct => model.unreadDmEntries.any (·.2.contains id)
  | .stream sid topic => model.unreadStreamEntries.any fun (stream, ids) =>
    ids.contains id && sid.all (· == stream) && topic.all (fun t => model.unreadTopics[id]?.all (· == t))

private def setStar (model : Model) (id rev : Nat) (star : Bool) : Model :=
  if rev < model.starredRev.getD id model.queueSnapshotRev then model else
  { model with
    starredRev := model.starredRev.insert id rev
    liveStars := if star then model.liveStars else model.liveStars.erase id
    omittedLiveStars := if star then model.omittedLiveStars else model.omittedLiveStars.erase id
    starredIds := if star then addNatUnique model.starredIds id else removeNat model.starredIds id }

-- Follow a live star across a move without promoting a star already covered by the page.
private def trackLiveStar (model : Model) (req : PendingStar) (owner : Option Conversation) (rev : Nat) : Model :=
  let covered := max model.feedSnapshotRev (model.feedRevAt req.id)
  let requiredRev :=
    if model.feedLoad != .initial && req.requiredConv != owner && req.requiredRev > covered then
      max req.requiredRev rev
    else req.requiredRev
  { model with
    liveStars := model.liveStars.insert req.id ⟨req.id, requiredRev, owner⟩
    omittedLiveStars := model.omittedLiveStars.erase req.id }

def confirmSavedStars (model : Model) (messages : Array Message) (rev : Nat) : Model := Id.run do
  let mut next := model
  for m in messages do
    if !m.flags.contains "starred" || starInvalidated model m.id rev then continue
    let owner := conversation model m
    let some req := model.pendingStars.find? (fun req => req.id == m.id && matchesStar model req owner rev) | continue
    let cachedRev := model.messageRev.getD m.id 0
    if let some cached := (findMessage model m.id).filter (fun c => cachedRev > rev && c.flags.contains "starred") then
      next := trackLiveStar next req (conversation model cached) cachedRev
    else if !absent model m.id owner rev then
      next := trackLiveStar next req owner rev
    else if !next.liveStars.contains req.id then
      -- A scoped omission hides this body, but a later move can still confirm the star.
      next := { next with omittedLiveStars := next.omittedLiveStars.insert req.id req }
  return next

private def clearOmittedStar (model : Model) (id rev bodyRev : Nat) (scope : AbsenceScope) : Model :=
  let otherLive := model.liveStars[id]?.any fun p =>
    max p.requiredRev (model.messageRev.getD id 0) > bodyRev &&
      p.requiredConv.any (fun owner => !matchesScope scope (some owner))
  if model.starredRev.getD id 0 > rev || otherLive then model else
  let omittedLiveStars := if scope == .global then model.omittedLiveStars.erase id
    else if let some p := model.liveStars[id]? then model.omittedLiveStars.insert id p
    else model.omittedLiveStars
  { model with
    starredIds := removeNat model.starredIds id
    starredRev := if model.starredIds.contains id then model.starredRev.erase id else model.starredRev
    liveStars := model.liveStars.erase id, omittedLiveStars }

private def evictMessage (model : Model) (id : Nat) (deleted : Bool) : Model :=
  { model with
    messages := model.messages.filter (·.id != id), feedMessageIds := removeNat model.feedMessageIds id
    archiveEvictedFeedIds := model.archiveEvictedFeedIds.erase id
    provisionalContentIds := removeNat model.provisionalContentIds id
    threadPanel := model.threadPanel.map fun tp =>
      let messages := tp.messages.filter (·.id != id)
      { tp with
        messages
        rootMessageId := if tp.rootMessageId == some id then messages[0]?.map (·.id) else tp.rootMessageId
        prunedMovedIds := if !deleted && messages.size < tp.messages.size then
          addNatUnique tp.prunedMovedIds id else tp.prunedMovedIds } }

def panelRowRevs (model : Model) (rows : Array Message) : Std.HashMap Nat Nat :=
  rows.foldl (init := {}) fun revs row =>
    match model.messageRev[row.id]? with
    | some rev => revs.insert row.id rev
    | none => revs

-- The panel can learn about a return even after the cache has moved on.
private def recordPanelReturn (model : Model) (id rev : Nat) (owner : Option Conversation)
    (caching : Bool := false) : Model := Id.run do
  let some tp := model.threadPanel | return model
  if owner != some (.topic tp.streamId (model.topicKey tp.topic)) ||
      rev < model.queueSnapshotRev || deletedFor model id rev owner then return model
  let panelReturnRev := tp.panelReturnRev.insert id (max rev (tp.panelReturnRev.getD id 0))
  let prunedMovedIds :=
    if !caching && tp.panelLeftRev[id]?.all (· < rev) && !tp.messages.any (·.id == id) then
      addNatUnique tp.prunedMovedIds id
    else tp.prunedMovedIds
  return { model with threadPanel := some { tp with panelReturnRev, prunedMovedIds } }

-- An omitted or evicted body can still have a confirmed owner.
private def recordAbsentEvidence (model : Model) (id rev : Nat) (owner : Option Conversation)
    (unstarred : Bool := false) : Model :=
  let model := recordPanelReturn model id rev owner
  if rev < model.queueSnapshotRev || !newerRev model id rev || deletedFor model id rev owner then model else
  let hadRow := (findMessage model id).isSome
  let model := evictMessage model id false
  let model := if hadRow && model.route == .near id && model.feedError != unavailableAnchorError then
      resetFeed model model.route else model
  -- A delayed row identifies which registration metadata the omission covered.
  let model := if let some atRev := omittedRev model id owner rev then
      let global := (model.absentRev.getD id #[]).contains (.global, atRev)
      let scope := if global then AbsenceScope.global else match owner with
        | some (.topic sid key) => AbsenceScope.stream (some sid) (some key)
        | some (.dm _) => .direct
        | none => .global
      let model := if model.unreadRev.getD id 0 <= atRev && unreadInScope model id scope then
          removeUnreadEntries model #[id] else model
      -- A full row still confirms an unstar when the topic omission arrived first.
      let model := if unstarred && !global then setStar model id rev false else model
      clearOmittedStar model id atRev rev scope
    else model
  { model with
    messageRev := model.messageRev.insert id rev
    lastConversation := match owner with
      | some c => model.lastConversation.insert id c
      | none => model.lastConversation
    outsideAnchor := model.outsideAnchor.filter fun (row, r) => row.id != id || r >= rev }

private def withHighlights (m source : Message) : Message :=
  { m with
    matchContent := if m.content == source.content then source.matchContent else none
    matchSubject := if m.subject == source.subject then source.matchSubject else none }

/-- Full rows from every source join the same cache. A page is merged in one
batch so the cache only needs to be sorted once. -/
private def cacheRows (model : Model) (rows : Array Message) (revision : Nat → Nat)
    (full : Bool := true) : Model := Id.run do
  let mut next := model
  let mut accepted := #[]
  for m in rows do
    let rev := revision m.id
    let prev := model.messageRev.getD m.id 0
    let owner := conversation model m
    if absent model m.id owner rev then
      next := recordAbsentEvidence next m.id rev owner (unstarred := full && !m.flags.contains "starred")
      continue
    if model.feedLoad == .initial && model.route.anchor? == some m.id && !inScope model model.route owner &&
        next.outsideAnchor.all (·.2 < rev) then
      next := { next with outsideAnchor := some (m, rev) }
    let confirms := full && model.provisionalContentIds.contains m.id
    let cached := findMessage model m.id
    let keepBody := rev < prev || (rev == prev && !confirms && cached.isSome)
    next := recordPanelReturn next m.id rev owner (caching := !keepBody)
    if keepBody then continue
    if confirms then next := { next with provisionalContentIds := removeNat next.provisionalContentIds m.id }
    let starred := m.flags.contains "starred"
    if starred then
      let pending := if full then next.pendingStars.find? (fun req =>
        req.id == m.id && matchesStar next req owner rev) else none
      if let some req := pending then
        next := trackLiveStar next req owner rev
        let pendingStars := next.pendingStars.filter (·.id != m.id)
        next := { next with
          pendingStars
          savedBatchLimit := if pendingStars.isEmpty then messageIdBatchSize else next.savedBatchLimit }
      else if let some req := next.liveStars[m.id]?.or (if full then next.omittedLiveStars[m.id]? else none) then
        if !starInvalidated next m.id rev then
          if matchesStar next req owner rev then
            next := trackLiveStar next req owner rev
          else if rev == req.requiredRev then
            -- The event may already be live. A conflicting owner cannot display it.
            next := { next with
              liveStars := next.liveStars.erase m.id
              omittedLiveStars := next.omittedLiveStars.insert m.id req }
    next := setStar next m.id rev starred
    -- A partial edit can explicitly clear a highlight even before new HTML arrives.
    let m := if full && m.matchContent.isNone && m.matchSubject.isNone then
        (cached.map (withHighlights m)).getD m
      else m
    -- A newer scoped star can be waiting for its body in another
    -- conversation. Never transfer that star to an older, unrelated row.
    let flags := if next.starredIds.contains m.id then m.flags else m.flags.filter (· != "starred")
    accepted := accepted.push { m with flags }
    next := { next with
      messageRev := next.messageRev.insert m.id rev
      lastConversation := next.lastConversation.alter m.id (fun _ => owner)
      -- Keep the scoped cutoffs for delayed history even after accepting a destination.
      deletedRev := next.deletedRev.erase m.id }
  if accepted.isEmpty then return next
  return { next with messages := mergeMessages next next.messages accepted }

-- Only server rows advance these bounds. A completed end is unbounded.
def inFeedWindow (model : Model) (id : Nat) : Bool :=
  model.feedLoad != .initial && model.route.hasFeed &&
    (match model.route with | .near _ => model.nearConversation.isSome | _ => true) &&
    (if model.feedHistoryAnchor.isNone && model.newestHistoryAnchor.isNone then
       model.feedFoundOldest || model.feedFoundNewest
     else
       (model.feedFoundOldest || model.feedHistoryAnchor.any (· <= id)) &&
       (model.feedFoundNewest || model.newestHistoryAnchor.any (id <= ·)))

def reconcileFeed (model : Model) (ids : Array Nat) : Model × Array Message :=
  match model.route with
  | .search _ | .drafts | .channels _ | .settings => (model, #[])
  | _ =>
    let rows := ids.filterMap fun id => do
      guard (model.route != .saved || inFeedWindow model id || model.hasLiveStar id)
      (findMessage model id).filter (messageMatchesRoute model)
    let kept := model.feedMessageIds.filter (!ids.contains ·)
    let feedMessageIds := Util.sortDedupNat (kept ++ rows.map (·.id))
    let restored := model.feedError == unavailableAnchorError && model.route.anchor?.any feedMessageIds.contains
    ({ model with feedMessageIds, feedError := if restored then "" else model.feedError }, rows)

private def reconcileThread (model : Model) (ids : Array Nat) : Model :=
  { model with threadPanel := model.threadPanel.map fun tp =>
    let owner := Conversation.topic tp.streamId (model.topicKey tp.topic)
    let affected := ids.filterMap fun id => model.messages.find? (·.id == id)
    let (incoming, elsewhere) := affected.partition fun m => conversation model m == some owner
    let movedOut (id : Nat) := elsewhere.any (·.id == id)
    let (kept, pruned) := tp.messages.partition fun m => !movedOut m.id
    if incoming.isEmpty && pruned.isEmpty && !tp.rootMessageId.any movedOut then tp else
    let messages := mergeMessages model kept incoming
    let prunedMovedIds := pruned.foldl (init := tp.prunedMovedIds) fun ids m => addNatUnique ids m.id
    { tp with messages, rootMessageId := messages[0]?.map (·.id), prunedMovedIds, emptyAtRev := none } }

private def clearUnreads (model : Model) (ids : Array Nat) : Model :=
  if ids.isEmpty then model else
  mapSuppressedReads (removeUnreadEntries model ids) fun prior => prior.filter (!ids.contains ·)

-- Public, undelivered history is always flagged read. Only a delivered
-- row can confirm a read in its own conversation.
private def confirmsRead (m : Message) : Bool :=
  m.flags.contains "read" && !m.flags.contains "historical"

/-- A deletion also rules out earlier versions in other conversations. At
the same commit a move can already be readable at its destination. A narrow
omission, by contrast, only says something about that narrow. -/
private def recordAbsence (model : Model) (id rev : Nat) (scope : AbsenceScope) (deleted : Bool) : Model :=
  let record (revs : Std.HashMap Nat (Array (AbsenceScope × Nat))) :=
    let prior := revs.getD id #[]
    let latest := max rev (((prior.find? (·.1 == scope)).map Prod.snd).getD 0)
    revs.insert id ((prior.filter (·.1 != scope)).push (scope, latest))
  let next := { model with
    absentRev := record model.absentRev
    deletedScopes := if deleted then record model.deletedScopes else model.deletedScopes }
  -- A miss may already have evicted the body and left evidence for a rename.
  let next := if !deleted then next else
    { next with threadPanel := next.threadPanel.map fun tp =>
      let panel := Conversation.topic tp.streamId (next.topicKey tp.topic)
      if tp.panelReturnRev[id]?.all (fun r => deletedFor next id r (some panel)) then
        { tp with prunedMovedIds := removeNat tp.prunedMovedIds id }
      else tp }
  -- The cached row and the unread delivery may belong to different topics.
  -- Keep the absence scoped so a delivery elsewhere can still arrive.
  let cachedRev := model.messageRev.getD id 0
  let owner := (findMessage model id).bind (conversation model)
  let removedSource := deleted && owner.isSome && !matchesScope scope owner
  let next := if (removedSource || model.unreadRev.getD id 0 <= rev) && unreadInScope model id scope then
      removeUnreadEntries next #[id] else next
  let superseded := deleted && cachedRev < rev && match scope, owner with
    | .stream .., some (.topic ..) => true
    | _, _ => false
  if cachedRev > rev || (!superseded && owner.isSome && !matchesScope scope owner) then
    reconcileThread next #[id]
  else
    let next := evictMessage next id deleted
    if deleted then
      let deletedRev := next.deletedRev.insert id (max rev (next.deletedRev.getD id rev))
      setStar { next with deletedRev } id rev false
    else
      let next := if owner.isSome || scope == .global then clearOmittedStar next id rev cachedRev scope else next
      match next.outsideAnchor with
      | some (row, r) =>
        if row.id == id && cachedRev <= r && !absent next id (conversation next row) r then
          cacheRows next #[row] (fun _ => r)
        else { next with outsideAnchor := none }
      | none => next

def recordGlobalAbsence (model : Model) (id rev : Nat) : Model :=
  recordAbsence model id rev .global false

def recordMissingAnchor (model : Model) (id rev : Nat) : Model :=
  let scope := match model.route with
    | .channel sid _ => AbsenceScope.stream (some sid) none
    | .topic sid topic _ => .stream (some sid) (some (model.topicKey topic))
    | _ => .global
  recordAbsence model id rev scope false

private def bucketAdd [BEq α] [Inhabited α] (buckets : Array (α × Array Nat)) (key : α) (msgId : Nat) :
    Array (α × Array Nat) :=
  match buckets.findIdx? (fun (k, _) => k == key) with
  | some idx =>
    let (k, ids) := buckets[idx]!
    buckets.set! idx (k, addNatUnique ids msgId)
  | none =>
    buckets.push (key, #[msgId])

private def reloadThread (tp : ThreadPanelState) : ThreadPanelState :=
  { tp with
    historyRequestGen := tp.historyRequestGen + 1
    loading := true, loadingEarlier := false, loadingRoot := false
    prunedMovedIds := #[], panelLeftRev := {}, panelReturnRev := {}
    emptyAtRev := none, pendingRenameHops := #[]
    historyChanges := #[], historyAnchor := none
    foundOldest := false, error := "" }

/-- Missed moves, edits and deletions invalidate both histories and DM previews.
Keep the thread destination and its unsent composer across the reload. -/
def replaceQueue (model : Model) (queueId : String) (snapshotRev : Nat := 0) : Model :=
  let next := resetFeed model model.route
  { next with
    queueId, queueEpoch := model.queueEpoch + 1, dmPreviewChanges := none
    messages := #[], queueSnapshotRev := snapshotRev, outsideAnchor := none
    feedHandledReadIds := #[], suppressedReadIds := #[]
    messageRev := {}, lastConversation := {}, provisionalContentIds := #[]
    deletedRev := {}, deletedScopes := {}, absentRev := {}, completeTopicSnapshots := {}
    unreadRev := {}, allReadRev := snapshotRev, starredRev := {}, starredIds := #[], liveStars := {}
    threadPanel := model.threadPanel.map fun tp =>
      { reloadThread tp with messages := #[], rootMessageId := none, handledReadIds := #[], suppressedReadIds := #[] } }

def installRegistration (model : Model) (b : BootstrapData) : Model :=
  { replaceQueue model b.queueId b.snapshotRev with
    emptyTopicDisplayName := b.emptyTopicDisplayName
    lastEventId := b.lastEventId
    users := b.users
    channels := b.channels
    archivedChannels := .ofArray (b.channels.map fun c => (c.id, c.isArchived))
    channelArchiveRev := .ofArray (b.channels.map (·.id, b.snapshotRev))
    presence := b.presence
    statuses := b.statuses
    recentDms := b.recentDms
    unreadRev := .ofArray (b.unreadIds.map (·, b.snapshotRev))
    unreadIds := b.unreadIds
    unreadStreamEntries := b.unreadStreamEntries
    unreadTopics := b.unreadTopics
    unreadDmEntries := b.unreadDmEntries
    unreadMentionIds := b.unreadMentionIds
    unreadWildcards := b.unreadWildcards
    topicPolicies := b.topicPolicies
    starredIds := b.starredIds
    savedInFlight := false
    drafts := b.drafts
    scheduledMessages := b.scheduledMessages
    reminders := b.reminders }

def applyBootstrap (model : Model) (b : BootstrapData) (initialHash : String) : Model :=
  let base : Model := {
    installRegistration model b with
    bootstrapped := true
    bootError := ""
    csrfToken := b.csrfToken
    realmName := if b.realmName.isEmpty then "Lean Chat in Lean" else b.realmName
    realmDescription := b.realmDescription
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
    serverTimestamp := b.serverTimestamp
    settingsFullName := replaceText model.settingsFullName b.selfFullName
    settingsStatusText :=
      let cur := (b.statuses.find? (·.1 == b.selfUserId)).map (·.2.statusText) |>.getD ""
      replaceText model.settingsStatusText cur
  }
  let route := (Util.parseHash initialHash base.selfUserId).getD (defaultRoute base)
  let railTab := match route with
    | .dm _ => .dms
    | .mentions => .mentions
    | .saved => .saved
    | .drafts => .drafts
    | _ => .home
  { base with route, railTab, feedLoad := if route.hasFeed then .initial else .idle }

private def topicMuted (model : Model) (key : Nat × String) : Bool :=
  let policy := model.topicPolicies.getD key 0
  policy == 1 || (policy == 0 && (findChannel model key.1).any (·.isMuted))

private def refreshWildcardMentions (model : Model) : Model :=
  let direct := model.unreadMentionIds.filter (!model.unreadWildcards.contains ·)
  let visible := model.unreadWildcards.toArray.filterMap fun (id, key) =>
    if topicMuted model key then none else some id
  { model with unreadMentionIds := (direct ++ visible).qsort (· < ·) }

/-- A delivery can be a move after a subscription change. Replace the old
unread location even when the source message was never cached. -/
private def setUnreadLocation (model : Model) (id : Nat)
    (streamId : Option Nat) (topic : String) (dmUsers : Array Nat) : Model :=
  let streams := bucketRemoveMany model.unreadStreamEntries #[id]
  let dms := bucketRemoveMany model.unreadDmEntries #[id]
  { model with
    unreadIds := addNatUnique model.unreadIds id
    unreadTopics := if streamId.isSome then model.unreadTopics.insert id (model.topicKey topic)
      else model.unreadTopics.erase id
    unreadStreamEntries := match streamId with
      | some sid => bucketAdd streams sid id
      | none => streams
    unreadDmEntries := if streamId.isSome then dms
      -- A flags-only edit of an uncached DM has no participant list.
      else if dmUsers.isEmpty then model.unreadDmEntries
      else bucketAdd dms (Util.dmKey (Util.normalizeDmIds model.selfUserId dmUsers)) id }

private def applyDeliveryFlags (model : Model) (id : Nat) (flags : Array String)
    (streamId : Option Nat) (topic : String) (dmUsers : Array Nat := #[]) : Model :=
  if flags.contains "historical" then removeUnreadEntries model #[id] else
  if flags.contains "read" then clearUnreads model #[id] else
  let direct := flags.contains "mentioned"
  let wildcard := streamId.filter (fun _ => !direct && flags.contains "wildcard_mentioned")
    |>.map (·, model.topicKey topic)
  let mentioned := direct || wildcard.any (!topicMuted model ·)
  { setUnreadLocation model id streamId topic dmUsers with
    unreadWildcards := match wildcard with
      | some key => model.unreadWildcards.insert id key
      | none => model.unreadWildcards.erase id
    unreadMentionIds := if mentioned then addNatUnique model.unreadMentionIds id
      else removeNat model.unreadMentionIds id }

private def flagOwner (model : Model) (entry : Json) : Option Conversation :=
  match JsonCodec.getStr entry "type" with
  | "stream" => (JsonCodec.getOptNat entry "stream_id").map fun sid =>
      .topic sid (model.topicKey (JsonCodec.getStr entry "topic"))
  | "private" => some (.dm (Util.sortDedupNat (JsonCodec.getNatArr entry "user_ids")))
  | _ => none

private def eventMessageIds (ev : Json) : Array Nat :=
  let ids := JsonCodec.getNatArr ev "message_ids"
  if ids.isEmpty then (JsonCodec.getOptNat ev "message_id").toArray else ids

def canOpenThreadAt (model : Model) (id sid : Nat) (topic : String) (rev : Nat) : Bool :=
  !model.isEmptyTopic topic && notDeletedBy model id rev &&
    newerRev model id rev && !absent model id (some (.topic sid (model.topicKey topic))) rev

def startThread (model : Model) (id fallbackStreamId : Nat) (topic : String) (rev : Nat)
    (ackStreamId : Option Nat) : Model := Id.run do
  if !newerRev model id rev then return model
  let some root := findMessage model id |
    -- The PATCH confirms ownership even if the source deletion evicted the body.
    let some streamId := ackStreamId | return model
    return recordAbsentEvidence model id rev (some (.topic streamId (model.topicKey topic)))
  if root.msgType != "stream" then return model
  let streamId := ackStreamId.getD (root.streamId.getD fallbackStreamId)
  let moved := { root with subject := topic, streamId := some streamId }
  let target := conversation model moved
  if absent model id target rev then return recordAbsentEvidence model id rev target
  -- The PATCH confirms the destination. A full row at the same revision
  -- still owns the content, even when an intervening edit is delayed.
  let next := { model with
    provisionalContentIds := addNatUnique model.provisionalContentIds id
    messages := mergeMessages model model.messages #[moved], messageRev := model.messageRev.insert id rev
    lastConversation := model.lastConversation.insert id (.topic streamId (model.topicKey topic)) }
  if !model.feedMessageIds.contains id then return next
  return (reconcileFeed next #[id]).1

private def eventRev (ev : Json) : Nat := JsonCodec.getNat ev "rev"

private def isMove (ev : Json) : Bool :=
  JsonCodec.getStr ev "type" == "update_message" && ((JsonCodec.getOptNat ev "new_stream_id").isSome ||
    (JsonCodec.getOptStr ev "subject").isSome || (JsonCodec.getOptStr ev "topic").isSome)

private def eligibleForFeed (model : Model) (deliveryOrMove : Bool) (id rev : Nat) : Bool :=
  rev > model.feedRevAt id &&
    (if model.route == .saved then inFeedWindow model id || model.hasLiveStar id else
      deliveryOrMove || model.route == .mentions || model.route.anchor? == some id)

-- Saved membership outside a page comes only from a live star.
def liveFeedIds (model : Model) (ev : Json) : Array Nat :=
  if model.route == .saved then #[] else
  let (ids, deliveryOrMove) := match JsonCodec.getStr ev "type" with
    | "message" => ((JsonCodec.getOptNat (ev.getObjValD "message") "id").toArray, true)
    | "update_message" => (eventMessageIds ev, isMove ev)
    | _ => (#[], false)
  let rev := eventRev ev
  ids.filter (eligibleForFeed model deliveryOrMove · rev)

private def pruneRenameHops (tp : ThreadPanelState) (matchesSource : RenameHop → Bool)
    (ids : Array Nat) : ThreadPanelState :=
  { tp with pendingRenameHops := tp.pendingRenameHops.filterMap fun hop =>
      if !matchesSource hop then some hop else
      let messageIds := hop.messageIds.filter (!ids.contains ·)
      if messageIds.isEmpty then none else some { hop with messageIds } }

private def followThread (model : Model) (ev : Json) (sameCommit : Array Nat) : Model := Id.run do
  let some tp := model.threadPanel | return model
  let some sid := JsonCodec.getOptNat ev "stream_id" | return model
  let orig := JsonCodec.getStr ev "orig_subject"
  let source := Conversation.topic sid (model.topicKey orig)
  let streamId := JsonCodec.getNat ev "new_stream_id" sid
  let topic := JsonCodec.getStr ev "subject" (JsonCodec.getStr ev "topic" orig)
  let destination := Conversation.topic streamId (model.topicKey topic)
  let rev := eventRev ev
  let fromSource (hop : RenameHop) := hop.conversation == source && hop.rev <= rev
  let ids := eventMessageIds ev
  let panel := Conversation.topic tp.streamId (model.topicKey tp.topic)
  let direct := source == panel
  let newerOwner (id : Nat) : Option Conversation := do
    guard (model.messageRev.getD id 0 > rev)
    ((findMessage model id).bind (conversation model)).or model.lastConversation[id]?
  if JsonCodec.getStr ev "propagate_mode" != "change_all" then
    if destination == source then return model
    let tp := if !direct then tp else { tp with
      panelLeftRev := ids.foldl (fun m id => m.insert id (max rev (m.getD id 0))) tp.panelLeftRev
      prunedMovedIds := tp.prunedMovedIds.filter fun id =>
        !ids.contains id || newerOwner id == some panel || tp.panelReturnRev[id]?.any (rev < ·) }
    return { model with threadPanel := some (pruneRenameHops tp fromSource ids) }
  let affected := Util.sortDedupNat (ids ++ JsonCodec.getNatArr ev "affected_message_ids" ++ sameCommit)
  -- Only the first hop needs evidence from the panel. Later hops must
  -- carry at least one of the same messages through the source.
  if direct && !(tp.loading || !tp.messages.isEmpty || tp.prunedMovedIds.any affected.contains ||
      tp.emptyAtRev.any (rev <= ·)) then return model
  let hopIds :=
    if !direct then
      Util.sortDedupNat ((tp.pendingRenameHops.filter fromSource).flatMap (·.messageIds.filter affected.contains))
    else if affected.isEmpty then tp.prunedMovedIds ++ tp.messages.map (·.id)
    else affected
  if hopIds.isEmpty then return model
  let tp := if direct then tp else pruneRenameHops tp fromSource hopIds
  if tp.sending || !(editingText tp.composer).isEmpty then return { model with threadPanel := some tp }
  let newer := hopIds.filterMap newerOwner
  -- A return to the original panel vetoes the rename. Otherwise wait for
  -- another whole-thread rename to confirm the location seen in history.
  if newer.any (· != destination) then
    if newer.contains panel then return { model with threadPanel := some tp }
    let (same, rest) := tp.pendingRenameHops.partition fun h => h.conversation == destination && h.rev == rev
    let messageIds := Util.sortDedupNat (hopIds ++ same.flatMap (·.messageIds))
    let pendingRenameHops := rest.push { conversation := destination, rev, messageIds }
    return { model with threadPanel := some { tp with pendingRenameHops } }
  let messages := model.messages.filter (fun m => conversation model m == some destination)
  let tp := if destination != panel then
      { reloadThread tp with panelReturnRev := panelRowRevs model messages }
    else { tp with pendingRenameHops := #[] }
  return { model with threadPanel := some { tp with streamId, topic, messages, rootMessageId := messages[0]?.map (·.id) } }

private def applyMessage (model : Model) (ev : Json) (delivery : Bool) : Model := Id.run do
  let rev := eventRev ev
  let flags := (ev.getObjValAs? (Array String) "flags").toOption
  let snapshot := (ev.getObjVal? "message").toOption.bind (JsonCodec.decodeMessage · (flags.getD #[]))
  let ids := if delivery then (snapshot.map (·.id)).toArray else eventMessageIds ev
  let src := JsonCodec.getOptNat ev "stream_id"
  let orig := JsonCodec.getOptStr ev "orig_subject"
  let dest := JsonCodec.getOptNat ev "new_stream_id"
  let topic := (JsonCodec.getOptStr ev "subject").or (JsonCodec.getOptStr ev "topic")
  let moved := dest.isSome || topic.isSome
  let edit (m : Message) :=
    let html := JsonCodec.getOptStr ev "rendered_content"
    let raw := JsonCodec.getOptStr ev "content"
    let edited := html.isSome || raw.isSome
    let ts := JsonCodec.getOptNat ev "edit_timestamp"
    { m with
      content := html.getD m.content, rawContent := raw.or m.rawContent, flags := flags.getD m.flags
      streamId := dest.or m.streamId, subject := topic.getD m.subject
      matchContent := if edited then none else m.matchContent
      matchSubject := if topic.isSome then none else m.matchSubject
      lastEditTimestamp := if edited then ts.or m.lastEditTimestamp else m.lastEditTimestamp
      lastMovedTimestamp := if moved then ts.or m.lastMovedTimestamp else m.lastMovedTimestamp }
  let mut next := model
  for id in ids do
    let cached := findMessage model id
    let row := snapshot.filter (·.id == id)
    let sourceMatches := cached.all fun m => src.all (some · == m.streamId) &&
      orig.all (fun name => model.topicKey m.subject == model.topicKey name)
    let incoming := row.or (if moved || sourceMatches then cached.map edit else none)
    let sid := dest.or src |>.or ((row.or cached).bind (·.streamId))
    let subject := topic.or orig |>.or ((row.or cached).map (·.subject)) |>.getD ""
    let owner := (sid.map (Conversation.topic · (model.topicKey subject))).or
      ((row.or cached).bind (conversation model))
    let pending := orig.any (fun t => model.unreadTopics[id]? == some (model.topicKey t)) &&
      model.unreadStreamEntries.any (fun (stream, bucket) => src == some stream && bucket.contains id)
    let newerUnread := rev > max model.allReadRev (model.unreadRev.getD id 0)
    if absent next id owner rev then
      if moved || delivery then next := recordAbsentEvidence next id rev owner
      -- The delivery left its source even if a later snapshot has already
      -- ruled it out at the destination.
      if delivery && newerUnread && model.unreadIds.contains id then
        if let some m := row.filter (!isUnreadFor model ·) then
          next := applyDeliveryFlags next id m.flags sid subject m.dmUserIds
          next := { next with unreadRev := next.unreadRev.insert id rev }
      else if moved && pending && newerUnread then
        next := { removeUnreadEntries next #[id] with unreadRev := next.unreadRev.insert id rev }
      continue
    let current := rev >= model.messageRev.getD id 0
    if (moved || delivery) && (!current || incoming.isNone) then
      next := recordPanelReturn next id rev owner
    if let some m := incoming then
      if delivery then next := updateRecentDms next m
      if current then
        next := cacheRows next #[m] (fun _ => rev) row.isSome
        if delivery then next := { next with typingUsers := next.typingUsers.filter (·.senderId != m.senderId) }
    -- A GET can supply the body before the delivery. Only the queue and
    -- registration establish unread ownership. A stale intermediate move
    -- must still refer to the pending source or the cached destination.
    let atDestination := cached.any fun m => conversation model m == owner
    let advance := newerUnread && (!moved || current || atDestination || pending)
    let eventFlags := (row.map (·.flags)).or flags
    if let some fs := eventFlags then
      if advance then
        let deliveryFlags := if !current && atDestination && cached.any confirmsRead then #["read"] else fs
        next := { next with unreadRev := next.unreadRev.insert id rev }
        next := applyDeliveryFlags next id deliveryFlags sid subject (((row.or cached).map (·.dmUserIds)).getD #[])
      if current then
        next := setStar next id rev (fs.contains "starred")
        if model.messageRev[id]? == some rev && atDestination then
          next := { next with messages := next.messages.map fun m =>
            if m.id == id then { m with flags := fs } else m }
    else if advance && moved && next.unreadIds.contains id && sid.isSome then
      next := { setUnreadLocation next id sid subject #[] with unreadRev := next.unreadRev.insert id rev }
    if model.route == .near id && current then
      let target := (findMessage next id).bind (conversation next)
      let center := if delivery || moved then nearConversation model id else model.nearConversation
      if center.isNone || center != target then next := resetFeed next model.route target
  next := reconcileThread next ids
  if next.historyRequestGen != model.historyRequestGen then return next
  let affected := ids.filter fun id =>
    let latest := if inFeedWindow model id then max rev (next.messageRev.getD id 0) else rev
    model.feedMessageIds.contains id || eligibleForFeed next (delivery || moved) id latest
  return (reconcileFeed next affected).1

private def applyDeletion (model : Model) (ev : Json) : Model := Id.run do
  let rev := eventRev ev
  let sid := JsonCodec.getOptNat ev "stream_id"
  let topic := (JsonCodec.getOptStr ev "topic").map model.topicKey
  let scope := match JsonCodec.getStr ev "message_type" with
    | "private" => AbsenceScope.direct
    | "stream" => .stream sid topic
    | _ => if sid.isSome then .stream sid topic else .global
  let ids := eventMessageIds ev
  let threadPanel := model.threadPanel.map fun tp =>
    pruneRenameHops tp (fun h => h.rev <= rev && matchesScope scope (some h.conversation)) ids
  let mut next := { model with threadPanel }
  for id in ids do
    let hadRow := (findMessage next id).isSome
    next := recordAbsence next id rev scope true
    let gone := (findMessage next id).isNone
    if gone then
      next := { next with recentDms := next.recentDms.map fun dm =>
        if dm.maxMessageId == id then { dm with maxMessageId := 0 } else dm }
    else if inFeedWindow next id && next.messageRev.getD id 0 > next.feedRevAt id then
      next := (reconcileFeed next #[id]).1
    if next.route == .near id && next.feedError != unavailableAnchorError &&
        ((hadRow && gone) ||
          ((nearConversation next id).all (fun owner => matchesScope scope (some owner)) &&
            (gone || (nearConversation next id).isNone))) then
      next := resetFeed next next.route
  return next

private def updateChannelArchives (model : Model) (rev : Nat) (updates : Array (Nat × Bool))
    (deleted : Bool := false) : Model :=
  let current := Std.HashMap.ofArray (updates.filter fun (sid, _) => rev >= model.channelArchiveRev.getD sid 0)
  if current.isEmpty then model else
  let channels := model.channels.filterMap fun c =>
    match current[c.id]? with
    | none => some c
    | some archived => if deleted then none else some { c with isArchived := archived }
  let next := { model with
    channels
    archivedChannels := model.archivedChannels.insertMany current
    channelArchiveRev := current.fold (init := model.channelArchiveRev) fun revs sid _ => revs.insert sid rev }
  if model.route != .saved && model.route != .mentions then next else Id.run do
    let visible := Std.HashSet.ofArray model.feedMessageIds
    let mut evicted := model.archiveEvictedFeedIds
    let mut affected := #[]
    for m in model.messages do
      let some sid := m.streamId | continue
      let some archived := current[sid]? | continue
      let pageRev := model.feedRevAt m.id
      if archived then
        if !visible.contains m.id then continue
        evicted := evicted.insert m.id pageRev
      else
        -- Only a newer page covering this ID can supersede its prior membership.
        let restore := evicted[m.id]?.any (pageRev <= ·)
        evicted := evicted.erase m.id
        let newer := model.messageRev.getD m.id 0 > pageRev && inFeedWindow model m.id
        if !(visible.contains m.id || restore || model.hasLiveStar m.id || newer) then continue
      affected := affected.push m.id
    return (reconcileFeed { next with archiveEvictedFeedIds := evicted } affected).1

private def addChannels (model : Model) (rev : Nat) (added : Array Channel) : Model :=
  let model := updateChannelArchives model rev (added.map fun c => (c.id, c.isArchived))
  let channels := added.foldl (init := model.channels) fun acc c =>
    let c := { c with isArchived := model.archivedChannels.getD c.id c.isArchived }
    match acc.findIdx? (·.id == c.id) with
    | none => acc.push c
    | some i => if c.subscribed then acc.set! i c else acc
  { model with channels := channels.qsort (fun a b => a.name.toLower < b.name.toLower) }

private def reduceEvent (model : Model) (ev : Json) : Model :=
  let rev := eventRev ev
  match JsonCodec.getStr ev "type" with
  | "message" => applyMessage model ev true
  | "update_message" => applyMessage model ev false
  | "delete_message" => applyDeletion model ev
  | "reaction" =>
    let op := JsonCodec.getStr ev "op"
    let msgId := JsonCodec.getNat ev "message_id" 0
    if rev <= model.messageRev.getD msgId 0 then model else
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
    let targets := JsonCodec.getNatArr ev "messages"
    let all := JsonCodec.getBool ev "all" false
    let details := ev.getObjValD "message_details"
    let detail (id : Nat) := details.getObjValD (toString id)
    let inScope (m : Message) := (flagOwner model (detail m.id)).all (fun src => conversation model m == some src)
    let (model, ids) := if flag != "read" then (model, targets) else
      let prior (id : Nat) := max model.allReadRev (model.unreadRev.getD id 0)
      if op == "add" then
        -- A local mark can precede its unread delivery in the queue.
        let targets := if all then
            model.unreadIds ++ model.suppressedReadIds ++ (model.threadPanel.map (·.suppressedReadIds)).getD #[]
          else targets
        (model, targets.filter fun id => rev >= prior id)
      else
        -- An explicit unread follows the message even if history ruled out its old topic.
        let ids := targets.filter fun id => rev > prior id
        let model := suppressReads model (ids.filter fun id => notDeletedBy model id rev)
        (model, ids.filter fun id => !absent model id (flagOwner model (detail id)) rev)
    let currentStar (id : Nat) := rev >= model.starredRev.getD id 0
    let (present, omitted) := if flag != "starred" then (ids, #[]) else ids.partition fun id =>
      !absent model id (flagOwner model (detail id)) rev
    let ids := if flag != "starred" then ids
      else if op == "remove" then ids.filter currentStar
      else present.filter fun id =>
        let bodyRev := model.messageRev.getD id 0
        currentStar id && (rev > bodyRev || (rev == bodyRev && (findMessage model id).all inScope))
    let updateFlag (m : Message) : Message :=
      if (!all && !ids.contains m.id) || !inScope m || rev < model.messageRev.getD m.id 0 then m
      else if op == "add" then
        if m.flags.contains flag then m else { m with flags := m.flags.push flag }
      else { m with flags := m.flags.filter (· != flag) }
    let model := if flag != "read" then model else
      let model := { model with
        unreadRev := ids.foldl (fun revs id => revs.insert id rev) model.unreadRev
        allReadRev := if all && op == "add" then max model.allReadRev rev else model.allReadRev }
      if op == "add" then clearUnreads model ids
      else ids.foldl (init := model) fun acc id =>
        let entry := detail id
        match flagOwner model entry, (findMessage model id).filter inScope with
        | _, some m =>
          let flags := m.flags.filter (fun f => f != "read" && f != "historical")
          applyDeliveryFlags acc id flags m.streamId m.subject m.dmUserIds
        | some source, none =>
          let flags := #["mentioned", "wildcard_mentioned"].filter fun name => JsonCodec.getBool entry name false
          match source with
          | .topic sid _ => applyDeliveryFlags acc id flags (some sid) (JsonCodec.getStr entry "topic")
          | .dm users => applyDeliveryFlags acc id flags none "" users
        | none, none => { acc with unreadIds := addNatUnique acc.unreadIds id }
    let model := if flag != "starred" then model else
      ids.foldl (fun m id => setStar m id rev (op == "add")) model
    -- Flags establish neither body nor conversation freshness.
    let next := { model with
      messages := model.messages.map updateFlag
      threadPanel := model.threadPanel.map fun tp => { tp with messages := tp.messages.map updateFlag } }
    if flag != "starred" then next else
    if op != "add" then (if next.route == .saved then (reconcileFeed next ids).1 else next) else
    -- A newer GET may already have applied the star. Keep the event's
    -- revision for page membership even after its ID request completes.
    let affected := present.filter next.starredIds.contains
    let request (id : Nat) : PendingStar := ⟨id, rev, flagOwner model (detail id)⟩
    let liveStars := affected.foldl (init := next.liveStars) fun stars id =>
      let req := request id
      let conflict := next.messageRev.getD id 0 == rev && (findMessage next id).any fun m =>
        !matchesStar next req (conversation next m) rev
      if stars[id]?.any (·.requiredRev >= rev) || conflict then stars else stars.insert id req
    -- A complete source history can omit a star already confirmed at its destination.
    let destinations := omitted.filterMap fun id => do
      guard (!starInvalidated next id rev && next.starredIds.contains id && next.messageRev.getD id 0 >= rev)
      (findMessage next id).filter (·.flags.contains "starred")
    let next := destinations.foldl (init := { next with liveStars }) fun acc m =>
      if acc.liveStars[m.id]?.any (·.requiredRev >= rev) then acc
      else trackLiveStar acc (request m.id) (conversation acc m) (acc.messageRev.getD m.id 0)
    if next.route != .saved then next else
    let affected := affected ++ destinations.map (·.id)
    let revalidate := targets.filter fun id =>
      currentStar id && !starInvalidated next id rev &&
        ((findMessage next id).isNone || rev >= model.messageRev.getD id 0)
    let pendingStars := revalidate.foldl (init := next.pendingStars) fun pending id =>
      let req := request id
      match pending.findIdx? (·.id == id) with
      | some idx => pending.set! idx req
      | none =>
        if (findMessage next id).any (satisfiesStar next req) then pending
        else pending.push req
    let next := { next with pendingStars }
    (reconcileFeed next (affected.filter fun id =>
      next.feedMessageIds.contains id || eligibleForFeed next false id rev)).1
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
        s!"stream:{sid}:{model.topicKey topic}"
      else
        let recips := (JsonCodec.getArr ev "recipients").filterMap fun r =>
          let uid := JsonCodec.getNat r "user_id" 0
          if uid == 0 then none else some uid
        s!"dm:{Util.dmKey (Util.normalizeDmIds model.selfUserId recips)}"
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
      addChannels model rev created
    else if op == "update" then
      let sid := JsonCodec.getNat ev "stream_id" 0
      let prop := JsonCodec.getStr ev "property"
      if prop == "is_archived" then
        match ev.getObjValAs? Bool "value" with
        | .ok archived => updateChannelArchives model rev #[(sid, archived)]
        | .error _ => model
      else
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
      let streams := (JsonCodec.getArr ev "streams").filterMap fun s => JsonCodec.getOptNat s "stream_id"
      let deleted := Util.sortDedupNat (streams ++ JsonCodec.getNatArr ev "stream_ids" ++
        (JsonCodec.getOptNat ev "stream_id").toArray)
      updateChannelArchives model rev (deleted.map (·, true)) (deleted := true)
    else model
  | "user_topic" =>
    let key := (JsonCodec.getNat ev "stream_id", model.topicKey (JsonCodec.getStr ev "topic_name"))
    let policy := JsonCodec.getNat ev "visibility_policy"
    let topicPolicies := if policy == 0 then model.topicPolicies.erase key else model.topicPolicies.insert key policy
    refreshWildcardMentions { model with topicPolicies }
  | "subscription" =>
    let op := JsonCodec.getStr ev "op"
    if op == "add" then
      let added := (JsonCodec.getArr ev "subscriptions").filterMap (JsonCodec.decodeChannel · true)
      refreshWildcardMentions (addChannels model rev added)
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
      if prop == "is_muted" then refreshWildcardMentions { model with channels } else { model with channels }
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
    else if op == "update" then
      match (ev.getObjVal? "reminder").toOption.bind JsonCodec.decodeReminder with
      | some r => { model with reminders := (model.reminders.filter (·.id != r.id)).push r }
      | none => model
    else if op == "remove" then
      let id := JsonCodec.getNat ev "reminder_id" 0
      { model with reminders := model.reminders.filter (·.id != id) }
    else model
  | _ => model

/-- Keep only changes that overlap an outstanding history read. Replaying them
on a private copy of the page leaves the live cursor and unread counts alone. -/
def applyEvent (model : Model) (ev : Json) (sameCommit : Array Nat := #[]) : Model :=
  if (ev.getObjValAs? Int "id").toOption.any (· <= model.lastEventId) then model
  else
    let next := { model with lastEventId := JsonCodec.getInt ev "id" model.lastEventId }
    let kind := JsonCodec.getStr ev "type"
    let mutation := ["message", "update_message", "delete_message", "reaction", "update_message_flags"].contains kind
    -- An explicit deletion at zero rules out rows from the initial snapshot.
    let initialDeletion := model.queueSnapshotRev == 0 && kind == "delete_message" &&
      JsonCodec.getOptNat ev "rev" == some 0
    if mutation && eventRev ev <= model.queueSnapshotRev && !initialDeletion then next else
    let next := reduceEvent next ev
    let next := if next.threadPanel.isSome && isMove ev then followThread next ev sameCommit else next
    if !mutation then next else { next with
      feedChanges := if model.feedLoading && model.historyRequestGen == next.historyRequestGen then
          model.feedChanges.push ev else #[]
      dmPreviewChanges := model.dmPreviewChanges.map (·.push ev)
      savedChanges := if model.savedInFlight && model.savedGen == next.savedGen then
          model.savedChanges.push ev else #[]
      threadPanel := next.threadPanel.map fun tp =>
        if (tp.loading || tp.loadingEarlier || tp.loadingRoot) &&
            model.threadPanel.any (·.historyRequestGen == tp.historyRequestGen) then
          { tp with historyChanges := tp.historyChanges.push ev }
        else tp }

structure HistoryReplay where
  cache : Model
  cacheMessages : Array Message
  feedMessages : Array Message

/-- Replay only the suffix missing from the pinned page. History can
confirm reads and removals, but never creates a delivery or advances the cursor. -/
def reconcileHistory (model : Model) (route : ViewRoute) (resp : MessagesResponse)
    (changes : Array Json) (isFeed : Bool := true) : HistoryReplay :=
  let rev := resp.snapshotRev
  -- Only rows returned by the narrow prove a channel was active. ID lookups
  -- and rows added by replay can include archived channels.
  let narrowFeed := isFeed && (route == .saved || route == .mentions)
  let model := if narrowFeed then
      let active := resp.messages.filterMap fun m => do
        let sid ← m.streamId
        guard (rev > model.channelArchiveRev.getD sid 0)
        return (sid, false)
      updateChannelArchives model rev active
    else model
  let search := route matches .search _
  let messages := if search && route != model.route then resp.messages.map clearHighlights else resp.messages
  let page : Model := {
    route, selfUserId := model.selfUserId, emptyTopicDisplayName := model.emptyTopicDisplayName
    messages, messageRev := .ofArray (resp.messages.map (·.id, rev))
    starredIds := (resp.messages.filter (·.flags.contains "starred")).map (·.id)
    nearConversation := match route with
      | .near id => ((resp.messages.find? (·.id == id)).bind (conversation model)).or model.nearConversation
      | _ => none }
  let replay := (changes.filter (fun ev => eventRev ev > rev)).foldl reduceEvent page
  -- Explicit replay batches can include channel changes even though applyEvent buffers only message mutations.
  let model := replay.archivedChannels.fold (init := model) fun acc sid archived =>
    updateChannelArchives acc (replay.channelArchiveRev.getD sid 0) #[(sid, archived)]
  -- An archive can arrive before the page gets a chance to display these rows.
  let model := if !narrowFeed then model else
    let evicted := resp.messages.foldl (init := model.archiveEvictedFeedIds) fun ids m =>
      if isArchivedChannel model m then ids.insert m.id rev else ids
    { model with archiveEvictedFeedIds := evicted }
  let model := replay.deletedScopes.fold (init := model) fun acc id scopes =>
    scopes.foldl (init := acc) fun acc (scope, r) =>
      if (acc.deletedScopes.getD id #[]).any (fun (s, v) => s == scope && v >= r) then acc
      else recordAbsence acc id r scope true
  let read := resp.messages.filter fun m =>
    confirmsRead m && model.unreadRev.getD m.id 0 <= rev && isUnreadFor model m
  let next := cacheRows (clearUnreads model (read.map (·.id))) replay.messages (fun id => replay.messageRev.getD id rev)
  -- Highlights belong to this query, even when the body was already cached.
  let next := if search && route == model.route then
      let hits := Std.HashMap.ofArray (resp.messages.map fun m => (m.id, m))
      { next with messages := next.messages.map fun m =>
        match hits[m.id]? with
        | none => m
        | some hit => withHighlights m hit }
    else next
  let ids := replay.messages.map (·.id)
  let cache := reconcileThread next ids
  let cacheMessages := ids.filterMap (findMessage cache)
  let view := { cache with route, nearConversation := page.nearConversation, nearPreview := none }
  let feedMessages := match route with
    | .search _ => cacheMessages.filter fun m => resp.messages.any (·.id == m.id)
    | _ => cacheMessages.filter (messageMatchesRoute view)
  { cache, cacheMessages, feedMessages }

def acceptBackgroundHistory (model : Model) (route : ViewRoute) (resp : MessagesResponse)
    (changes : Array Json) : Model × Array Message := Id.run do
  let replay := reconcileHistory model route resp changes (isFeed := false)
  let next := replay.cache
  if let .near id := model.route then
    if let some target := replay.cacheMessages.find? (·.id == id) then
      let dest := conversation next target
      if model.feedError == unavailableAnchorError || (nearConversation model id).any (some · != dest) then
        return (resetFeed next model.route dest, replay.feedMessages)
  let affected := replay.cacheMessages.filter fun m =>
    let anchor := model.feedLoad == .initial && model.route.anchor? == some m.id && (findMessage model m.id).isSome
    model.feedMessageIds.contains m.id || next.hasLiveStar m.id ||
      (next.messageRev.getD m.id 0 > model.feedRevAt m.id && (anchor || inFeedWindow model m.id))
  return ((reconcileFeed next (affected.map (·.id))).1, replay.feedMessages)

def acceptThreadHistory (model : Model) (tp : ThreadPanelState) (resp : MessagesResponse) (complete : Bool := false) :
    Model × ThreadPanelState × Array Message :=
  let (next, page) := acceptBackgroundHistory model (.topic tp.streamId tp.topic) resp tp.historyChanges
  -- Replay may have moved a row before it ever entered the panel.
  let next := if tp.historyChanges.isEmpty then next else resp.messages.foldl (init := next) fun acc m =>
    recordPanelReturn acc m.id resp.snapshotRev (conversation acc m)
  -- A complete snapshot also rules out omitted roots known only from a PATCH.
  let next := if !complete then next else Id.run do
    let topic := next.topicKey tp.topic
    let owner := Conversation.topic tp.streamId topic
    let scope := AbsenceScope.stream (some tp.streamId) (some topic)
    let presentIds := resp.messages.map (·.id)
    let returned := Std.HashSet.ofArray presentIds
    -- A later return to the topic does not undo an earlier omission.
    let key := (tp.streamId, topic)
    let prior := next.completeTopicSnapshots.getD key #[]
    let snapshots := (prior.filter (·.1 != resp.snapshotRev)).push (resp.snapshotRev, presentIds)
    let cached := (next.messages ++ (next.threadPanel.getD tp).messages).filterMap fun m =>
      if conversation next m == some owner then some m.id else none
    let ids := next.lastConversation.fold (init := cached) fun ids id c =>
      if c == owner then ids.push id else ids
    -- Registration can own an unread delivery before any page supplies its body.
    let unread := next.unreadStreamEntries.flatMap fun (sid, ids) =>
      if sid != tp.streamId then #[] else ids.filter fun id => next.unreadTopics[id]?.all (· == topic)
    let known := ids.filter fun id => next.messageRev.getD id 0 <= resp.snapshotRev
    let omitted := (Util.sortDedupNat (known ++ unread)).filter (!returned.contains ·)
    let mut next := { next with completeTopicSnapshots := next.completeTopicSnapshots.insert key snapshots }
    for id in omitted do
      let rev := next.messageRev.getD id 0
      -- The PATCH confirmed the same prior owner with or without a cached body.
      next := recordPanelReturn next id rev next.lastConversation[id]?
      next := recordAbsence next id resp.snapshotRev scope false
    if let .near centerId := next.route then
      if next.feedError != unavailableAnchorError && (nearConversation next centerId).all (· == owner) &&
          (findMessage next centerId).isNone &&
          (omitted.contains centerId || (next.nearConversation == some owner && next.feedSnapshotRev <= resp.snapshotRev)) then
        next := resetFeed next next.route
    return next
  let tp := next.threadPanel.getD tp
  (next, { tp with historyChanges := #[] }, page)

def applyEvents (model : Model) (events : Array Json) : Model := Id.run do
  -- A revision identifies one change_all even when the server sends a
  -- separate snapshot per row. affected_message_ids also spans poll pages.
  let mut groups : Std.HashMap Nat (Array Nat) := {}
  if model.threadPanel.isSome then
    for ev in events do
      if JsonCodec.getStr ev "propagate_mode" == "change_all" then
        groups := groups.alter (eventRev ev) fun ids => some (ids.getD #[] ++ eventMessageIds ev)
  return events.foldl (fun acc ev => applyEvent acc ev (groups.getD (eventRev ev) #[])) model

end LipWeb.State
