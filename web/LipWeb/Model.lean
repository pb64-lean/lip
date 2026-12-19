import Forms.Model
import Lean.Data.Json
import Std.Data.HashMap
import Std.Data.HashSet

namespace LipWeb

open Lean Web

structure UserProfile where
  id : Nat
  email : String
  fullName : String
  avatarUrl : String := ""
  isActive : Bool := true
  isBot : Bool := false
  isAdmin : Bool := false
  isOwner : Bool := false
  role : Nat := 400
  timezone : String := "UTC"
  deriving BEq, Repr, Inhabited

structure LinkedIdentity where
  provider : String
  issuer : String
  email : String
  linkedAt : Nat := 0
  deriving BEq, Repr, Inhabited

structure OAuthGrantSummary where
  provider : String
  scopes : Array String := #[]
  expiresAt : Option Nat := none
  updatedAt : Nat := 0
  deriving BEq, Repr, Inhabited

structure OAuthStatus where
  googleEnabled : Bool := false
  identities : Array LinkedIdentity := #[]
  grants : Array OAuthGrantSummary := #[]
  deriving BEq, Repr, Inhabited

inductive AccountMenuAnchor where
  | topbar
  | rail
  | mobile
  deriving BEq, DecidableEq, Repr

structure Channel where
  id : Nat
  name : String
  description : String := ""
  renderedDescription : String := ""
  isPrivate : Bool := false
  isArchived : Bool := false
  color : String := "#0c5988"
  isMuted : Bool := false
  pinToTop : Bool := false
  subscribers : Array Nat := #[]
  subscribersLoaded : Bool := false
  subscriberCount : Nat := 0
  subscribed : Bool := false
  firstMessageId : Option Nat := none
  creatorId : Option Nat := none
  dateCreated : Nat := 0
  deriving BEq, Repr, Inhabited

def Channel.memberCount (c : Channel) : Nat :=
  if c.subscribersLoaded then c.subscribers.size else c.subscriberCount

structure Reaction where
  emojiName : String
  emojiCode : String
  reactionType : String := "unicode_emoji"
  userId : Nat
  deriving BEq, Repr, Inhabited

structure ReactionGroup where
  emojiName : String
  emojiCode : String
  reactionType : String
  userIds : Array Nat
  reacted : Bool
  deriving BEq, Repr, Inhabited

structure Message where
  id : Nat
  senderId : Nat
  senderFullName : String
  senderEmail : String := ""
  avatarUrl : String := ""
  timestamp : Nat := 0
  msgType : String := "stream" -- "stream" | "private"
  streamId : Option Nat := none
  displayRecipientName : String := ""
  dmUserIds : Array Nat := #[] -- sorted participant IDs (all participants)
  subject : String := ""
  content : String := "" -- rendered HTML when apply_markdown=true
  rawContent : Option String := none
  isMeMessage : Bool := false
  flags : Array String := #[]
  reactions : Array Reaction := #[]
  lastEditTimestamp : Option Nat := none
  lastMovedTimestamp : Option Nat := none
  matchContent : Option String := none
  matchSubject : Option String := none
  deriving BEq, Repr, Inhabited

structure Draft where
  id : Option Nat := none
  draftType : String := "stream"
  to : Array Nat := #[]
  topic : String := ""
  content : String := ""
  timestamp : Nat := 0
  deriving BEq, Repr, Inhabited

structure ScheduledMessage where
  id : Nat
  msgType : String := "stream"
  streamId : Option Nat := none
  dmUserIds : Array Nat := #[]
  topic : String := ""
  content : String := ""
  renderedContent : String := ""
  scheduledDeliveryTimestamp : Nat := 0
  failed : Bool := false
  deriving BEq, Repr, Inhabited

structure Reminder where
  id : Nat
  content : String := ""
  renderedContent : String := ""
  scheduledDeliveryTimestamp : Nat := 0
  failed : Bool := false
  deriving BEq, Repr, Inhabited

structure UserPresence where
  status : String := "offline" -- "active" | "idle" | "offline"
  timestamp : Nat := 0
  deriving BEq, Repr, Inhabited

structure UserStatus where
  statusText : String := ""
  emojiName : String := ""
  emojiCode : String := ""
  deriving BEq, Repr, Inhabited

structure RecentDm where
  userIds : Array Nat -- sorted other participants (or [selfId] for self-DM)
  maxMessageId : Nat
  deriving BEq, Repr, Inhabited

structure TypingEntry where
  senderId : Nat
  targetKey : String -- "stream:<id>:<topic>" or "dm:<sorted-ids>"
  seq : Nat := 0
  deriving BEq, Repr, Inhabited

structure ThreadSummary where
  topic : String
  rootMessageId : Nat
  replyCount : Nat
  unreadCount : Nat
  replierIds : Array Nat
  lastReplyTimestamp : Nat
  deriving BEq, Repr, Inhabited

inductive RailTab where
  | home
  | dms
  | mentions
  | saved
  | drafts
  deriving BEq, DecidableEq, Repr, Inhabited

inductive Conversation where
  | topic (streamId : Nat) (name : String)
  | dm (participants : Array Nat)
  deriving BEq, Repr

inductive ViewRoute where
  | near (messageId : Nat)
  | channel (streamId : Nat) (near : Option Nat := none)
  | topic (streamId : Nat) (topic : String) (near : Option Nat := none)
  | dm (userIds : Array Nat) -- sorted other user IDs (or [selfId] for self)
  | mentions
  | saved
  | search (query : String)
  | drafts
  | channels (tab : String := "available")
  | settings
  deriving BEq, Repr

instance : Inhabited ViewRoute := ⟨.channels "available"⟩

def ViewRoute.anchor? : ViewRoute → Option Nat
  | .channel _ anchor | .topic _ _ anchor => anchor
  | .near id => some id
  | _ => none

def ViewRoute.hasFeed : ViewRoute → Bool
  | .channels _ | .drafts | .settings => false
  | _ => true

def textEditing (value : String := "") : Forms.EditingState :=
  { snapshot := { draft := .text value } }

def editingText (state : Forms.EditingState) : String :=
  match state.snapshot.draft with
  | .text value => value
  | _ => ""

def replaceText (state : Forms.EditingState) (value : String) : Forms.EditingState :=
  state.replace {} {
    snapshot := { state.snapshot with draft := .text value }
    basedOn := state.editRevision
    revision := state.externalRevision + 1
  }

def filesEditing : Forms.EditingState :=
  { snapshot := { draft := .files [], capabilities := { draft := .files, selection := false } } }

def clearFiles (state : Forms.EditingState) : Forms.EditingState :=
  state.replace {} {
    snapshot := { state.snapshot with draft := .files [] }
    basedOn := state.editRevision
    revision := state.externalRevision + 1
  }

structure RenameHop where
  conversation : Conversation
  rev : Nat
  messageIds : Array Nat
  deriving BEq, Repr

structure ThreadPanelState where
  panelId : Nat := 0
  streamId : Nat
  topic : String
  rootMessageId : Option Nat := none
  messages : Array Message := #[]
  -- Destination history can remove the last row before its change_all event.
  prunedMovedIds : Array Nat := #[]
  -- A partial move and a later return can both precede the cached body.
  panelLeftRev : Std.HashMap Nat Nat := {}
  panelReturnRev : Std.HashMap Nat Nat := {}
  emptyAtRev : Option Nat := none
  -- History can already show the end of a rename chain split across polls.
  pendingRenameHops : Array RenameHop := #[]
  loading : Bool := true
  loadingEarlier : Bool := false
  loadingRoot : Bool := false
  historyRequestGen : Nat := 0
  historyChanges : Array Json := #[]
  -- Auto-reads issued while this page was in flight.
  handledReadIds : Array Nat := #[]
  -- Explicit unreads follow this panel across history loads and renames.
  suppressedReadIds : Array Nat := #[]
  historyAnchor : Option Nat := none
  foundOldest : Bool := true
  error : String := ""
  composer : Forms.EditingState := textEditing ""
  alsoSendToChannel : Bool := false
  sending : Bool := false
  editingMessageId : Option Nat := none
  editDraft : Forms.EditingState := textEditing ""
  editReadOnly : Bool := false
  markReadPaused : Bool := false
  fileInput : Forms.EditingState := filesEditing

structure MessageActionMenu where
  messageId : Nat
  inThread : Bool := false
  deriving BEq, Repr

structure ComposerSubmission where
  panelId : Option Nat
  route : ViewRoute
  editor : Forms.EditingState

inductive ModalState where
  | none
  | createChannel (name desc : Forms.EditingState) (isPrivate : Bool) (error : String)
  | channelSettings (streamId : Nat) (name desc : Forms.EditingState) (isMuted : Bool) (error : String)
  | moveMessage (messageId : Nat) (streamId : Nat) (topic : Forms.EditingState) (propagateMode : String) (error : String)
  | scheduleMessage (submitted : ComposerSubmission) (delayMinutes : Nat) (error : String)
  | reminder (messageId : Nat) (delayMinutes : Nat) (error : String)
  | readReceipts (messageId : Nat) (loading : Bool) (userIds : Array Nat)
  | emojiPicker (messageId : Nat) (inThread : Bool)
  | deleteConfirm (messageId : Nat)
  | help

def defaultEmptyTopicDisplayName := "general chat"

structure BootstrapData where
  csrfToken : String
  realmName : String
  realmDescription : String
  emptyTopicDisplayName : String := defaultEmptyTopicDisplayName
  queueId : String
  snapshotRev : Nat
  lastEventId : Int
  selfUserId : Nat
  selfEmail : String
  selfFullName : String
  selfAvatarUrl : String := ""
  selfRole : Nat := 400
  selfIsOwner : Bool := false
  selfIsAdmin : Bool
  hasPassword : Bool := true
  oauthStatus : OAuthStatus := {}
  colorScheme : Nat
  enterSends : Bool
  users : Array UserProfile
  channels : Array Channel
  presence : Array (Nat × UserPresence)
  statuses : Array (Nat × UserStatus)
  recentDms : Array RecentDm
  unreadIds : Array Nat
  unreadStreamEntries : Array (Nat × Array Nat) := #[]
  unreadTopics : Std.HashMap Nat String := {}
  unreadDmEntries : Array (String × Array Nat) := #[]
  unreadMentionIds : Array Nat := #[]
  unreadWildcards : Std.HashMap Nat (Nat × String) := {}
  topicPolicies : Std.HashMap (Nat × String) Nat := {}
  starredIds : Array Nat
  drafts : Array Draft
  scheduledMessages : Array ScheduledMessage
  reminders : Array Reminder
  serverTimestamp : Nat
  deriving Repr

structure MessagesResponse where
  snapshotRev : Nat := 0
  messages : Array Message
  foundAnchor : Bool
  foundOldest : Bool
  foundNewest : Bool
  historyLimited : Bool := false
  deriving Repr

inductive FeedLoad where
  | idle | initial | older | newer
  deriving BEq, Repr

inductive AbsenceScope where
  | global
  | stream (id : Option Nat) (topic : Option String)
  | direct
  deriving BEq, Repr

structure PendingStar where
  id : Nat
  requiredRev : Nat
  requiredConv : Option Conversation
  deriving BEq, Repr

-- 100 BIGINT IDs with encoded commas keep the request target under 2.4 KiB.
def messageIdBatchSize := 100

structure Model where
  bootstrapped : Bool := false
  bootError : String := ""
  csrfToken : String := ""
  realmName : String := "Lean Chat in Lean"
  realmDescription : String := ""
  emptyTopicDisplayName : String := defaultEmptyTopicDisplayName
  queueId : String := ""
  queueEpoch : Nat := 0
  lastEventId : Int := -1
  pollingActive : Bool := false
  selfUserId : Nat := 0
  selfEmail : String := ""
  selfFullName : String := ""
  selfAvatarUrl : String := ""
  selfRole : Nat := 400
  selfIsOwner : Bool := false
  selfIsAdmin : Bool := false
  hasPassword : Bool := true
  oauthStatus : OAuthStatus := {}
  revokingGoogle : Bool := false
  colorScheme : Nat := 1 -- 1=auto, 2=dark, 3=light
  enterSends : Bool := true
  users : Array UserProfile := #[]
  channels : Array Channel := #[]
  -- Archive events can precede a channel's creation or outlive its removal.
  archivedChannels : Std.HashMap Nat Bool := {}
  channelArchiveRev : Std.HashMap Nat Nat := {}
  presence : Array (Nat × UserPresence) := #[]
  statuses : Array (Nat × UserStatus) := #[]
  messages : Array Message := #[]
  queueSnapshotRev : Nat := 0
  messageRev : Std.HashMap Nat Nat := {}
  -- Keep the owner at messageRev even when a scoped miss evicts the row.
  lastConversation : Std.HashMap Nat Conversation := {}
  provisionalContentIds : Array Nat := #[]
  starredRev : Std.HashMap Nat Nat := {}
  -- A source removal rules out all earlier versions, but only that source at equality.
  deletedRev : Std.HashMap Nat Nat := {}
  deletedScopes : Std.HashMap Nat (Array (AbsenceScope × Nat)) := {}
  absentRev : Std.HashMap Nat (Array (AbsenceScope × Nat)) := {}
  -- Complete pages also rule out rows first seen in delayed history.
  completeTopicSnapshots : Std.HashMap (Nat × String) (Array (Nat × Array Nat)) := {}
  feedMessageIds : Array Nat := #[]
  -- Saved and Mentions rows hidden by archive, keyed by ID with their covering page revision.
  archiveEvictedFeedIds : Std.HashMap Nat Nat := {}
  -- The initial page and each extension have separate coverage. Store the
  -- exclusive request anchor and revision, most recent extension first.
  feedSnapshotRev : Nat := 0
  olderSnapshots : List (Nat × Nat) := []
  newerSnapshots : List (Nat × Nat) := []
  -- An anchored read only establishes absence inside its narrow.
  outsideAnchor : Option (Message × Nat) := none
  -- The conversation that owns the centered page and its pagination anchors.
  nearConversation : Option Conversation := none
  -- A confirmed move destination or fixed DM participants while the center loads.
  nearPreview : Option Conversation := none
  historyRequestGen : Nat := 0
  feedLoad : FeedLoad := .idle
  feedChanges : Array Json := #[]
  -- Auto-reads issued while this page was in flight.
  feedHandledReadIds : Array Nat := #[]
  -- Explicit unreads persist until a read or a change of route.
  suppressedReadIds : Array Nat := #[]
  feedHistoryAnchor : Option Nat := none
  newestHistoryAnchor : Option Nat := none
  feedFoundOldest : Bool := true
  feedFoundNewest : Bool := true
  feedError : String := ""
  unreadRev : Std.HashMap Nat Nat := {}
  allReadRev : Nat := 0
  unreadIds : Array Nat := #[]
  unreadStreamEntries : Array (Nat × Array Nat) := #[]
  unreadTopics : Std.HashMap Nat String := {}
  unreadDmEntries : Array (String × Array Nat) := #[]
  unreadMentionIds : Array Nat := #[]
  unreadWildcards : Std.HashMap Nat (Nat × String) := {}
  topicPolicies : Std.HashMap (Nat × String) Nat := {}
  starredIds : Array Nat := #[]
  recentDms : Array RecentDm := #[]
  previewGen : Nat := 0
  dmPreviewChanges : Option (Array Json) := none
  savedGen : Nat := 0
  -- Thread history can satisfy every pending star before the ID lookup returns.
  savedInFlight : Bool := false
  savedBatchLimit : Nat := messageIdBatchSize
  -- A GET can confirm a star at a newer snapshot than the event that
  -- made it visible outside the current Saved page.
  liveStars : Std.HashMap Nat PendingStar := {}
  -- A scoped omission hides the star until a full row confirms its owner.
  omittedLiveStars : Std.HashMap Nat PendingStar := {}
  pendingStars : Array PendingStar := #[]
  savedChanges : Array Json := #[]
  drafts : Array Draft := #[]
  scheduledMessages : Array ScheduledMessage := #[]
  reminders : Array Reminder := #[]
  route : ViewRoute := .channels "available"
  railTab : RailTab := .home
  mobileShowSidebar : Bool := false
  mobileSearchOpen : Bool := false
  rightSidebarOpen : Bool := false
  sidebarFilter : Forms.EditingState := textEditing ""
  dmFilter : Forms.EditingState := textEditing ""
  searchInput : Forms.EditingState := textEditing ""
  composerDrafts : Array (ViewRoute × Forms.EditingState) := #[]
  composerFileInput : Forms.EditingState := filesEditing
  composerSending : Bool := false
  composerError : String := ""
  composerPreview : Option String := none
  mainEditMessageId : Option Nat := none
  mainEditDraft : Forms.EditingState := textEditing ""
  mainEditReadOnly : Bool := false
  newMessageActive : Bool := false
  newMessageRecipients : Array Nat := #[]
  newMessageInput : Forms.EditingState := textEditing ""
  threadPanel : Option ThreadPanelState := none
  openActionMenu : Option MessageActionMenu := none
  accountMenuAnchor : Option AccountMenuAnchor := none
  gearMenuOpen : Bool := false
  mentionPickerTarget : Option String := none -- "main" | "thread"
  emojiInsertTarget : Option String := none -- "main" | "thread"
  modal : ModalState := .none
  statusBanner : Option String := none
  typingUsers : Array TypingEntry := #[]
  uploading : List Forms.FileHandle := []
  localSeq : Nat := 0
  serverTimestamp : Nat := 0
  tzOffsetMinutes : Int := 0
  settingsFullName : Forms.EditingState := textEditing ""
  settingsStatusText : Forms.EditingState := textEditing ""
  settingsOldPw : Forms.EditingState := textEditing ""
  settingsNewPw : Forms.EditingState := textEditing ""
  settingsMessage : String := ""
  channelTopicsCache : Array (Nat × Array String) := #[]

def Model.feedLoading (model : Model) : Bool := model.feedLoad != .idle

def Model.feedOldestRev (model : Model) : Nat :=
  (model.olderSnapshots.head?.map Prod.snd).getD model.feedSnapshotRev

def Model.feedNewestRev (model : Model) : Nat :=
  (model.newerSnapshots.head?.map Prod.snd).getD model.feedSnapshotRev

def Model.feedRevAt (model : Model) (id : Nat) : Nat :=
  if model.newestHistoryAnchor.any (· < id) then
    if model.feedFoundNewest then model.feedNewestRev else 0
  else if model.feedHistoryAnchor.any (id < ·) then
    if model.feedFoundOldest then model.feedOldestRev else 0
  else
    let page := (model.olderSnapshots.find? (id < ·.1)).or (model.newerSnapshots.find? (·.1 < id))
    (page.map Prod.snd).getD model.feedSnapshotRev

def Model.hasLiveStar (model : Model) (id : Nat) : Bool :=
  let covered := max model.feedSnapshotRev (model.feedRevAt id)
  model.route == .saved && model.starredRev.getD id 0 > covered &&
    model.liveStars[id]?.any (·.requiredRev > covered)

/-- All scroll positions within a conversation share a draft. -/
def Model.composerRoute (model : Model) : ViewRoute :=
  if model.newMessageActive then .dm model.newMessageRecipients
  else match model.route with
    | .channel sid _ => .channel sid
    | .topic sid topic _ => .topic sid topic
    | route => route

def Model.composerAt (model : Model) (route : ViewRoute) : Forms.EditingState :=
  (model.composerDrafts.find? (·.1 == route)).map Prod.snd |>.getD (textEditing "")

def Model.composer (model : Model) : Forms.EditingState :=
  model.composerAt model.composerRoute

def Model.setComposerAt (model : Model) (route : ViewRoute) (editor : Forms.EditingState) : Model :=
  -- Keep the mounted control's observation serial even when the editor is empty.
  let active := model.composerRoute
  let drafts := model.composerDrafts.filter fun (key, draft) =>
    key != route && (key == active || !(editingText draft).isEmpty)
  let drafts := if route == active || !(editingText editor).isEmpty then drafts.push (route, editor) else drafts
  { model with composerDrafts := drafts }

def Model.setComposer (model : Model) (editor : Forms.EditingState) : Model :=
  model.setComposerAt model.composerRoute editor

end LipWeb
