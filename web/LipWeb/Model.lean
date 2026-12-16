import Forms.Model
import Lean.Data.Json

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
  deriving BEq, Repr, Inhabited

structure Reminder where
  id : Nat
  content : String := ""
  renderedContent : String := ""
  scheduledDeliveryTimestamp : Nat := 0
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

inductive ViewRoute where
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

structure ThreadPanelState where
  panelId : Nat := 0
  streamId : Nat
  topic : String
  rootMessageId : Option Nat := none
  messages : Array Message := #[]
  loading : Bool := true
  loadingEarlier : Bool := false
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

structure BootstrapData where
  csrfToken : String
  realmName : String
  realmDescription : String
  queueId : String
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
  unreadDmEntries : Array (String × Array Nat) := #[]
  unreadMentionIds : Array Nat := #[]
  starredIds : Array Nat
  drafts : Array Draft
  scheduledMessages : Array ScheduledMessage
  reminders : Array Reminder
  serverTimestamp : Nat
  deriving Repr

structure MessagesResponse where
  messages : Array Message
  foundAnchor : Bool
  foundOldest : Bool
  foundNewest : Bool
  deriving Repr

structure Model where
  bootstrapped : Bool := false
  bootError : String := ""
  csrfToken : String := ""
  realmName : String := "Lean Chat in Lean"
  realmDescription : String := ""
  queueId : String := ""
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
  presence : Array (Nat × UserPresence) := #[]
  statuses : Array (Nat × UserStatus) := #[]
  messages : Array Message := #[]
  feedMessageIds : Array Nat := #[]
  feedLoading : Bool := false
  feedFoundOldest : Bool := true
  feedFoundNewest : Bool := true
  feedError : String := ""
  unreadIds : Array Nat := #[]
  unreadStreamEntries : Array (Nat × Array Nat) := #[]
  unreadDmEntries : Array (String × Array Nat) := #[]
  unreadMentionIds : Array Nat := #[]
  starredIds : Array Nat := #[]
  recentDms : Array RecentDm := #[]
  dmPreviews : Array (Nat × Message) := #[]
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
  uploading : Bool := false
  localSeq : Nat := 0
  serverTimestamp : Nat := 0
  tzOffsetMinutes : Int := 0
  settingsFullName : Forms.EditingState := textEditing ""
  settingsStatusText : Forms.EditingState := textEditing ""
  settingsOldPw : Forms.EditingState := textEditing ""
  settingsNewPw : Forms.EditingState := textEditing ""
  settingsMessage : String := ""
  channelTopicsCache : Array (Nat × Array String) := #[]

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
