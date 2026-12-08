module

public import Lean.Data.Json
import Std.Time.DateTime

public section

namespace Lip

open Lean

structure ApiError where
  status : Nat := 400
  code : String := "BAD_REQUEST"
  msg : String
  deriving Repr

namespace ApiError

def badRequest (msg : String) : ApiError := { msg }

def notFound (msg : String) : ApiError := { status := 404, code := "NOT_FOUND", msg }

def forbidden (msg : String) : ApiError := { status := 403, code := "UNAUTHORIZED", msg }

def unauthorized (msg : String := "Invalid credentials") : ApiError :=
  { status := 401, code := "UNAUTHORIZED", msg }

end ApiError

structure User where
  id : Nat
  email : String
  fullName : String
  apiKey : String := ""
  passwordHash : String := ""
  active : Bool := true
  role : Nat := 400
  joinedAt : Nat := 0
  avatarUrl : Option String := none
  isBot : Bool := false
  botOwnerId : Option Nat := none
  settings : Json := Json.mkObj []
  deriving Inhabited, ToJson, FromJson

instance : BEq User where
  beq a b :=
    a.id == b.id && a.email == b.email && a.fullName == b.fullName &&
    a.apiKey == b.apiKey && a.passwordHash == b.passwordHash && a.active == b.active &&
    a.role == b.role && a.joinedAt == b.joinedAt && a.avatarUrl == b.avatarUrl &&
    a.isBot == b.isBot && a.botOwnerId == b.botOwnerId &&
    a.settings.compress == b.settings.compress

namespace User

def isAdministrator (user : User) : Bool := user.role == 100 || user.role == 200

def isModerator (user : User) : Bool := user.isAdministrator || user.role == 300

def isGuest (user : User) : Bool := user.role == 600

def inRoleGroup (user : User) (id : Nat) : Bool :=
  user.active && match id with
  | 1 | 3 => true
  | 4 | 5 => !user.isGuest
  | 6 => user.isModerator
  | 7 => user.isAdministrator
  | 8 => user.role == 100
  | _ => false

def inPermissionGroup (user : User) (group : Json) : Bool :=
  match fromJson? group with
  | .ok id => user.inRoleGroup id
  | .error _ =>
    let members := (group.getObjValAs? (Array Nat) "direct_members").toOption.getD #[]
    let subgroups := (group.getObjValAs? (Array Nat) "direct_subgroups").toOption.getD #[]
    user.active && (members.contains user.id || subgroups.any user.inRoleGroup)

private def hexDigit32 (n : UInt32) : Char :=
  let idx := (n &&& 0xf).toNat
  if idx < 10 then Char.ofNat (48 + idx) else Char.ofNat (87 + idx)

/-- Short deterministic FNV-1a 32-bit hex tag for cache-busting same-origin avatar URLs. -/
def avatarVersionTag (url : String) : String := Id.run do
  let mut h : UInt32 := 2166136261
  for b in url.toUTF8.data do
    h := (h ^^^ b.toUInt32) * 16777619
  let mut chars : List Char := []
  for shift in [28, 24, 20, 16, 12, 8, 4, 0] do
    chars := chars ++ [hexDigit32 (h >>> shift.toUInt32)]
  return String.ofList chars

/-- Same-origin cache-busted avatar path when the user has a profile photo URL stored. -/
def publicAvatarUrl (user : User) : Option String := do
  let url ← user.avatarUrl
  let trimmed := url.trimAscii.toString
  guard (!trimmed.isEmpty)
  return s!"/avatar/{user.id}?v={avatarVersionTag trimmed}"

end User

structure Session where
  token : String
  csrf : String
  userId : Nat
  expiresAt : Nat
  deriving Inhabited, BEq, ToJson, FromJson

structure Channel where
  id : Nat
  name : String
  description : String := ""
  isPrivate : Bool := false
  isArchived : Bool := false
  isWebPublic : Bool := false
  historyPublicToSubscribers : Bool := true
  subscribers : Array Nat := #[]
  creatorId : Nat
  createdAt : Nat := 0
  settings : Json := Json.mkObj []
  deriving Inhabited, ToJson, FromJson

instance : BEq Channel where
  beq a b :=
    a.id == b.id && a.name == b.name && a.description == b.description &&
    a.isPrivate == b.isPrivate && a.isArchived == b.isArchived &&
    a.isWebPublic == b.isWebPublic &&
    a.historyPublicToSubscribers == b.historyPublicToSubscribers &&
    a.subscribers == b.subscribers && a.creatorId == b.creatorId &&
    a.createdAt == b.createdAt && a.settings.compress == b.settings.compress

def Channel.canReadBy (channel : Channel) (user : User) : Bool :=
  user.active && (channel.subscribers.contains user.id || (!channel.isPrivate && !user.isGuest))

structure ChannelFolder where
  id : Nat
  name : String
  description : String := ""
  creatorId : Nat
  createdAt : Nat
  order : Nat
  isArchived : Bool := false
  deriving Inhabited, BEq, ToJson, FromJson

structure Subscription where
  userId : Nat
  channelId : Nat
  historyStartId : Nat := 0
  settings : Json := Json.mkObj []
  deriving Inhabited, ToJson, FromJson

instance : BEq Subscription where
  beq a b :=
    a.userId == b.userId && a.channelId == b.channelId &&
    a.historyStartId == b.historyStartId && a.settings.compress == b.settings.compress

inductive Recipient where
  | channel (id : Nat)
  | direct (users : Array Nat)
  deriving Inhabited, Repr, BEq, ToJson, FromJson

structure Reaction where
  userId : Nat
  emojiName : String
  emojiCode : String
  reactionType : String := "unicode_emoji"
  deriving Inhabited, BEq, ToJson, FromJson

structure UserMessageFlags where
  userId : Nat
  flags : Array String
  deriving Inhabited, BEq, ToJson, FromJson

structure Message where
  id : Nat
  senderId : Nat
  recipient : Recipient
  topic : String := ""
  content : String
  timestamp : Nat
  client : String := "API"
  deliveredTo : Array Nat := #[]
  lastEditTimestamp : Option Nat := none
  lastMovedTimestamp : Option Nat := none
  editHistory : Array Json := #[]
  reactions : Array Reaction := #[]
  flags : Array UserMessageFlags := #[]
  deriving Inhabited, ToJson, FromJson

instance : BEq Message where
  beq a b :=
    a.id == b.id && a.senderId == b.senderId && a.recipient == b.recipient &&
    a.topic == b.topic && a.content == b.content && a.timestamp == b.timestamp &&
    a.client == b.client && a.deliveredTo == b.deliveredTo &&
    a.lastEditTimestamp == b.lastEditTimestamp &&
    a.lastMovedTimestamp == b.lastMovedTimestamp &&
    a.editHistory.size == b.editHistory.size &&
    ((a.editHistory.zip b.editHistory).all fun (x, y) => x.compress == y.compress) &&
    a.reactions == b.reactions && a.flags == b.flags

namespace Message

def flagsFor (message : Message) (userId : Nat) : Array String :=
  (message.flags.find? (·.userId == userId)).map (·.flags) |>.getD #[]

def withFlags (message : Message) (userId : Nat) (flags : Array String) : Message :=
  let otherFlags := message.flags.filter (·.userId != userId)
  { message with flags := if flags.isEmpty then otherFlags else otherFlags.push { userId, flags } }

def channelId? (message : Message) : Option Nat :=
  match message.recipient with
  | .channel channelId => some channelId
  | .direct _ => none

end Message

structure TopicPreference where
  userId : Nat
  channelId : Nat
  topic : String
  visibilityPolicy : Nat
  lastUpdated : Nat
  deriving Inhabited, BEq, ToJson, FromJson

structure UserStatus where
  userId : Nat
  text : String := ""
  emojiName : String := ""
  emojiCode : String := ""
  reactionType : String := "unicode_emoji"
  deriving Inhabited, BEq, ToJson, FromJson

structure Draft where
  id : Nat
  userId : Nat
  recipient : Recipient
  topic : String := ""
  content : String
  timestamp : Nat
  deriving Inhabited, BEq, ToJson, FromJson

structure ScheduledMessage where
  id : Nat
  userId : Nat
  recipient : Recipient
  topic : String
  content : String
  deliveryAt : Nat
  client : String := "API"
  readBySender : Bool := false
  failed : Bool := false
  deriving Inhabited, BEq, ToJson, FromJson

structure Reminder where
  id : Nat
  userId : Nat
  messageId : Nat
  scheduledAt : Nat
  note : String := ""
  failed : Bool := false
  deriving Inhabited, BEq, ToJson, FromJson

structure Upload where
  id : Nat
  ownerId : Nat
  path : String
  fileName : String
  contentType : String
  size : Nat
  timestamp : Nat
  deriving Inhabited, BEq, ToJson, FromJson

structure ExternalIdentity where
  provider : String
  issuer : String
  subject : String
  email : String
  userId : Nat
  linkedAt : Nat := 0
  deriving Inhabited, BEq, ToJson, FromJson

structure OAuthGrant where
  provider : String
  issuer : String
  subject : String
  userId : Nat
  scopes : Array String := #[]
  encryptedToken : String
  expiresAt : Option Nat := none
  updatedAt : Nat := 0
  deriving Inhabited, BEq, ToJson, FromJson

structure ChatState where
  formatVersion : Nat := 1
  realmName : String := "Lip"
  realmSettings : Json := Json.mkObj []
  users : Array User := #[]
  sessions : Array Session := #[]
  externalIdentities : Array ExternalIdentity := #[]
  oauthGrants : Array OAuthGrant := #[]
  channels : Array Channel := #[]
  channelFolders : Array ChannelFolder := #[]
  subscriptions : Array Subscription := #[]
  defaultChannelIds : Array Nat := #[]
  messages : Array Message := #[]
  topicPrefs : Array TopicPreference := #[]
  userStatuses : Array UserStatus := #[]
  drafts : Array Draft := #[]
  scheduledMessages : Array ScheduledMessage := #[]
  reminders : Array Reminder := #[]
  uploads : Array Upload := #[]
  nextUserId : Nat := 1
  nextChannelId : Nat := 1
  nextMessageId : Nat := 1
  nextDraftId : Nat := 1
  nextScheduledMessageId : Nat := 1
  nextReminderId : Nat := 1
  nextUploadId : Nat := 1
  deriving Inhabited, ToJson, FromJson

namespace ChatState

def user? (state : ChatState) (id : Nat) : Option User :=
  state.users.find? (·.id == id)

def userByEmail? (state : ChatState) (email : String) : Option User :=
  let email := email.trimAscii.toString.toLower
  state.users.find? (fun user => user.email.toLower == email)

def userByExternalIdentity? (state : ChatState) (issuer subject : String) : Option User := do
  let link ← state.externalIdentities.find? fun ext =>
    ext.issuer == issuer && ext.subject == subject
  state.user? link.userId

def externalIdentitiesForUser (state : ChatState) (userId : Nat) : Array ExternalIdentity :=
  state.externalIdentities.filter (·.userId == userId)

def oauthGrant? (state : ChatState) (provider : String) (userId : Nat) : Option OAuthGrant :=
  state.oauthGrants.find? fun g => g.provider == provider && g.userId == userId

def oauthGrantsForUser (state : ChatState) (userId : Nat) : Array OAuthGrant :=
  state.oauthGrants.filter (·.userId == userId)

def session? (state : ChatState) (token : String) (now : Nat) : Option Session :=
  state.sessions.find? fun session =>
    session.token == token && now < session.expiresAt &&
      (state.user? session.userId).any (·.active)

def channel? (state : ChatState) (id : Nat) : Option Channel :=
  state.channels.find? (·.id == id)

def channelByName? (state : ChatState) (name : String) : Option Channel :=
  let name := name.toLower
  state.channels.find? (fun channel => channel.name.toLower == name)

def channelFolder? (state : ChatState) (id : Nat) : Option ChannelFolder :=
  state.channelFolders.find? (·.id == id)

def message? (state : ChatState) (id : Nat) : Option Message :=
  state.messages.find? (·.id == id)

def subscription? (state : ChatState) (userId channelId : Nat) : Option Subscription :=
  state.subscriptions.find? fun subscription =>
    subscription.userId == userId && subscription.channelId == channelId

def topicPref? (state : ChatState) (userId channelId : Nat) (topic : String) :
    Option TopicPreference :=
  let topic := topic.toLower
  state.topicPrefs.find? fun pref =>
    pref.userId == userId && pref.channelId == channelId && pref.topic.toLower == topic

def canReadChannel (state : ChatState) (userId : Nat) (channel : Channel) : Bool :=
  (state.user? userId).any channel.canReadBy

def canReadMessage (state : ChatState) (userId : Nat) (message : Message) : Bool :=
  match message.recipient with
  | .channel channelId =>
    (state.channel? channelId).any fun channel =>
      state.canReadChannel userId channel &&
        (!channel.isPrivate || channel.historyPublicToSubscribers || message.deliveredTo.contains userId ||
          (state.subscription? userId channelId).any (·.historyStartId ≤ message.id))
  | .direct users =>
    (state.user? userId).any (·.active) && (userId == message.senderId || users.contains userId)

/-- Live channel delivery targets subscribers and the sender. Public channel history can also be
fetched separately by eligible users. -/
def messageAudience (state : ChatState) (message : Message) : Array Nat :=
  let liveUserIds := match message.recipient with
    | .channel channelId => (state.channel? channelId).map Channel.subscribers |>.getD #[]
    | .direct users => users
  let liveUserIds := if liveUserIds.contains message.senderId then liveUserIds
    else liveUserIds.push message.senderId
  liveUserIds.filter (fun userId => state.canReadMessage userId message)

/-- New full members join the organization's active default channels at creation. -/
def subscribeToDefaults (state : ChatState) (user : User) : ChatState := Id.run do
  if user.isGuest then return state
  let mut subscriptions := state.subscriptions
  let mut channels := #[]
  for channel in state.channels do
    if state.defaultChannelIds.contains channel.id && !channel.isPrivate && !channel.isArchived &&
        !channel.subscribers.contains user.id then
      let notifications := (channel.settings.getObjValAs? Bool "default_push_notifications").toOption.getD false
      let settings := Json.mkObj (if notifications then [("push_notifications", toJson true)] else [])
      subscriptions := subscriptions.push {
        userId := user.id
        channelId := channel.id
        historyStartId := state.nextMessageId
        settings
      }
      channels := channels.push { channel with subscribers := channel.subscribers.push user.id }
    else
      channels := channels.push channel
  return { state with channels, subscriptions }

end ChatState

structure PendingEvent where
  data : Json
  audience : Option (Array Nat) := none
  localQueueId : Option String := none

def unixSeconds : IO Nat := do
  let time ← Std.Time.Timestamp.now
  return time.toSecondsSinceUnixEpoch.val.toNat

def randomToken (byteCount : USize := 32) : IO String := do
  let digits := "0123456789abcdef".toList.toArray
  let bytes ← IO.getRandomBytes byteCount
  return String.ofList <| bytes.data.toList.flatMap fun byte =>
    [digits[byte.toNat / 16]!, digits[byte.toNat % 16]!]

end Lip
