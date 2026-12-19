import Lip.Api
import Lip.AttachmentPaths
import Lip.Markdown
import Lip.Preferences
import Lip.Store
import LipProto.Avatar
import LipProto.Wire
import Std.Time

namespace Lip.Messages

open Lean Std.Async

private def _root_.Option.orApiError (value : Option α) (error : ApiError) :
    Except ApiError α :=
  match value with
  | some result => .ok result
  | none => .error error

private def displayTopic (state : ChatState) (allowEmpty : Bool) (value : String) : String :=
  if value.isEmpty && !allowEmpty then emptyTopicDisplayName state.realmSettings else value

private def require (condition : Bool) (message : String) : Except ApiError Unit :=
  if condition then .ok () else .error (ApiError.badRequest message)

private def userForIdentifier (state : ChatState) (raw : String) : Option User :=
  (raw.toNat?).bind state.user? <|> state.userByEmail? raw

private def channelForIdentifier (state : ChatState) (raw : String) : Option Channel :=
  (raw.toNat?).bind state.channel? <|> state.channelByName? raw

private def sortedUnique (ids : Array Nat) : Array Nat :=
  ids.toList.eraseDups.toArray.qsort (· < ·)

private def directUsers (message : Message) (recipients : Array Nat) : Array Nat :=
  sortedUnique (recipients.push message.senderId)

private def conversation (a b : Message) : Bool :=
  match a.recipient, b.recipient with
  | .channel aId, .channel bId => aId == bId && a.topic.toLower == b.topic.toLower
  | .direct aIds, .direct bIds => directUsers a aIds == directUsers b bIds
  | _, _ => false

private def reactionJson (reaction : Reaction) : Json :=
  toJson ({
    emoji_name := reaction.emojiName
    emoji_code := reaction.emojiCode
    reaction_type := reaction.reactionType
    user_id := reaction.userId
  } : LipProto.Wire.ReactionWire)

private def messageType (message : Message) : String :=
  match message.recipient with
  | .channel _ => "stream"
  | .direct _ => "private"

private def isDelivered (message : Message) (userId : Nat) : Bool :=
  message.senderId == userId || message.deliveredTo.contains userId

private def sharedFlags (message : Message) (userId : Nat) : Array String :=
  if isDelivered message userId then message.flagsFor userId
  else
    let flags := message.flagsFor userId
    if flags.contains "read" then flags.push "historical" else flags ++ #["read", "historical"]

private def isMentioned (flags : Array String) : Bool :=
  flags.contains "mentioned" || flags.contains "wildcard_mentioned"

private def isMe (content : String) : Bool := content.startsWith "/me "

def renderedContent (state : ChatState) (content : String) : String :=
  Markdown.renderMessage content (resolveMention state)

private def messageHtml (state : ChatState) (message : Message) : String :=
  if !message.renderedContent.isEmpty then message.renderedContent
  else renderedContent state message.content

private def topicHistoryNames (state : ChatState) (allowEmpty : Bool) (entry : Json) : Json := Id.run do
  let mut entry := entry
  for key in ["prev_topic", "topic"] do
    if let some (topic : String) := jget entry key then
      entry := setField entry key (toJson (displayTopic state allowEmpty topic))
  return entry

private def visibleHistory (state : ChatState) (userId : Nat) (message : Message) : Array Json :=
  (message.editHistory.toList.takeWhile fun entry =>
    (jget entry "prev_stream" : Option Nat).all fun streamId =>
      (state.channel? streamId).any fun channel =>
        state.canReadChannel userId channel &&
          (!channel.isPrivate || channel.historyPublicToSubscribers ||
            (state.subscription? userId streamId).any (·.historyStartId <= message.id))).toArray

def responseMessage (state : ChatState) (userId : Nat) (message : Message)
    (applyMarkdown : Bool := true) (allowEmptyTopic : Bool := false) : Json := Id.run do
  let sender := (state.user? message.senderId).getD default
  let mut fields :=
    [("id", toJson message.id), ("type", toJson (messageType message)),
     ("content", toJson (if applyMarkdown then messageHtml state message else message.content)),
     ("content_type", toJson (if applyMarkdown then "text/html" else "text/x-markdown")),
     ("sender_id", toJson sender.id), ("sender_email", toJson sender.email),
     ("sender_full_name", toJson sender.fullName), ("sender_realm_str", toJson ""),
     ("avatar_url", toJson sender.publicAvatarUrl), ("client", toJson message.client),
     ("timestamp", toJson message.timestamp), ("is_me_message", toJson (isMe message.content)),
     ("reactions", toJson (message.reactions.map reactionJson)),
     ("flags", toJson (sharedFlags message userId)), ("submessages", Json.arr #[]),
     ("topic_links", Json.arr #[])]
  match message.recipient with
  | .channel id =>
    let channelName := (state.channel? id).map (·.name) |>.getD ""
    fields := fields ++
      [("stream_id", toJson id), ("display_recipient", toJson channelName),
       ("subject", toJson (displayTopic state allowEmptyTopic message.topic))]
  | .direct recipients =>
    let members := (directUsers message recipients).filterMap state.user?
    fields := fields ++ [("subject", toJson ""), ("display_recipient", toJson (members.map (fun member =>
      ({ id := member.id, email := member.email, full_name := member.fullName } : LipProto.Wire.DirectRecipientWire))))]
  if let some edited := message.lastEditTimestamp then
    fields := fields ++ [("last_edit_timestamp", toJson edited)]
  if let some moved := message.lastMovedTimestamp then
    fields := fields ++ [("last_moved_timestamp", toJson moved)]
  let history := visibleHistory state userId message
  if !history.isEmpty then
    fields := fields ++ [("edit_history", toJson (history.map (topicHistoryNames state allowEmptyTopic)))]
  return Json.mkObj fields

private def checkReadableMessage (state : ChatState) (userId : Nat) (message? : Option Message) :
    Except ApiError Message := do
  let some message := message? | throw (ApiError.badRequest "Invalid message(s)")
  unless state.canReadMessage userId message do
    throw (ApiError.badRequest "Invalid message(s)")
  return message

private def contentValid (content : String) : Except ApiError Unit := do
  require (!content.trimAscii.isEmpty) "Message must not be empty"
  require (content.length <= 10000) "Message is too long"

private def validateNewUploadsInDb (db : DbConn) (state : ChatState) (req : Request)
    (content previous : String) : Async (Except ApiError Unit) := do
  if content == previous || !content.contains '/' then return .ok ()
  let paths := uploadPaths state req.origin content
  if paths.isEmpty then return .ok ()
  let retained := if previous.isEmpty then [] else uploadPaths state req.origin previous
  for path in paths do
    if retained.contains path then continue
    -- The same lookup used by downloads excludes uploads pending deletion.
    if (← Db.getUploadByPath db path).isNone then
      return .error (ApiError.badRequest "Attachment is unavailable")
  return .ok ()

private def topicValid (state : ChatState) (channel : Channel) (topic : String) :
    Except ApiError Unit := do
  require (topic.length <= 60) "Topic is too long"
  let policy : String := (jget channel.settings "topics_policy").getD "inherit"
  let policy := if policy == "inherit" then (jget state.realmSettings "topics_policy").getD "allow_empty_topic" else policy
  if policy == "disable_empty_topic" then
    require (!topic.isEmpty) "A topic is required in this channel"
  if policy == "empty_topic_only" then
    require topic.isEmpty "This channel does not permit topics"

private def groupPermission (user : User) (settings : Json) (key : String)
    (fallback : Bool) : Bool :=
  match (settings.getObjVal? key).toOption with
  | some group => user.inPermissionGroup group
  | none => fallback

private def canPost (state : ChatState) (user : User) (channel : Channel) (now : Nat) :
    Except ApiError Unit := do
  require (state.canReadChannel user.id channel) "Invalid channel"
  require (!channel.isArchived) "Cannot send to an archived channel"
  let legacy : Nat := (jget channel.settings "stream_post_policy").getD 1
  let allowed := match legacy with
    | 2 => user.isAdministrator
    | 3 =>
      let waitingDays : Nat := (jget state.realmSettings "waiting_period_threshold").getD 0
      user.isModerator || (!user.isGuest && user.joinedAt + waitingDays * 86400 <= now)
    | 4 => user.isModerator
    | _ => true
  unless allowed && groupPermission user channel.settings "can_send_message_group" true do
    throw (ApiError.forbidden "You do not have permission to send messages to this channel")

private def canCreateTopicInDb (db : DbConn) (state : ChatState) (user : User)
    (channel : Channel) (topic : String) : Async (Except ApiError Unit) := do
  if groupPermission user channel.settings "can_create_topic_group" true then
    return .ok ()
  let fullHistory := !channel.isPrivate || channel.historyPublicToSubscribers
  let startId := (state.subscription? user.id channel.id).map (·.historyStartId)
  let existsTopic ← Db.checkTopicExists db channel.id topic fullHistory user.id startId
  if existsTopic then return .ok ()
  return .error (ApiError.forbidden "You do not have permission to create a topic in this channel")

private def requestRecipientInDb (db : DbConn) (state : ChatState) (req : Request)
    (user : User) (now : Nat) : Async (Except ApiError (Recipient × String)) := do
  match req.string "type" with
  | "stream" | "channel" =>
    let raw ← match req.param "stream_id", req.json "to" with
      | some channelId, _ => pure channelId
      | none, some (.arr values) =>
        match values with
        | #[value] => pure (value.getStr?.toOption.getD (value.getNat?.toOption.map toString |>.getD ""))
        | _ => return .error (ApiError.badRequest "Expected one channel recipient")
      | none, some (.str name) => pure name
      | none, _ => pure (req.string "to")
    let some channel := channelForIdentifier state raw | return .error (ApiError.badRequest "Invalid channel")
    if let .error err := canPost state user channel now then return .error err
    let topic := normalizeTopic state.realmSettings ((req.param "topic" <|> req.param "subject").getD "")
    if let .error err := topicValid state channel topic then return .error err
    if let .error err := ← canCreateTopicInDb db state user channel topic then return .error err
    return .ok (.channel channel.id, topic)
  | "private" | "direct" =>
    let raw := req.string "to"
    let names : Array String := match req.json "to" with
      | some (.arr values) => values.map fun value =>
        value.getStr?.toOption.getD ((value.getNat?.toOption.map toString).getD "")
      | some (.str value) => (value.splitOn ",").toArray
      | _ => (raw.splitOn ",").toArray
    if names.isEmpty || names.any (·.trimAscii.isEmpty) then
      return .error (ApiError.badRequest "Message must have recipients")
    if names.size > 100 then
      return .error (ApiError.badRequest "Too many direct message recipients")
    let mut ids : Array Nat := #[]
    for name in names do
      let some recipient := userForIdentifier state name.trimAscii.toString
        | return .error (ApiError.badRequest s!"Invalid recipient: {name}")
      unless recipient.active do
        return .error (ApiError.badRequest s!"Invalid recipient: {name}")
      ids := ids.push recipient.id
    return .ok (.direct (sortedUnique (ids.push user.id)), "")
  | _ => return .error (ApiError.badRequest "Invalid message type")

private def mentionFlags (message : Message) (userId : Nat) (html : String) : Array String := Id.run do
  let mut flags := #[]
  if (html.splitOn s!"class=\"user-mention\" data-user-id=\"{userId}\"").length > 1 then
    flags := flags.push "mentioned"
  if message.channelId?.isSome then
    if ["all", "everyone", "channel", "stream"].any (fun name =>
        (html.splitOn s!"data-user-id=\"*\">@{name}</span>").length > 1) then
      flags := flags ++ #["wildcard_mentioned", "stream_wildcard_mentioned"]
    if (html.splitOn "data-user-id=\"*\">@topic</span>").length > 1 then
      flags := flags ++ #["wildcard_mentioned", "topic_wildcard_mentioned"]
  return flags.toList.eraseDups.toArray

private def notificationFlags (state : ChatState) (message : Message) (userId : Nat)
    (html : String) : Array String :=
  let flags := mentionFlags message userId html
  if (state.user? userId).any (fun user => Preferences.hasAlertWord user message.content) then
    flags.push "has_alert_word"
  else flags

private def deliveryEvent (state : ChatState) (message : Message) (userId : Nat)
    (localId : Option String := none) (queueId : Option String := none) : PendingEvent :=
  let fields := [("type", toJson "message"),
    ("message", responseMessage state userId message true true),
    ("flags", toJson (sharedFlags message userId))]
  let fields := if let (some localId, some _) := (localId, queueId) then
      fields ++ [("local_message_id", toJson localId)]
    else fields
  { data := Json.mkObj fields, audience := some #[userId], localQueueId := queueId }

/-- Validate immediate and scheduled submissions with the same access and topic rules. -/
def validateSubmissionInDb (db : DbConn) (state : ChatState) (req : Request) (userId now : Nat)
    (previousContent : String := "") :
    Async (Except ApiError (User × Recipient × String × String)) := do
  let content := req.string "content"
  if let .error err := contentValid content then return .error err
  let some user := (state.user? userId).filter (·.active) | return .error ApiError.unauthorized
  if let .error err := ← validateNewUploadsInDb db state req content previousContent then return .error err
  match ← requestRecipientInDb db state req user now with
  | .error err => return .error err
  | .ok (recipient, topic) => return .ok (user, recipient, topic, content)

/-- Persist a new message with pre-rendered HTML and return its ID and live events. -/
def submitInDb (db : DbConn) (req : Request) (userId timestamp : Nat) (readBySender : Bool := true) :
    Async (Except ApiError (Nat × Array PendingEvent)) := do
  let mut ctx ← Db.loadCoreContext db userId
  let (user, recipient, topic, content) ← match ← validateSubmissionInDb db ctx req userId timestamp with
    | .ok v => pure v
    | .error err => return .error err
  if let .channel cid := recipient then
    if (ctx.channel? cid).any (fun c => c.isPrivate && !c.historyPublicToSubscribers) then
      ctx := { ctx with subscriptions := ← Db.listSubscriptions db }
  let msgId ← Db.allocMessageId db
  let html := renderedContent ctx content
  let baseMsg : Message := {
    id := msgId
    senderId := user.id
    recipient
    topic
    content
    renderedContent := html
    timestamp
    client := req.client
  }
  let audience := ctx.messageAudience baseMsg
  let flags := audience.map fun id =>
    let flags := notificationFlags ctx baseMsg id html
    let senderMuted := (ctx.user? id).any (Preferences.mutes · user.id)
    { userId := id, flags := if (id == user.id && readBySender) || senderMuted then flags.push "read"
        else flags : UserMessageFlags }
  let message := { baseMsg with deliveredTo := audience, flags := flags.filter (!·.flags.isEmpty) }
  Db.upsertMessage db message (storedUploadPaths ctx req.origin content)
  let events := audience.map fun id =>
    if id == user.id then deliveryEvent ctx message id (req.param "local_id") (req.param "queue_id")
    else deliveryEvent ctx message id
  return .ok (message.id, events)

private def send (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let timestamp ← unixSeconds
  store.withEventTx fun db => do
    match ← submitInDb db req user.id timestamp with
    | .error err => return .error err
    | .ok (messageId, events) => return .ok (ok [("id", toJson messageId)], events)

private structure Term where
  operator : String
  operand : Json
  negated : Bool := false

private def decodeTerm (term : Json) : Except ApiError Term := do
  let malformed := ApiError.badRequest "Invalid narrow term"
  if let .arr values := term then
    let operator ← (values[0]?.bind (·.getStr?.toOption)).orApiError malformed
    let operand ← values[1]?.orApiError malformed
    let negated := operator.startsWith "-"
    return { operator := if negated then (operator.drop 1).toString else operator, operand, negated }
  let operator ← (jget term "operator").orApiError malformed
  let operand ← (term.getObjVal? "operand").toOption.orApiError malformed
  return { operator, operand, negated := (jget term "negated").getD false }

private def allowedOperators :=
  ["", "channel", "channels", "stream", "streams", "topic", "subject", "is", "in", "has", "id",
    "near", "with", "search", "sender", "from", "dm", "pm-with", "dm-including",
    "group-pm-with", "mentions", "date"]

private def narrowTerms (req : Request) : Except ApiError (Array Term) := do
  if (req.param "narrow").isNone then
    return #[]
  let some raw := req.json "narrow" | throw (ApiError.badRequest "Invalid narrow")
  if raw == Json.null then return #[]
  let .arr values := raw | throw (ApiError.badRequest "Invalid narrow")
  require (values.size <= 100) "Too many narrow terms"
  let terms ← values.mapM decodeTerm
  for term in terms do
    unless allowedOperators.contains term.operator do
      throw (ApiError.badRequest s!"Unknown narrow operator: {term.operator}")
  return terms

private def operandText (operand : Json) : String :=
  operand.getStr?.toOption.getD (operand.getNat?.toOption.map toString |>.getD "")

private def operandIds (state : ChatState) (operand : Json) : Array Nat :=
  let identifiers := match operand with
    | .arr items => items.map operandText
    | _ => ((operandText operand).splitOn ",").toArray
  identifiers.filterMap fun name =>
    if name == "me" then none else (userForIdentifier state name.trimAscii.toString).map (·.id)

private def containsText (haystack needle : String) : Bool :=
  !needle.isEmpty && (haystack.toLower.splitOn needle.toLower).length > 1

private def topicPolicy (state : ChatState) (userId : Nat) (message : Message) : Nat :=
  (message.channelId?.bind fun id => state.topicPref? userId id message.topic)
    |>.map (·.visibilityPolicy) |>.getD 0

private def messageMuted (state : ChatState) (userId : Nat) (message : Message) : Bool :=
  let policy := topicPolicy state userId message
  policy == 1 || (policy == 0 &&
    (message.channelId?.bind fun id => state.subscription? userId id).any fun sub =>
      (jget sub.settings "is_muted").getD false)

private def parseDate (raw : String) : Option Nat :=
  let zoned := (Std.Time.DateTime.fromISO8601String raw).toOption.map (·.toTimestamp)
  let plain := (Std.Time.PlainDateTime.fromDateTimeString (raw.replace "T" " ")).toOption
    |>.map (·.toTimestampWithZone Std.Time.TimeZone.UTC)
  let date := (Std.Time.PlainDate.fromSQLDateString raw).toOption.map (·.toTimestampWithZone Std.Time.TimeZone.UTC)
  ((zoned <|> plain <|> date).map fun value => value.toSecondsSinceUnixEpoch.val.toNat)

private def searchWords (value : String) : List String :=
  if value.startsWith "\"" && value.endsWith "\"" then
    [(value.drop 1 |>.dropEnd 1).toString]
  else (value.splitOn " ").filter (!·.isEmpty)

private def termMatches (state : ChatState) (userId : Nat) (message : Message) (term : Term) : Bool :=
  let text := operandText term.operand
  let flags := sharedFlags message userId
  let isDirect := message.channelId?.isNone
  let hasLink := containsText message.content "https://" || containsText message.content "http://"
  let hasUpload := containsText message.content "/user_uploads/"
  let check := match term.operator with
    | "" | "search" =>
      (searchWords text).all (fun word => containsText message.content word || containsText message.topic word)
    | "channel" | "stream" =>
      (channelForIdentifier state text).any (some ·.id == message.channelId?)
    | "topic" | "subject" => !isDirect && message.topic.toLower == (normalizeTopic state.realmSettings text).toLower
    | "channels" | "streams" => (message.channelId?.bind state.channel?).any fun channel =>
      match text with
      | "public" => !channel.isPrivate
      | "web-public" => channel.isWebPublic
      | "subscribed" => channel.subscribers.contains userId
      | _ => false
    | "id" => text.toNat? == some message.id
    | "near" => true
    | "with" => (state.message? (text.toNat?.getD 0)).any fun target =>
      state.canReadMessage userId target && conversation message target
    | "sender" | "from" =>
      if text == "me" then message.senderId == userId
      else (userForIdentifier state text).any (·.id == message.senderId)
    | "mentions" =>
      let mentionedId := if text == "me" then some userId else (userForIdentifier state text).map (·.id)
      mentionedId.any (fun id => message.flagsFor id |>.contains "mentioned")
    | "dm" | "pm-with" | "dm-including" | "group-pm-with" =>
      match message.recipient with
      | .channel _ => false
      | .direct recipients =>
        let ids := directUsers message recipients
        let others := operandIds state term.operand
        let target := sortedUnique (others.push userId)
        if term.operator == "dm-including" || term.operator == "group-pm-with" then
          target.all ids.contains && (term.operator != "group-pm-with" || ids.size > 2)
        else ids == target
    | "is" =>
      match text with
      | "dm" | "private" => isDirect
      | "stream" | "channel" => !isDirect
      | "group-dm" => match message.recipient with
        | .channel _ => false
        | .direct recipients => (directUsers message recipients).size > 2
      | "unread" => !flags.contains "read"
      | "mentioned" => isMentioned flags
      | "resolved" => message.topic.startsWith "✔ "
      | "followed" => topicPolicy state userId message == 3
      | "muted" => messageMuted state userId message
      | "alerted" => flags.contains "has_alert_word"
      | "starred" | "collapsed" | "read" => flags.contains text
      | _ => false
    | "in" =>
      match text with
      | "home" => !messageMuted state userId message
      | "all" => true
      | _ => false
    | "has" =>
      match text with
      | "link" => hasLink
      | "attachment" => hasUpload
      | "image" =>
        (hasUpload || hasLink) && LipProto.Avatar.isImageUrl message.content
      | "reaction" => !message.reactions.isEmpty
      | _ => false
    | "date" =>
      (parseDate text).any fun date => date <= message.timestamp && message.timestamp < date + 86400
    | _ => false
  if term.negated then !check else check

private def isSharedHistory (terms : Array Term) : Bool :=
  terms.any fun term =>
    !term.negated && ["channel", "channels", "stream", "streams", "with"].contains term.operator

private def findPositiveTerm (terms : Array Term) (ops : List String) : Option Term :=
  terms.find? fun t => !t.negated && ops.contains t.operator

/-- Use one required substring as a prefilter. Other words may be in a different order
or split across topic and content. An empty search must keep every candidate. -/
private def searchPrefilter (term : Term) : String :=
  (searchWords (operandText term.operand)).head?.getD ""

/-- Narrow the candidates in PostgreSQL before applying exact visibility and search rules. -/
private def queryMatchingInDb (db : DbConn) (ctx : ChatState) (user : User) (terms : Array Term) :
    Async (ChatState × Array Message) := do
  -- Resolve any `with` reference message IDs so `termMatches` can inspect them.
  let withIds := terms.filterMap fun t =>
    if t.operator == "with" then (operandText t.operand).toNat? else none
  let withTargets ← if withIds.isEmpty then pure #[] else Db.listMessagesByIds db (sortedUnique withIds)
  let ctx := { ctx with messages := withTargets }

  let candidates ←
    if let some idTerm := findPositiveTerm terms ["id"] then
      match (operandText idTerm.operand).toNat? with
      | some id =>
        match ← Db.getMessageById db id with
        | some m => pure #[m]
        | none => pure #[]
      | none => pure #[]
    else if let some chTerm := findPositiveTerm terms ["channel", "stream"] then
      match channelForIdentifier ctx (operandText chTerm.operand) with
      | none => pure #[]
      | some ch =>
        if let some topicTerm := findPositiveTerm terms ["topic", "subject"] then
          Db.listMessagesByChannelTopic db ch.id (normalizeTopic ctx.realmSettings (operandText topicTerm.operand))
        else if let some searchTerm := findPositiveTerm terms ["search", ""] then
          Db.listMessagesSearchChannel db ch.id (searchPrefilter searchTerm)
        else
          Db.listMessagesByChannel db ch.id
    else if let some withTerm := findPositiveTerm terms ["with"] then
      match (operandText withTerm.operand).toNat?.bind (fun id => withTargets.find? (·.id == id)) with
      | none => pure #[]
      | some target =>
        match target.recipient with
        | .channel cid => Db.listMessagesByChannelTopic db cid target.topic
        | .direct _ => Db.listMessagesDirectForUser db user.id
    else if let some searchTerm := findPositiveTerm terms ["search", ""] then
      Db.listMessagesSearch db (searchPrefilter searchTerm)
    else if (findPositiveTerm terms ["dm", "pm-with", "dm-including", "group-pm-with"]).isSome ||
        terms.any (fun t => !t.negated && t.operator == "is" &&
          ["dm", "private", "group-dm"].contains (operandText t.operand)) then
      Db.listMessagesDirectForUser db user.id
    else if let some channelsTerm := findPositiveTerm terms ["channels", "streams"] then
      let kind := operandText channelsTerm.operand
      let matchingIds := (ctx.channels.filter fun ch =>
        match kind with
        | "public" => !ch.isPrivate
        | "web-public" => ch.isWebPublic
        | "subscribed" => ch.subscribers.contains user.id
        | _ => false).map (·.id)
      Db.listMessagesByChannelIds db matchingIds
    else if let some senderTerm := findPositiveTerm terms ["sender", "from"] then
      let text := operandText senderTerm.operand
      let sid? := if text == "me" then some user.id else (userForIdentifier ctx text).map (·.id)
      match sid? with
      | some sid => Db.listMessagesBySender db sid
      | none => pure #[]
    else if let some dateTerm := findPositiveTerm terms ["date"] then
      match parseDate (operandText dateTerm.operand) with
      | some startTs => Db.listMessagesByTimeRange db startTs (startTs + 86400)
      | none => pure #[]
    else if terms.any (fun t => !t.negated && t.operator == "has" && operandText t.operand == "reaction") then
      Db.listMessagesWithReactions db
    else
      Db.listMessagesForUser db user.id

  let shared := isSharedHistory terms
  let filtered := candidates.filter (fun message =>
    ctx.canReadMessage user.id message &&
      (shared || isDelivered message user.id || !(message.flagsFor user.id).isEmpty) &&
      (!message.channelId?.any (fun id => (ctx.channel? id).any (·.isArchived)) ||
        terms.any (fun term => ["channel", "stream", "with", "id"].contains term.operator)) &&
      terms.all (termMatches ctx user.id message))
    |>.qsort (·.id < ·.id)
  return (ctx, filtered)

private structure Window where
  messages : Array Message
  anchor : Nat
  foundAnchor : Bool
  foundOldest : Bool
  foundNewest : Bool

private def getWindow (state : ChatState) (req : Request) (user : User) (messages : Array Message) :
    Except ApiError Window := do
  let newest := 10000000000000000
  let anchor ← match (req.param "anchor").getD (if req.bool "use_first_unread_anchor" then "first_unread" else "newest") with
    | "newest" => pure newest
    | "oldest" => pure 0
    | "first_unread" =>
      pure ((messages.find? fun message => !(sharedFlags message user.id).contains "read" &&
        !messageMuted state user.id message).map (·.id) |>.getD newest)
    | "date" => do
      let target ← (parseDate (req.string "anchor_date")).orApiError (ApiError.badRequest "Invalid anchor_date")
      pure ((messages.find? (·.timestamp >= target)).map (·.id) |>.getD
        ((messages.back?).map (·.id) |>.getD newest))
    | value =>
      (value.toInt?.map fun id => min id.toNat newest).orApiError (ApiError.badRequest "Invalid anchor")
  let parseSize (key : String) (fallback : Nat) :=
    match req.param key with
    | some raw => raw.toNat?.orApiError (ApiError.badRequest s!"Invalid {key}")
    | none => .ok fallback
  let before ← parseSize "num_before" 50
  let after ← parseSize "num_after" 0
  let before := min before (max (5000 - after) 2500)
  let after := min after (5000 - before)
  let includeAnchor := (req.param "include_anchor").isNone || req.bool "include_anchor"
  let prior := messages.filter (·.id < anchor)
  let equal := if includeAnchor then messages.filter (·.id == anchor) else #[]
  let later := messages.filter (·.id > anchor)
  return {
    messages := prior.extract (prior.size - before) prior.size ++ equal ++ later.extract 0 after,
    anchor, foundAnchor := !equal.isEmpty, foundOldest := prior.size <= before,
    foundNewest := later.size <= after
  }

private def highlightText (input : String) (words : List String) : String := Id.run do
  let needles := (words.filter (!·.isEmpty)).map fun value =>
    (Markdown.escapeHtml value).toLower.toList
  let mut rest := input.toList
  let mut output := ""
  repeat
    let c :: tail := rest | break
    if c == '<' then
      let tag := rest.takeWhile (· != '>')
      if tag.length < rest.length then
        output := output ++ String.ofList tag ++ ">"
        rest := rest.drop (tag.length + 1)
        continue
    if let some needle := needles.find? (fun chars => (rest.take chars.length).map Char.toLower == chars) then
      output := output ++ "<span class=\"highlight\">" ++ String.ofList (rest.take needle.length) ++ "</span>"
      rest := rest.drop needle.length
      continue
    output := output.push c
    rest := tail
  return output

private def searchHighlights (state : ChatState) (terms : Array Term) (message : Message)
    (allowEmpty : Bool) : List (String × Json) :=
  let words := terms.toList.flatMap fun term =>
    if !term.negated && (term.operator == "search" || term.operator.isEmpty) then
      searchWords (operandText term.operand) else []
  [("match_content", toJson (highlightText (messageHtml state message) words)),
   ("match_subject", toJson (highlightText (Markdown.escapeHtml (displayTopic state allowEmpty message.topic)) words))]

private def includeMarkdown (req : Request) : Bool :=
  (req.param "apply_markdown").isNone || req.bool "apply_markdown"

private def get (req : Request) (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  store.withRead fun db => do
    let ctx ← Db.loadCoreContext db user.id
    let msg? ← Db.getMessageById db id
    match checkReadableMessage ctx user.id msg? with
    | .error err => return .error err
    | .ok message =>
      return .ok (ok [("message", responseMessage ctx user.id message (includeMarkdown req) (req.bool "allow_empty_topic_name"))])

private def pageByteLimit : Nat := 4 * 1024 * 1024

-- If even the anchor cannot fit, omit its unbounded edit history. Keep its
-- identity and current fields ahead of large extras such as reactions and
-- search highlights. The full record remains available by ID.
private def singleMessage (wire : Json) (budget : Nat) : Json := Id.run do
  let .obj fields := wire | return wire
  let mut row := Json.mkObj [("id", wire.getObjValD "id")]
  let mut remaining := budget - row.compress.utf8ByteSize
  let fields := ((fields.erase "id").erase "edit_history").toList
  let (extras, core) := fields.partition fun (key, _) => key == "reactions" || key == "match_content"
  for field in core ++ extras do
    -- Replace the two braces of a one-field object with one comma.
    let bytes := (Json.mkObj [field]).compress.utf8ByteSize - 1
    if bytes <= remaining then
      row := setField row field.1 field.2
      remaining := remaining - bytes
  return row

private def boundedPage (rev : Nat) (window : Window) (forIds : Bool) (serialize : Message → Json) : Json := Id.run do
  let encodePage (rows : Array Json) (oldest newest limited : Bool) :=
    let fields := [("snapshot_rev", toJson rev), ("messages", Json.arr rows), ("found_anchor", toJson window.foundAnchor),
      ("found_newest", toJson newest), ("found_oldest", toJson oldest), ("history_limited", toJson limited)]
    ok (if forIds then fields else fields ++ [("anchor", toJson window.anchor)])
  -- false is the longer encoding. Count the envelope once, then each actual
  -- wire row (including highlights, escaping and UTF-8) and its separator.
  let mut remaining := pageByteLimit - (encodePage #[] false false false).compress.utf8ByteSize
  let page (rows : Array Json) (oldest newest reduced : Bool) :=
    -- For explicit IDs, only missing readable rows count, even if a row lost its edit history.
    encodePage rows oldest newest (if forIds then rows.size < window.messages.size else reduced)
  let split := window.messages.findIdx (·.id >= window.anchor)
  let mut before := #[]
  let mut after := #[]
  for i in [:window.messages.size] do
    -- Start at the anchor, alternate sides, then exhaust the remaining side.
    let older := before.size < split && (before.size < after.size || split + after.size == window.messages.size)
    let idx := if older then split - before.size - 1 else split + after.size
    let row := serialize window.messages[idx]!
    let bytes := row.compress.utf8ByteSize + (if i == 0 then 0 else 1)
    if bytes > remaining then
      if i > 0 then break
      return page #[singleMessage row remaining] (window.foundOldest && idx == 0)
        (window.foundNewest && idx + 1 == window.messages.size) true
    remaining := remaining - bytes
    if older then before := before.push row else after := after.push row
  return page (before.reverse ++ after) (window.foundOldest && before.size == split)
    (window.foundNewest && split + after.size == window.messages.size) false

private def list (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let terms ← match narrowTerms req with
    | .ok t => pure t | .error err => return .error err
  let allowEmpty := req.bool "allow_empty_topic_name"
  let forIds := (req.param "message_ids").isSome
  store.withSnapshotRead fun db rev => do
    let ctx ← Db.loadCoreContext db user.id
    let (ctx, window) ← if forIds then
        let some ids := (req.get "message_ids" : Option (Array Nat))
          | return .error (ApiError.badRequest "Invalid message_ids")
        if ids.size > 5000 then return .error (ApiError.badRequest "Too many message IDs")
        let withIds := terms.filterMap fun t =>
          if t.operator == "with" then (operandText t.operand).toNat? else none
        let withTargets ← if withIds.isEmpty then pure #[] else Db.listMessagesByIds db (sortedUnique withIds)
        let ctx := { ctx with messages := withTargets }
        let byIds ← Db.listMessagesByIds db (sortedUnique ids)
        let matched := if terms.isEmpty then
            byIds.filter (ctx.canReadMessage user.id)
          else
            let shared := isSharedHistory terms
            byIds.filter fun message =>
              ctx.canReadMessage user.id message &&
                (shared || isDelivered message user.id || !(message.flagsFor user.id).isEmpty) &&
                (!message.channelId?.any (fun id => (ctx.channel? id).any (·.isArchived)) ||
                  terms.any (fun term => ["channel", "stream", "with", "id"].contains term.operator)) &&
                terms.all (termMatches ctx user.id message)
        pure (ctx, {
          messages := matched.qsort (·.id < ·.id)
          anchor := 0
          foundAnchor := false
          foundOldest := false
          foundNewest := false
        })
      else
        let (ctx, matched) ← queryMatchingInDb db ctx user terms
        match getWindow ctx req user matched with
        | .error err => return .error err
        | .ok w => pure (ctx, w)
    return .ok <| boundedPage rev window forIds fun message =>
      let wire := responseMessage ctx user.id message (includeMarkdown req) allowEmpty
      if terms.any (fun term => term.operator == "search" && !term.negated) then
        (searchHighlights ctx terms message allowEmpty).foldl (fun wire (key, value) =>
          setField wire key value) wire
      else wire

private def matchesNarrow (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let terms ← match narrowTerms req with
    | .ok t => pure t | .error err => return .error err
  let some ids := ((req.get "msg_ids" <|> req.get "message_ids") : Option (Array Nat))
    | return .error (ApiError.badRequest "Invalid msg_ids")
  store.withRead fun db => do
    let ctx ← Db.loadCoreContext db user.id
    let withIds := terms.filterMap fun t =>
      if t.operator == "with" then (operandText t.operand).toNat? else none
    let allIds := sortedUnique (ids ++ withIds)
    let fetched ← Db.listMessagesByIds db allIds
    let ctx := { ctx with messages := fetched }
    let messages := ids.filterMap fun id => do
      let message ← (checkReadableMessage ctx user.id (fetched.find? (·.id == id))).toOption
      if terms.all (termMatches ctx user.id message) then
        some (toString id, Json.mkObj (searchHighlights ctx terms message true))
      else none
    return .ok (ok [("messages", Json.mkObj messages.toList)])

private def activeUser (state : ChatState) (id : Nat) : Except ApiError User :=
  (state.user? id).filter (·.active) |>.orApiError ApiError.unauthorized

-- Former subscribers still need changes to deliveries they can read.
private def changeAudience (state : ChatState) (message : Message)
    (current : Array Nat := state.messageAudience message) : Array Nat :=
  sortedUnique (current ++ message.deliveredTo.filter (state.canReadMessage · message))

private def deletionEvent (message : Message) (audience : Array Nat) : PendingEvent :=
  let channelFields := match message.recipient with
    | .channel id => [("stream_id", toJson id), ("topic", toJson message.topic)]
    | .direct _ => []
  { data := Json.mkObj ([("type", toJson "delete_message"), ("message_id", toJson message.id),
        ("message_ids", toJson #[message.id]), ("message_type", toJson (messageType message))] ++ channelFields)
    audience := some audience }

private def updateHistory (state : ChatState) (before after : Message) (userId timestamp : Nat) : Json :=
  let contentFields := if before.content == after.content then [] else
    [("prev_content", toJson before.content), ("prev_rendered_content", toJson (messageHtml state before))]
  let topicFields := if before.topic == after.topic then [] else
    [("prev_topic", toJson before.topic), ("topic", toJson after.topic)]
  let streamFields := if before.channelId? == after.channelId? then [] else
    [("prev_stream", toJson before.channelId?), ("stream", toJson after.channelId?)]
  Json.mkObj ([("user_id", toJson userId), ("timestamp", toJson timestamp)] ++ contentFields ++ topicFields ++ streamFields)

private def moveTimestamp (before after : Message) (timestamp : Nat) : Option Nat :=
  let stripResolved (topic : String) :=
    if topic.startsWith "✔ " then (topic.drop 2).toString else topic
  if before.recipient != after.recipient || stripResolved before.topic != stripResolved after.topic then
    some timestamp
  else before.lastMovedTimestamp

private def withEditedMessage (state : ChatState) (before : Message) (recipient : Recipient)
    (topic content : String) (timestamp editorId : Nat) : Message := Id.run do
  let changedChannel := before.recipient != recipient
  let mut after := { before with recipient, topic, content }
  if changedChannel then
    -- A previous delivery in the source channel cannot grant destination history access.
    let audience := state.messageAudience { after with deliveredTo := #[] }
    after := { after with deliveredTo := audience, flags := after.flags.filter (audience.contains ·.userId) }
  if before.content != content then
    let rendered := renderedContent state content
    let audience := (sortedUnique (after.deliveredTo.push after.senderId)).filter (state.canReadMessage · after)
    after := { after with renderedContent := rendered, lastEditTimestamp := some timestamp }
    for userId in audience do
      let keep := after.flagsFor userId |>.filter (fun flag =>
        !["mentioned", "wildcard_mentioned", "stream_wildcard_mentioned", "topic_wildcard_mentioned",
          "has_alert_word"].contains flag)
      after := after.withFlags userId (keep ++ notificationFlags state after userId rendered)
  return { after with
    lastMovedTimestamp := moveTimestamp before after timestamp
    editHistory := #[updateHistory state before after editorId timestamp] ++ before.editHistory }

private def editEvent (state : ChatState) (before after : Message) (userId editorId timestamp : Nat)
    (mode : String) (affectedIds : Option Json) : PendingEvent :=
  let channelFields := before.channelId?.toList.flatMap fun id =>
    [("stream_id", toJson id), ("stream_name", toJson ((state.channel? id).map (·.name) |>.getD "")),
      ("orig_subject", toJson before.topic)]
  let contentFields := if before.content == after.content then [] else
    [("orig_content", toJson before.content), ("orig_rendered_content", toJson (messageHtml state before)),
      ("content", toJson after.content), ("rendered_content", toJson (messageHtml state after)),
      ("is_me_message", toJson (isMe after.content))]
  let topicFields := if before.topic == after.topic then [] else
    [("subject", toJson after.topic), ("topic", toJson after.topic), ("topic_links", Json.arr #[])]
  let streamFields := if before.recipient == after.recipient then [] else
    [("new_stream_id", toJson after.channelId?)]
  let flags := sharedFlags after userId
  let snapshot := if !streamFields.isEmpty || !topicFields.isEmpty then
      [("message", responseMessage state userId after true true)]
    else if isMentioned flags && !isMentioned (sharedFlags before userId) then
      -- A newly mentioned recipient may have no cached row. Only send the current message.
      [("message", responseMessage state userId { after with editHistory := #[] } true true)]
    else []
  { data := Json.mkObj ([
       ("type", toJson "update_message"), ("user_id", toJson editorId), ("message_id", toJson after.id),
       ("message_ids", toJson #[after.id]), ("flags", toJson flags),
       ("edit_timestamp", toJson timestamp), ("rendering_only", toJson false), ("propagate_mode", toJson mode)] ++
      affectedIds.toList.map (fun ids => ("affected_message_ids", ids)) ++
      channelFields ++ contentFields ++ topicFields ++ streamFields ++ snapshot)
    audience := some #[userId] }

private def edit (req : Request) (store : Store) (authenticated : User) (id : Nat) : IO ApiResult := do
  let timestamp ← unixSeconds
  let result ← store.withEventTxRev fun db => do
    let mut state ← Db.loadCoreContext db authenticated.id
    let user ← match activeUser state authenticated.id with
      | .ok u => pure u | .error err => return .error err
    let old? ← Db.getMessageForUpdate db id
    let old ← match checkReadableMessage state user.id old? with
      | .ok m => pure m | .error err => return .error err
    let content := (req.param "content").getD old.content
    let topic := ((req.param "topic" <|> req.param "subject").map (normalizeTopic state.realmSettings)).getD old.topic
    let mode := (req.param "propagate_mode").getD "change_one"
    unless ["change_one", "change_later", "change_all"].contains mode do
      return .error (ApiError.badRequest "Invalid propagate_mode")
    if (req.param "content").isSome then
      unless old.senderId == user.id do
        return .error (ApiError.forbidden "You do not have permission to edit this message")
      if let .error err := contentValid content then return .error err
      if let .error err := ← validateNewUploadsInDb db state req content old.content then return .error err
    let mut recipient := old.recipient
    let mut affected := #[old]
    if let some channelId := old.channelId? then
      let some channel := state.channel? channelId | return .error (ApiError.badRequest "Invalid channel")
      let destination ← if let some target := req.param "stream_id" then
        let some destination := target.toNat?.bind state.channel?
          | return .error (ApiError.badRequest "Invalid channel")
        if let .error err := canPost state user destination timestamp then return .error err
        pure destination
      else pure channel
      recipient := .channel destination.id
      if topic != old.topic || destination.id != channelId then
        if let .error err := topicValid state destination topic then return .error err
        if let .error err := ← canCreateTopicInDb db state user destination topic then return .error err
        if mode != "change_one" then
          let topicMsgs ← Db.listMessagesByChannelTopic db channelId old.topic
          affected := topicMsgs.filter fun message =>
            state.canReadMessage user.id message && conversation old message &&
              (mode == "change_all" || message.id >= id)
        -- Authorize the entire move before writing any part of it.
        for message in affected do
          if destination.id != channelId then
            unless groupPermission user channel.settings "can_move_messages_out_of_channel_group"
                (user.isModerator || message.senderId == user.id) &&
              groupPermission user destination.settings "can_move_messages_within_channel_group" (!user.isGuest) do
              return .error (ApiError.forbidden "You do not have permission to move messages between channels")
          if topic != message.topic then
            unless groupPermission user channel.settings "can_move_messages_within_channel_group" (!user.isGuest) do
              return .error (ApiError.forbidden "You do not have permission to move messages in this channel")
    else
      unless (req.param "stream_id").isNone && topic.isEmpty do
        return .error (ApiError.badRequest "Cannot move a direct message")
    let destination := match recipient with | .channel cid => some cid | .direct _ => none
    let moving := topic != old.topic || recipient != old.recipient
    let editing := content != old.content
    if !moving && !editing then
      if (req.param "topic" <|> req.param "subject").isSome then
        return .error (ApiError.badRequest "Message is already in this topic")
      return .ok (destination, #[])
    -- Move snapshots also check every previous channel in the recipient's visible history.
    let restricted (cid : Option Nat) :=
      (cid.bind state.channel?).any (fun c => c.isPrivate && !c.historyPublicToSubscribers)
    if restricted old.channelId? || restricted destination ||
        (moving && affected.any fun m => m.editHistory.any fun entry => restricted (jget entry "prev_stream")) then
      state := { state with subscriptions := ← Db.listSubscriptions db }
    let mut events := #[]
    let mut affectedIds : Std.HashMap Nat Json := {}
    for message in affected do
      let content := if message.id == id then content else message.content
      let updated := withEditedMessage state message recipient topic content timestamp user.id
      let paths := if content == message.content then none else storedUploadPaths state req.origin content
      Db.upsertMessage db updated paths
      let oldAudience := state.messageAudience message
      let previous := changeAudience state message oldAudience
      let sameChannel := message.recipient == updated.recipient
      let newAudience := if sameChannel then previous else state.messageAudience updated
      let removed := previous.filter (!newAudience.contains ·)
      if !removed.isEmpty then
        events := events.push (deletionEvent message removed)
      for userId in newAudience do
        if sameChannel || oldAudience.contains userId then
          -- Share the move's IDs across snapshots without exposing restricted history.
          if mode == "change_all" && !affectedIds.contains userId then
            let visible := affected.filter fun m =>
              state.canReadMessage userId m &&
                (sameChannel || state.canReadMessage userId { m with recipient, deliveredTo := #[] })
            affectedIds := affectedIds.insert userId (toJson (visible.map (·.id)))
          events := events.push (editEvent state message updated userId user.id timestamp mode affectedIds[userId]?)
        else
          events := events.push (deliveryEvent state updated userId)
    return .ok (destination, events)
  return result.map fun (destination, rev) =>
    ok ([("rev", toJson rev)] ++ destination.toList.map (fun sid => ("stream_id", toJson sid)))

private def delete (store : Store) (authenticated : User) (id : Nat) : IO ApiResult :=
  store.withEventTx fun db => do
    let mut state ← Db.loadCoreContext db authenticated.id
    let user ← match activeUser state authenticated.id with
      | .ok u => pure u | .error err => return .error err
    let msg? ← Db.getMessageForUpdate db id
    let message ← match checkReadableMessage state user.id msg? with
      | .ok m => pure m | .error err => return .error err
    let own := user.id == message.senderId
    let settings := (message.channelId?.bind state.channel?).map (·.settings) |>.getD state.realmSettings
    let allowed := if own then groupPermission user settings "can_delete_own_message_group" true
      else groupPermission user settings "can_delete_any_message_group" user.isModerator
    unless allowed do
      return .error (ApiError.forbidden "You do not have permission to delete this message")
    if message.channelId?.bind state.channel? |>.any (fun c => c.isPrivate && !c.historyPublicToSubscribers) then
      state := { state with subscriptions := ← Db.listSubscriptions db }
    let audience := changeAudience state message
    Db.deleteMessage db id
    return .ok (ok [], #[deletionEvent message audience])

private def historySnapshot (state : ChatState) (allowEmpty : Bool) (content topic : String)
    (userId timestamp : Nat) : Json :=
  Json.mkObj [("content", toJson content), ("rendered_content", toJson (renderedContent state content)),
    ("topic", toJson (displayTopic state allowEmpty topic)), ("user_id", toJson userId), ("timestamp", toJson timestamp)]

private def history (req : Request) (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  store.withRead fun db => do
    let state ← Db.loadCoreContext db user.id
    let msg? ← Db.getMessageById db id
    let message ← match checkReadableMessage state user.id msg? with
      | .ok m => pure m | .error err => return .error err
    let allowEmpty := req.bool "allow_empty_topic_name"
    let mut content := message.content
    let mut topic := message.topic
    let mut records := []
    let rawHistory := visibleHistory state user.id message
    for entry in rawHistory do
      let userId := (jget entry "user_id").getD message.senderId
      let timestamp := (jget entry "timestamp").getD message.timestamp
      let mut record := historySnapshot state allowEmpty content topic userId timestamp
      if let some (previous : String) := jget entry "prev_content" then
        let previousRendered := renderedContent state previous
        let diff := "<div class=\"previous-message\">" ++ previousRendered ++ "</div>" ++
          "<div class=\"edited-message\">" ++ renderedContent state content ++ "</div>"
        record := setField (setField (setField record "prev_content" (toJson previous))
          "prev_rendered_content" (toJson previousRendered)) "content_html_diff" (toJson diff)
        content := previous
      if let some (previous : String) := jget entry "prev_topic" then
        record := setField record "prev_topic" (toJson (displayTopic state allowEmpty previous))
        topic := previous
      for key in ["stream", "prev_stream"] do
        if let .ok value := entry.getObjVal? key then
          record := setField record key value
      records := record :: records
    if rawHistory.size == message.editHistory.size then
      let original := historySnapshot state allowEmpty content topic message.senderId message.timestamp
      records := original :: records
    else if records.isEmpty then
      records := [historySnapshot state allowEmpty content topic message.senderId
        (message.lastMovedTimestamp.getD message.timestamp)]
    return .ok (ok [("message_history", toJson records)])

private def validUnicodeCode (code : String) : Bool :=
  !code.isEmpty && code.length <= 96 && (code.splitOn "-").all fun part =>
    !part.isEmpty && part.length <= 6 && part.toList.all (fun c => c.isDigit || "abcdef".contains c)

private def reaction (req : Request) (store : Store) (authenticated : User) (id : Nat)
    (add : Bool) : IO ApiResult :=
  store.withEventTx fun db => do
    let mut state ← Db.loadCoreContext db authenticated.id
    let user ← match activeUser state authenticated.id with
      | .ok u => pure u | .error err => return .error err
    let msg? ← Db.getMessageForUpdate db id
    let message ← match checkReadableMessage state user.id msg? with
      | .ok m => pure m | .error err => return .error err
    let name := req.string "emoji_name"
    unless !name.isEmpty && name.length <= 100 do return .error (ApiError.badRequest "Invalid emoji name")
    let kind := (req.param "reaction_type").getD "unicode_emoji"
    unless ["unicode_emoji", "zulip_extra_emoji", "realm_emoji"].contains kind do
      return .error (ApiError.badRequest "Invalid reaction type")
    let knownCode := (Markdown.emoji name).map Prod.fst
    let matchesReaction (entry : Reaction) :=
      entry.userId == user.id && entry.reactionType == kind &&
        (if let some code := req.param "emoji_code" <|> knownCode then entry.emojiCode == code
         else entry.emojiName == name)
    let existing := message.reactions.find? matchesReaction
    let entry ← if add then
        if existing.isSome then
          return .error { code := "REACTION_ALREADY_EXISTS", msg := "Reaction already exists." }
        let some code := req.param "emoji_code" <|> knownCode
          | return .error (ApiError.badRequest "Invalid emoji name")
        let valid := match kind with
          | "unicode_emoji" => validUnicodeCode code
          | "zulip_extra_emoji" => code == "zulip"
          | _ => code.toNat?.isSome
        unless valid do return .error (ApiError.badRequest "Invalid emoji code")
        pure { userId := user.id, emojiName := name, emojiCode := code, reactionType := kind }
      else
        match existing with
        | some e => pure e
        | none => return .error (ApiError.badRequest "Reaction does not exist")
    let updated := if add then message.reactions.push entry else message.reactions.filter (!matchesReaction ·)
    let nextMsg := { message with reactions := updated }
    Db.upsertMessage db nextMsg
    if message.channelId?.bind state.channel? |>.any (fun c => c.isPrivate && !c.historyPublicToSubscribers) then
      state := { state with subscriptions := ← Db.listSubscriptions db }
    let data := (Json.mkObj [("type", toJson "reaction"), ("op", toJson (if add then "add" else "remove")),
      ("message_id", toJson id)]).mergeObj (reactionJson entry)
    let event := { data, audience := some (changeAudience state nextMsg) : PendingEvent }
    return .ok (ok [], #[event])

private def messageDetails (state : ChatState) (userId : Nat) (message : Message) : Json :=
  let flags := sharedFlags message userId
  let fields := [("type", toJson (messageType message)), ("mentioned", toJson (flags.contains "mentioned"))]
  Json.mkObj <| fields ++ match message.recipient with
  | .channel channelId =>
    [("stream_id", toJson channelId), ("topic", toJson message.topic),
     ("wildcard_mentioned", toJson (flags.contains "wildcard_mentioned")),
     ("unmuted_stream_msg", toJson (!messageMuted state userId message))]
  | .direct recipients => [("user_ids", toJson (directUsers message recipients))]

private def flagEvent (state : ChatState) (userId : Nat) (messages : Array Message)
    (flag operation : String) : Array PendingEvent :=
  if messages.isEmpty then #[] else
    let fields := [("type", toJson "update_message_flags"), ("op", toJson operation),
      ("flag", toJson flag), ("messages", toJson (messages.map (·.id))), ("all", toJson false)]
    let fields := if flag == "starred" || (flag == "read" && operation == "remove") then
      let details := Json.mkObj <| messages.toList.map (fun message =>
        (toString message.id, messageDetails state userId message))
      fields ++ [("message_details", details)]
    else fields
    #[{ data := Json.mkObj fields, audience := some #[userId] }]

private def flagName (req : Request) : Except ApiError (String × String) := do
  let flag := req.string "flag"
  let operation := req.string "op"
  require (["read", "starred", "collapsed", "hide_link_previews"].contains flag) "Invalid flag"
  require (["add", "remove"].contains operation) "Invalid flag operation"
  return (flag, operation)

private structure FlagChange where
  changed : Array Message
  ignoredChannels : Array Nat

private def computeFlagChanges (state : ChatState) (userId : Nat) (messages : Array Message)
    (flag operation : String) : FlagChange := Id.run do
  let add := operation == "add"
  let mut changed := #[]
  let mut ignored := #[]
  for message in messages do
    let flags := sharedFlags message userId
    if flag == "read" && !add then
      if let some channel := message.channelId?.bind state.channel? then
        if !channel.subscribers.contains userId then
          ignored := ignored.push channel.id
          continue
    if flags.contains flag != add then
      let oldFlags := message.flagsFor userId
      let new := if add then oldFlags.push flag else oldFlags.filter (· != flag)
      let message := if flag == "read" && !add && !isDelivered message userId then
        { message with deliveredTo := message.deliveredTo.push userId } else message
      let message := message.withFlags userId new
      changed := changed.push message
  return { changed, ignoredChannels := sortedUnique ignored }

private def flags (req : Request) (store : Store) (authenticated : User) : IO ApiResult := do
  let (flag, operation) ← match flagName req with
    | .ok pair => pure pair | .error err => return .error err
  let some ids := (req.get "messages" : Option (Array Nat))
    | return .error (ApiError.badRequest "Invalid messages")
  if ids.size > 5000 then return .error (ApiError.badRequest "Too many message IDs")
  store.withEventTx fun db => do
    let state ← Db.loadCoreContext db authenticated.id
    let user ← match activeUser state authenticated.id with
      | .ok u => pure u | .error err => return .error err
    let fetched ← Db.listMessagesByIds db (sortedUnique ids)
    let messages := fetched.filter (state.canReadMessage user.id)
    let change := computeFlagChanges state user.id messages flag operation
    for m in change.changed do
      Db.upsertMessage db m
    return .ok (ok [("messages", toJson ids), ("ignored_because_not_subscribed_channels", toJson change.ignoredChannels)],
      flagEvent state user.id change.changed flag operation)

private def flagsNarrow (req : Request) (store : Store) (authenticated : User) : IO ApiResult := do
  let (flag, operation) ← match flagName req with
    | .ok pair => pure pair | .error err => return .error err
  let terms ← match narrowTerms req with
    | .ok t => pure t | .error err => return .error err
  store.withEventTx fun db => do
    let ctx ← Db.loadCoreContext db authenticated.id
    let user ← match activeUser ctx authenticated.id with
      | .ok u => pure u | .error err => return .error err
    let (ctx, matched) ← queryMatchingInDb db ctx user terms
    let window ← match getWindow ctx req user matched with
      | .ok w => pure w | .error err => return .error err
    let change := computeFlagChanges ctx user.id window.messages flag operation
    for m in change.changed do
      Db.upsertMessage db m
    let firstId := (window.messages[0]?).map (·.id)
    let lastId := window.messages.back?.map (·.id)
    let data := ok [("processed_count", toJson window.messages.size), ("updated_count", toJson change.changed.size),
      ("first_processed_id", toJson firstId), ("last_processed_id", toJson lastId),
      ("found_oldest", toJson window.foundOldest), ("found_newest", toJson window.foundNewest),
      ("ignored_because_not_subscribed_channels", toJson change.ignoredChannels)]
    return .ok (data, flagEvent ctx user.id change.changed flag operation)

private def markRead (req : Request) (store : Store) (authenticated : User) (route : String) :
    IO ApiResult :=
  store.withEventTx fun db => do
    let state ← Db.loadCoreContext db authenticated.id
    let user ← match activeUser state authenticated.id with
      | .ok u => pure u | .error err => return .error err
    let channelId := req.nat "stream_id"
    let topic := normalizeTopic state.realmSettings ((req.param "topic" <|> req.param "subject").getD "")
    let candidates ←
      if route == "mark_all_as_read" then
        Db.listMessagesForUser db user.id
      else
        let some cid := channelId | return .error (ApiError.badRequest "Invalid channel")
        unless (state.channel? cid).any (state.canReadChannel user.id) do
          return .error (ApiError.badRequest "Invalid channel")
        if route == "mark_topic_as_read" then
          Db.listMessagesByChannelTopic db cid topic
        else
          Db.listMessagesByChannel db cid
    let messages := candidates.filter fun message =>
      state.canReadMessage user.id message && isDelivered message user.id &&
        !((message.flagsFor user.id).contains "read")
    let change := computeFlagChanges state user.id messages "read" "add"
    for m in change.changed do
      Db.upsertMessage db m
    return .ok (ok [("complete", toJson true), ("marked_read", toJson change.changed.size)],
      flagEvent state user.id change.changed "read" "add")

private def readReceipts (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  store.withRead fun db => do
    let mut state ← Db.loadCoreContext db user.id
    let msg? ← Db.getMessageById db id
    let message ← match checkReadableMessage state user.id msg? with
      | .ok m => pure m | .error err => return .error err
    if message.channelId?.bind state.channel? |>.any (fun c => c.isPrivate && !c.historyPublicToSubscribers) then
      state := { state with subscriptions := ← Db.listSubscriptions db }
    let users := (sortedUnique message.deliveredTo).filter fun userId =>
      userId != message.senderId && state.canReadMessage userId message &&
        (state.user? userId).any (fun receiver => (jget receiver.settings "send_read_receipts").getD true) &&
        (message.flagsFor userId).contains "read"
    return .ok (ok [("user_ids", toJson users)])

private def renderPreview (req : Request) (store : Store) : IO ApiResult := do
  let content := req.string "content"
  if content.length > 10000 then return .error (ApiError.badRequest "Message is too long")
  let users ← store.withReadIO Db.listUsers
  return .ok (ok [("rendered", toJson (renderedContent { users } content))])

private def typingEdit (req : Request) (store : Store) (authenticated : User) (id : Nat) : IO ApiResult := do
  let result ← store.withRead fun db => do
    let mut state ← Db.loadCoreContext db authenticated.id
    let user ← match activeUser state authenticated.id with
      | .ok u => pure u | .error err => return .error err
    let msg? ← Db.getMessageById db id
    let message ← match checkReadableMessage state user.id msg? with
      | .ok m => pure m | .error err => return .error err
    unless message.senderId == user.id do
      return .error (ApiError.badRequest "You do not have permission to edit this message")
    let operation := req.string "op"
    unless ["start", "stop"].contains operation do
      return .error (ApiError.badRequest "Invalid typing operation")
    if message.channelId?.bind state.channel? |>.any (fun c => c.isPrivate && !c.historyPublicToSubscribers) then
      state := { state with subscriptions := ← Db.listSubscriptions db }
    let event := Json.mkObj [("type", toJson "typing_edit_message"), ("op", toJson operation),
      ("message_id", toJson id), ("sender_id", toJson user.id)]
    return .ok { data := event, audience := some ((state.messageAudience message).filter (· != user.id)) }
  match result with
  | .error err => return .error err
  | .ok event =>
    store.publish #[event]
    return .ok (ok [])

def unreadState (state : ChatState) (userId : Nat) (allowEmpty : Bool := true) : Json := Id.run do
  let allUnread := (state.messages.filter fun message =>
    state.canReadMessage userId message && isDelivered message userId &&
      !(message.flagsFor userId).contains "read").qsort (·.id < ·.id)
  let unread := allUnread.extract (allUnread.size - 50000) allUnread.size
  let mut pms : Std.HashMap Nat (Array Nat) := {}
  let mut huddles : Std.HashMap String (Array Nat) := {}
  let mut channels : Std.HashMap (Nat × String) (String × Array Nat) := {}
  let mut mentions := #[]
  -- Keep wildcard-only IDs available for mute changes before history is loaded.
  let mut wildcards : Std.HashSet Nat := {}
  let mut count := 0
  for message in unread do
    let flags := message.flagsFor userId
    let muted := messageMuted state userId message
    if flags.contains "mentioned" || (!muted && flags.contains "wildcard_mentioned") then
      mentions := mentions.push message.id
    if flags.contains "wildcard_mentioned" && !flags.contains "mentioned" then
      wildcards := wildcards.insert message.id
    if !muted then count := count + 1
    match message.recipient with
    | .channel channelId =>
      let key := (channelId, message.topic.toLower)
      let ids := channels[key]?.map Prod.snd |>.getD #[]
      channels := channels.insert key (displayTopic state allowEmpty message.topic, ids.push message.id)
    | .direct recipients =>
      let users := directUsers message recipients
      if users.size <= 2 then
        let peer := (users.find? (· != userId)).getD userId
        pms := pms.insert peer ((pms[peer]?.getD #[]).push message.id)
      else
        let group := String.intercalate "," (users.toList.map toString)
        huddles := huddles.insert group ((huddles[group]?.getD #[]).push message.id)
  let pmData := (pms.toArray.qsort (·.1 < ·.1)).map fun (id, ids) =>
    Json.mkObj [("other_user_id", toJson id), ("sender_id", toJson id), ("unread_message_ids", toJson ids)]
  let huddleData := (huddles.toArray.qsort (·.1 < ·.1)).map fun (group, ids) =>
    Json.mkObj [("user_ids_string", toJson group), ("unread_message_ids", toJson ids)]
  let channelData := channels.toArray.map fun ((channelId, _), (topic, ids)) =>
    Json.mkObj [("stream_id", toJson channelId), ("topic", toJson topic), ("unread_message_ids", toJson ids),
      ("wildcard_mention_ids", toJson (ids.filter wildcards.contains))]
  return Json.mkObj [("pms", toJson pmData), ("huddles", toJson huddleData), ("streams", toJson channelData),
    ("mentions", toJson mentions), ("count", toJson count), ("old_unreads_missing", toJson (decide (allUnread.size > 50000)))]

private def routeId (part : String) (action : Nat → IO ApiResult) : IO (Option ApiResult) := do
  match part.toNat? with
  | some id => return some (← action id)
  | none => return none

def dispatch (req : Request) (store : Store) (user : User) : IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["messages"] => return some (← list req store user)
  | "POST", ["messages"] => return some (← send req store user)
  | "POST", ["messages", "render"] => return some (← renderPreview req store)
  | "GET", ["messages", "matches_narrow"] => return some (← matchesNarrow req store user)
  | "POST", ["messages", "flags"] => return some (← flags req store user)
  | "POST", ["messages", "flags", "narrow"] => return some (← flagsNarrow req store user)
  | "GET", ["messages", part, "history"] => routeId part (history req store user)
  | "GET", ["messages", part, "read_receipts"] => routeId part (readReceipts store user)
  | "POST", ["messages", part, "reactions"] => routeId part fun id => reaction req store user id true
  | "DELETE", ["messages", part, "reactions"] => routeId part fun id => reaction req store user id false
  | "POST", ["messages", part, "typing"] => routeId part (typingEdit req store user)
  | "GET", ["messages", part] => routeId part (get req store user)
  | "PATCH", ["messages", part] => routeId part (edit req store user)
  | "DELETE", ["messages", part] => routeId part (delete store user)
  | "POST", [route] =>
    if ["mark_all_as_read", "mark_stream_as_read", "mark_topic_as_read"].contains route then
      return some (← markRead req store user route)
    else return none
  | _, _ => return none

end Lip.Messages
