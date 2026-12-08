import Lip.Api
import Lip.Markdown
import Lip.Preferences
import Lip.Store
import Std.Time

namespace Lip.Messages

open Lean

private def _root_.Option.orApiError (value : Option α) (error : ApiError) :
    Except ApiError α :=
  match value with
  | some result => .ok result
  | none => .error error

private def emptyTopicDisplayName (state : ChatState) : String :=
  (jget state.realmSettings "empty_topic_display_name").getD "general chat"

private def displayTopic (state : ChatState) (allowEmpty : Bool) (value : String) : String :=
  if value.isEmpty && !allowEmpty then emptyTopicDisplayName state else value

private def normalizeTopic (state : ChatState) (value : String) : String :=
  let value := value.trimAscii.toString
  if value == emptyTopicDisplayName state then "" else value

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

private def resolveMention (state : ChatState) (value : String) : Option (Nat × String) := do
  let user ← match Markdown.mentionId value with
    | some id => state.user? id
    | none => state.users.find? (fun user => user.fullName == value)
  return (user.id, user.fullName)

private def render (state : ChatState) (content : String) : String :=
  Markdown.render content (resolveMention state)

private def reactionFields (reaction : Reaction) : List (String × Json) :=
  [("emoji_name", toJson reaction.emojiName), ("emoji_code", toJson reaction.emojiCode),
   ("reaction_type", toJson reaction.reactionType), ("user_id", toJson reaction.userId)]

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

private def isMe (content : String) : Bool := content.startsWith "/me "

def renderedContent (state : ChatState) (content : String) : String :=
  render state (if isMe content then (content.drop 4).toString else content)

private def topicHistoryNames (state : ChatState) (allowEmpty : Bool) (entry : Json) : Json := Id.run do
  let mut entry := entry
  for key in ["prev_topic", "topic"] do
    if let some (topic : String) := jget entry key then
      entry := setField entry key (toJson (displayTopic state allowEmpty topic))
  return entry

private def visibleHistory (state : ChatState) (userId : Nat) (message : Message) : Array Json :=
  -- Earlier versions from a channel outside this user's access are private.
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
     ("content", toJson (if applyMarkdown then renderedContent state message.content else message.content)),
     ("content_type", toJson (if applyMarkdown then "text/html" else "text/x-markdown")),
     ("sender_id", toJson sender.id), ("sender_email", toJson sender.email),
     ("sender_full_name", toJson sender.fullName), ("sender_realm_str", toJson ""),
     ("avatar_url", toJson sender.publicAvatarUrl), ("client", toJson message.client),
     ("timestamp", toJson message.timestamp), ("is_me_message", toJson (isMe message.content)),
     ("reactions", toJson (message.reactions.map (Json.mkObj ∘ reactionFields))),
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
      Json.mkObj [("id", toJson member.id), ("email", toJson member.email), ("full_name", toJson member.fullName)])))]
  if let some edited := message.lastEditTimestamp then
    fields := fields ++ [("last_edit_timestamp", toJson edited)]
  if let some moved := message.lastMovedTimestamp then
    fields := fields ++ [("last_moved_timestamp", toJson moved)]
  let history := visibleHistory state userId message
  if !history.isEmpty then
    fields := fields ++ [("edit_history", toJson (history.map (topicHistoryNames state allowEmptyTopic)))]
  return Json.mkObj fields

private def readMessage (state : ChatState) (userId id : Nat) : Except ApiError Message := do
  let some message := state.message? id | throw (ApiError.badRequest "Invalid message(s)")
  unless state.canReadMessage userId message do
    throw (ApiError.badRequest "Invalid message(s)")
  return message

private def contentValid (content : String) : Except ApiError Unit := do
  require (!content.trimAscii.isEmpty) "Message must not be empty"
  require (content.length <= 10000) "Message is too long"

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

private def canCreateTopic (state : ChatState) (user : User) (channel : Channel)
    (topic : String) : Except ApiError Unit := do
  unless groupPermission user channel.settings "can_create_topic_group" true do
    let topicExists := state.messages.any fun message =>
      message.channelId? == some channel.id && message.topic.toLower == topic.toLower &&
        state.canReadMessage user.id message
    unless topicExists do
      throw (ApiError.forbidden "You do not have permission to create a topic in this channel")

private def requestRecipient (state : ChatState) (req : Request) (user : User) (now : Nat) :
    Except ApiError (Recipient × String) := do
  match req.string "type" with
  | "stream" | "channel" =>
    let raw ← match req.param "stream_id", req.json "to" with
      | some channelId, _ => pure channelId
      | none, some (.arr values) => do
        let #[value] := values | throw (ApiError.badRequest "Expected one channel recipient")
        pure (value.getStr?.toOption.getD (value.getNat?.toOption.map toString |>.getD ""))
      | none, some (.str name) => pure name
      | none, _ => pure (req.string "to")
    let some channel := channelForIdentifier state raw | throw (ApiError.badRequest "Invalid channel")
    canPost state user channel now
    let topic := normalizeTopic state ((req.param "topic" <|> req.param "subject").getD "")
    topicValid state channel topic
    canCreateTopic state user channel topic
    return (.channel channel.id, topic)
  | "private" | "direct" =>
    let raw := req.string "to"
    let names : Array String := match req.json "to" with
      | some (.arr values) => values.map fun value =>
        value.getStr?.toOption.getD ((value.getNat?.toOption.map toString).getD "")
      | some (.str value) => (value.splitOn ",").toArray
      | _ => (raw.splitOn ",").toArray
    require (!names.isEmpty && !names.any (·.trimAscii.isEmpty)) "Message must have recipients"
    require (names.size <= 100) "Too many direct message recipients"
    let ids ← names.mapM fun name => do
      let some recipient := userForIdentifier state name.trimAscii.toString |
        throw (ApiError.badRequest s!"Invalid recipient: {name}")
      require recipient.active s!"Invalid recipient: {name}"
      return recipient.id
    return (.direct (sortedUnique (ids.push user.id)), "")
  | _ => throw (ApiError.badRequest "Invalid message type")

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
def validateSubmission (state : ChatState) (req : Request) (userId now : Nat) :
    Except ApiError (User × Recipient × String × String) := do
  let content := req.string "content"
  contentValid content
  let user ← (state.user? userId).filter (·.active) |>.orApiError ApiError.unauthorized
  let (recipient, topic) ← requestRecipient state req user now
  return (user, recipient, topic, content)

/-- Append a message and its live events to a state being committed by the caller. -/
def submit (state : ChatState) (req : Request) (userId timestamp : Nat) (readBySender : Bool := true) :
    Except ApiError (Nat × ChatState × Array PendingEvent) := do
  let (user, recipient, topic, content) ← validateSubmission state req userId timestamp
  let message : Message := {
    id := state.nextMessageId
    senderId := user.id
    recipient
    topic
    content
    timestamp
    client := req.client
  }
  let audience := state.messageAudience message
  let html := renderedContent state content
  let flags := audience.map fun id =>
    let flags := notificationFlags state message id html
    let senderMuted := (state.user? id).any (Preferences.mutes · user.id)
    { userId := id, flags := if (id == user.id && readBySender) || senderMuted then flags.push "read"
        else flags : UserMessageFlags }
  let message := { message with deliveredTo := audience, flags := flags.filter (!·.flags.isEmpty) }
  let events := audience.map fun id =>
    if id == user.id then deliveryEvent state message id (req.param "local_id") (req.param "queue_id")
    else deliveryEvent state message id
  let state := { state with
    messages := state.messages.push message
    nextMessageId := state.nextMessageId + 1 }
  return (message.id, state, events)

private def send (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let timestamp ← unixSeconds
  store.modify fun state => do
    let (messageId, state, events) ← submit state req user.id timestamp
    return (ok [("id", toJson messageId)], state, events)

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
    | "topic" | "subject" => !isDirect && message.topic.toLower == (normalizeTopic state text).toLower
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
      | "mentioned" => flags.contains "mentioned" || flags.contains "wildcard_mentioned"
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
        (hasUpload || hasLink) &&
          [".png", ".jpg", ".jpeg", ".gif", ".webp", ".svg", ".avif"].any (containsText message.content)
      | "reaction" => !message.reactions.isEmpty
      | _ => false
    | "date" =>
      (parseDate text).any fun date => date <= message.timestamp && message.timestamp < date + 86400
    | _ => false
  if term.negated then !check else check

private def isSharedHistory (terms : Array Term) : Bool :=
  terms.any fun term =>
    !term.negated && ["channel", "channels", "stream", "streams", "with"].contains term.operator

private def matching (state : ChatState) (user : User) (terms : Array Term) : Array Message :=
  let shared := isSharedHistory terms
  state.messages.filter (fun message =>
    state.canReadMessage user.id message &&
      (shared || isDelivered message user.id || !(message.flagsFor user.id).isEmpty) &&
      (!message.channelId?.any (fun id => (state.channel? id).any (·.isArchived)) ||
        terms.any (fun term => ["channel", "stream", "with", "id"].contains term.operator)) &&
      terms.all (termMatches state user.id message))
    |>.qsort (·.id < ·.id)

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
  [("match_content", toJson (highlightText (renderedContent state message.content) words)),
   ("match_subject", toJson (highlightText (Markdown.escapeHtml (displayTopic state allowEmpty message.topic)) words))]

private def includeMarkdown (req : Request) : Bool :=
  (req.param "apply_markdown").isNone || req.bool "apply_markdown"

private def get (req : Request) (state : ChatState) (user : User) (id : Nat) : ApiResult := do
  let message ← readMessage state user.id id
  return ok [("message", responseMessage state user.id message (includeMarkdown req) (req.bool "allow_empty_topic_name"))]

private def list (req : Request) (state : ChatState) (user : User) : ApiResult := do
  let terms ← narrowTerms req
  let allowEmpty := req.bool "allow_empty_topic_name"
  let matched := matching state user terms
  let forIds := (req.param "message_ids").isSome
  let window ← if forIds then do
    let ids ← (req.get "message_ids" : Option (Array Nat)).orApiError (ApiError.badRequest "Invalid message_ids")
    require (ids.size <= 5000) "Too many message IDs"
    let matched := if terms.isEmpty then
        state.messages.filter (state.canReadMessage user.id) |>.qsort (·.id < ·.id)
      else matched
    pure {
      messages := matched.filter (fun message => ids.contains message.id)
      anchor := 0
      foundAnchor := false
      foundOldest := false
      foundNewest := false
    }
  else getWindow state req user matched
  let messages := window.messages.map fun message =>
    let wire := responseMessage state user.id message (includeMarkdown req) allowEmpty
    if terms.any (fun term => term.operator == "search" && !term.negated) then
      (searchHighlights state terms message allowEmpty).foldl (fun wire (key, value) =>
        setField wire key value) wire
    else wire
  let fields := [("messages", toJson messages), ("found_anchor", toJson window.foundAnchor),
    ("found_newest", toJson window.foundNewest), ("found_oldest", toJson window.foundOldest),
    ("history_limited", toJson false)]
  return ok (if forIds then fields else fields ++ [("anchor", toJson window.anchor)])

private def matchesNarrow (req : Request) (state : ChatState) (user : User) : ApiResult := do
  let terms ← narrowTerms req
  let ids ← ((req.get "msg_ids" <|> req.get "message_ids") : Option (Array Nat)).orApiError
    (ApiError.badRequest "Invalid msg_ids")
  let messages := ids.filterMap fun id => do
    let message ← (readMessage state user.id id).toOption
    if terms.all (termMatches state user.id message) then
      some (toString id, Json.mkObj (searchHighlights state terms message true))
    else none
  return ok [("messages", Json.mkObj messages.toList)]

private def activeUser (state : ChatState) (id : Nat) : Except ApiError User :=
  (state.user? id).filter (·.active) |>.orApiError ApiError.unauthorized

private def replaceMessage (state : ChatState) (message : Message) : ChatState :=
  { state with messages := state.messages.map (fun old => if old.id == message.id then message else old) }

private def deletionEvent (message : Message) (audience : Array Nat) : PendingEvent :=
  let channelFields := match message.recipient with
    | .channel id => [("stream_id", toJson id), ("topic", toJson message.topic)]
    | .direct _ => []
  { data := Json.mkObj ([("type", toJson "delete_message"), ("message_id", toJson message.id),
        ("message_ids", toJson #[message.id]), ("message_type", toJson (messageType message))] ++ channelFields)
    audience := some audience }

private def updateHistory (state : ChatState) (before after : Message) (userId timestamp : Nat) : Json :=
  let contentFields := if before.content == after.content then [] else
    [("prev_content", toJson before.content), ("prev_rendered_content", toJson (renderedContent state before.content))]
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
    let audience := state.messageAudience after
    after := { after with deliveredTo := audience, flags := after.flags.filter (audience.contains ·.userId) }
  if before.content != content then
    let rendered := renderedContent state content
    let audience := (state.messageAudience after).filter (isDelivered after)
    after := { after with lastEditTimestamp := some timestamp }
    for userId in audience do
      let keep := after.flagsFor userId |>.filter (fun flag =>
        !["mentioned", "wildcard_mentioned", "stream_wildcard_mentioned", "topic_wildcard_mentioned",
          "has_alert_word"].contains flag)
      after := after.withFlags userId (keep ++ notificationFlags state after userId rendered)
  return { after with
    lastMovedTimestamp := moveTimestamp before after timestamp
    editHistory := #[updateHistory state before after editorId timestamp] ++ before.editHistory }

private def editEvent (state : ChatState) (before after : Message) (userId editorId timestamp : Nat)
    (messageIds : Array Nat) (mode : String) : PendingEvent :=
  let channelFields := before.channelId?.toList.flatMap fun id =>
    [("stream_id", toJson id), ("stream_name", toJson ((state.channel? id).map (·.name) |>.getD "")),
      ("orig_subject", toJson before.topic)]
  let contentFields := if before.content == after.content then [] else
    [("orig_content", toJson before.content), ("orig_rendered_content", toJson (renderedContent state before.content)),
      ("content", toJson after.content), ("rendered_content", toJson (renderedContent state after.content)),
      ("is_me_message", toJson (isMe after.content))]
  let topicFields := if before.topic == after.topic then [] else
    [("subject", toJson after.topic), ("topic", toJson after.topic), ("topic_links", Json.arr #[])]
  let movedFields := if before.recipient == after.recipient then [] else
    [("new_stream_id", toJson after.channelId?)]
  { data := Json.mkObj ([
       ("type", toJson "update_message"), ("user_id", toJson editorId), ("message_id", toJson after.id),
       ("message_ids", toJson messageIds), ("flags", toJson (sharedFlags after userId)),
       ("edit_timestamp", toJson timestamp), ("rendering_only", toJson false), ("propagate_mode", toJson mode)] ++
      channelFields ++ contentFields ++ topicFields ++ movedFields)
    audience := some #[userId] }

private def edit (req : Request) (store : Store) (authenticated : User) (id : Nat) : IO ApiResult := do
  let timestamp ← unixSeconds
  store.modify fun state => do
    let user ← activeUser state authenticated.id
    let old ← readMessage state user.id id
    let content := (req.param "content").getD old.content
    let topic := ((req.param "topic" <|> req.param "subject").map (normalizeTopic state)).getD old.topic
    let mode := (req.param "propagate_mode").getD "change_one"
    require (["change_one", "change_later", "change_all"].contains mode) "Invalid propagate_mode"
    let mut recipient := old.recipient
    if (req.param "content").isSome then
      unless old.senderId == user.id do
        throw (ApiError.forbidden "You do not have permission to edit this message")
      contentValid content
    if let some channelId := old.channelId? then
      let channel ← (state.channel? channelId).orApiError (ApiError.badRequest "Invalid channel")
      if let some target := req.param "stream_id" then
        let channelId ← target.toNat?.orApiError (ApiError.badRequest "Invalid channel")
        let destination ← (state.channel? channelId).orApiError (ApiError.badRequest "Invalid channel")
        canPost state user destination timestamp
        topicValid state destination topic
        canCreateTopic state user destination topic
        if channelId != channel.id then
          unless groupPermission user channel.settings "can_move_messages_out_of_channel_group"
              (user.isModerator || old.senderId == user.id) &&
            groupPermission user destination.settings "can_move_messages_within_channel_group" (!user.isGuest) do
            throw (ApiError.forbidden "You do not have permission to move messages between channels")
        recipient := .channel channelId
      if topic != old.topic then
        if recipient == old.recipient then
          topicValid state channel topic
          canCreateTopic state user channel topic
        unless groupPermission user channel.settings "can_move_messages_within_channel_group" (!user.isGuest) do
          throw (ApiError.forbidden "You do not have permission to move messages in this channel")
    else
      require ((req.param "stream_id").isNone && topic.isEmpty) "Cannot move a direct message"
    let moving := topic != old.topic || recipient != old.recipient
    let editing := content != old.content
    let moveFromHere (message : Message) :=
      moving && state.canReadMessage user.id message && conversation old message &&
        (mode == "change_all" || (mode == "change_later" && message.id >= id))
    let affected := state.messages.filter fun message =>
      (message.id == id && (moving || editing)) || moveFromHere message
    if affected.isEmpty then return (ok [], state, #[])
    let affectedIds := affected.map (·.id)
    let updated := affected.map fun message =>
      let content := if message.id == id then content else message.content
      withEditedMessage state message recipient topic content timestamp user.id
    let anchor := (updated.find? (·.id == id)).getD old
    let oldAudience := state.messageAudience old
    let newAudience := state.messageAudience anchor
    let shared := oldAudience.filter newAudience.contains
    let removed := oldAudience.filter (!newAudience.contains ·)
    let added := newAudience.filter (!oldAudience.contains ·)
    let mut events := shared.map fun userId => editEvent state old anchor userId user.id timestamp affectedIds mode
    if !removed.isEmpty then
      events := events ++ affected.map (deletionEvent · removed)
    for userId in added do
      events := events ++ updated.map (deliveryEvent state · userId)
    let state := updated.foldl replaceMessage state
    return (ok [], state, events)

private def delete (store : Store) (authenticated : User) (id : Nat) : IO ApiResult :=
  store.modify fun state => do
    let user ← activeUser state authenticated.id
    let message ← readMessage state user.id id
    let own := user.id == message.senderId
    let settings := (message.channelId?.bind state.channel?).map (·.settings) |>.getD state.realmSettings
    let allowed := if own then groupPermission user settings "can_delete_own_message_group" true
      else groupPermission user settings "can_delete_any_message_group" user.isModerator
    unless allowed do
      throw (ApiError.forbidden "You do not have permission to delete this message")
    let audience := state.messageAudience message
    let state := { state with messages := state.messages.filter (·.id != id) }
    return (ok [], state, #[deletionEvent message audience])

private def historySnapshot (state : ChatState) (allowEmpty : Bool) (content topic : String)
    (userId timestamp : Nat) : Json :=
  Json.mkObj [("content", toJson content), ("rendered_content", toJson (renderedContent state content)),
    ("topic", toJson (displayTopic state allowEmpty topic)), ("user_id", toJson userId), ("timestamp", toJson timestamp)]

private def history (req : Request) (state : ChatState) (user : User) (id : Nat) : ApiResult := do
  let message ← readMessage state user.id id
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
  return ok [("message_history", toJson records)]

private def validUnicodeCode (code : String) : Bool :=
  !code.isEmpty && code.length <= 96 && (code.splitOn "-").all fun part =>
    !part.isEmpty && part.length <= 6 && part.toList.all (fun c => c.isDigit || "abcdef".contains c)

private def reaction (req : Request) (store : Store) (authenticated : User) (id : Nat)
    (add : Bool) : IO ApiResult :=
  store.modify fun state => do
    let user ← activeUser state authenticated.id
    let message ← readMessage state user.id id
    let name := req.string "emoji_name"
    require (!name.isEmpty && name.length <= 100) "Invalid emoji name"
    let kind := (req.param "reaction_type").getD "unicode_emoji"
    require (["unicode_emoji", "zulip_extra_emoji", "realm_emoji"].contains kind) "Invalid reaction type"
    let knownCode := (Markdown.emoji name).map Prod.fst
    let matchesReaction (entry : Reaction) :=
      entry.userId == user.id && entry.reactionType == kind &&
        (if let some code := req.param "emoji_code" <|> knownCode then entry.emojiCode == code
         else entry.emojiName == name)
    let existing := message.reactions.find? matchesReaction
    let entry ← if add then do
      if existing.isSome then
        throw { code := "REACTION_ALREADY_EXISTS", msg := "Reaction already exists." }
      let code ← (req.param "emoji_code" <|> knownCode).orApiError (ApiError.badRequest "Invalid emoji name")
      let valid := match kind with
        | "unicode_emoji" => validUnicodeCode code
        | "zulip_extra_emoji" => code == "zulip"
        | _ => code.toNat?.isSome
      require valid "Invalid emoji code"
      pure { userId := user.id, emojiName := name, emojiCode := code, reactionType := kind }
    else existing.orApiError (ApiError.badRequest "Reaction does not exist")
    let updated := if add then message.reactions.push entry else message.reactions.filter (!matchesReaction ·)
    let data := Json.mkObj ([("type", toJson "reaction"), ("op", toJson (if add then "add" else "remove")),
      ("message_id", toJson id)] ++ reactionFields entry)
    let event := { data, audience := some (state.messageAudience message) : PendingEvent }
    return (ok [], replaceMessage state { message with reactions := updated }, #[event])

private def messageDetails (state : ChatState) (userId : Nat) (message : Message) : Json :=
  let flags := sharedFlags message userId
  let mentioned := flags.contains "mentioned" || flags.contains "wildcard_mentioned"
  let fields := [("type", toJson (messageType message)), ("mentioned", toJson mentioned)]
  Json.mkObj <| fields ++ match message.recipient with
  | .channel channelId =>
    [("stream_id", toJson channelId), ("topic", toJson message.topic),
     ("unmuted_stream_msg", toJson (!messageMuted state userId message))]
  | .direct recipients => [("user_ids", toJson (directUsers message recipients))]

private def flagEvent (state : ChatState) (userId : Nat) (messages : Array Message)
    (flag operation : String) : Array PendingEvent :=
  if messages.isEmpty then #[] else
    let fields := [("type", toJson "update_message_flags"), ("op", toJson operation),
      ("flag", toJson flag), ("messages", toJson (messages.map (·.id))), ("all", toJson false)]
    let fields := if flag == "read" && operation == "remove" then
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
  state : ChatState
  changed : Array Message
  ignoredChannels : Array Nat

private def changeFlags (state : ChatState) (userId : Nat) (messages : Array Message)
    (flag operation : String) : FlagChange := Id.run do
  let add := operation == "add"
  let mut changes : Std.HashMap Nat Message := {}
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
      changes := changes.insert message.id message
      changed := changed.push message
  let state := { state with messages := state.messages.map (fun message => changes[message.id]?.getD message) }
  return { state, changed, ignoredChannels := sortedUnique ignored }

private def flags (req : Request) (store : Store) (authenticated : User) : IO ApiResult :=
  store.modify fun state => do
    let user ← activeUser state authenticated.id
    let (flag, operation) ← flagName req
    let ids ← (req.get "messages" : Option (Array Nat)).orApiError (ApiError.badRequest "Invalid messages")
    require (ids.size <= 5000) "Too many message IDs"
    let messages := (sortedUnique ids).filterMap fun id => (readMessage state user.id id).toOption
    let change := changeFlags state user.id messages flag operation
    return (ok [("messages", toJson ids), ("ignored_because_not_subscribed_channels", toJson change.ignoredChannels)],
      change.state, flagEvent change.state user.id change.changed flag operation)

private def flagsNarrow (req : Request) (store : Store) (authenticated : User) : IO ApiResult :=
  store.modify fun state => do
    let user ← activeUser state authenticated.id
    let (flag, operation) ← flagName req
    let terms ← narrowTerms req
    let window ← getWindow state req user (matching state user terms)
    let change := changeFlags state user.id window.messages flag operation
    let firstId := (window.messages[0]?).map (·.id)
    let lastId := window.messages.back?.map (·.id)
    let data := ok [("processed_count", toJson window.messages.size), ("updated_count", toJson change.changed.size),
      ("first_processed_id", toJson firstId), ("last_processed_id", toJson lastId),
      ("found_oldest", toJson window.foundOldest), ("found_newest", toJson window.foundNewest),
      ("ignored_because_not_subscribed_channels", toJson change.ignoredChannels)]
    return (data, change.state, flagEvent change.state user.id change.changed flag operation)

private def markRead (req : Request) (store : Store) (authenticated : User) (route : String) :
    IO ApiResult :=
  store.modify fun state => do
    let user ← activeUser state authenticated.id
    let channelId := req.nat "stream_id"
    let topic := normalizeTopic state ((req.param "topic" <|> req.param "subject").getD "")
    if route != "mark_all_as_read" then
      require ((channelId.bind state.channel?).any (state.canReadChannel user.id)) "Invalid channel"
    let messages := state.messages.filter fun message =>
      state.canReadMessage user.id message && isDelivered message user.id &&
        !((message.flagsFor user.id).contains "read") &&
        (route == "mark_all_as_read" || message.channelId? == channelId) &&
        (route != "mark_topic_as_read" || message.topic.toLower == topic.toLower)
    let change := changeFlags state user.id messages "read" "add"
    return (ok [("complete", toJson true), ("marked_read", toJson change.changed.size)],
      change.state, flagEvent change.state user.id change.changed "read" "add")

private def readReceipts (state : ChatState) (user : User) (id : Nat) : ApiResult := do
  let message ← readMessage state user.id id
  let users := (sortedUnique message.deliveredTo).filter fun userId =>
    userId != message.senderId && state.canReadMessage userId message &&
      (state.user? userId).any (fun receiver => (jget receiver.settings "send_read_receipts").getD true) &&
      (message.flagsFor userId).contains "read"
  return ok [("user_ids", toJson users)]

private def renderPreview (req : Request) (state : ChatState) : ApiResult := do
  let content := req.string "content"
  require (content.length <= 10000) "Message is too long"
  return ok [("rendered", toJson (renderedContent state content))]

private def typingEdit (req : Request) (store : Store) (authenticated : User) (id : Nat) : IO ApiResult := do
  let state ← store.read
  let result : Except ApiError PendingEvent := do
    let user ← activeUser state authenticated.id
    let message ← readMessage state user.id id
    require (message.senderId == user.id) "You do not have permission to edit this message"
    let operation := req.string "op"
    require (["start", "stop"].contains operation) "Invalid typing operation"
    let event := Json.mkObj [("type", toJson "typing_edit_message"), ("op", toJson operation),
      ("message_id", toJson id), ("sender_id", toJson user.id)]
    return { data := event, audience := some ((state.messageAudience message).filter (· != user.id)) }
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
  let mut count := 0
  for message in unread do
    let flags := message.flagsFor userId
    let muted := messageMuted state userId message
    if flags.contains "mentioned" || (!muted && flags.contains "wildcard_mentioned") then
      mentions := mentions.push message.id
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
    Json.mkObj [("stream_id", toJson channelId), ("topic", toJson topic), ("unread_message_ids", toJson ids)]
  return Json.mkObj [("pms", toJson pmData), ("huddles", toJson huddleData), ("streams", toJson channelData),
    ("mentions", toJson mentions), ("count", toJson count), ("old_unreads_missing", toJson (decide (allUnread.size > 50000)))]

private def routeId (part : String) (action : Nat → IO ApiResult) : IO (Option ApiResult) := do
  match part.toNat? with
  | some id => return some (← action id)
  | none => return none

def dispatch (req : Request) (store : Store) (user : User) : IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["messages"] => return some (list req (← store.read) user)
  | "POST", ["messages"] => return some (← send req store user)
  | "POST", ["messages", "render"] => return some (renderPreview req (← store.read))
  | "GET", ["messages", "matches_narrow"] => return some (matchesNarrow req (← store.read) user)
  | "POST", ["messages", "flags"] => return some (← flags req store user)
  | "POST", ["messages", "flags", "narrow"] => return some (← flagsNarrow req store user)
  | "GET", ["messages", part, "history"] => routeId part fun id => do return history req (← store.read) user id
  | "GET", ["messages", part, "read_receipts"] => routeId part fun id => do return readReceipts (← store.read) user id
  | "POST", ["messages", part, "reactions"] => routeId part fun id => reaction req store user id true
  | "DELETE", ["messages", part, "reactions"] => routeId part fun id => reaction req store user id false
  | "POST", ["messages", part, "typing"] => routeId part fun id => typingEdit req store user id
  | "GET", ["messages", part] => routeId part fun id => do return get req (← store.read) user id
  | "PATCH", ["messages", part] => routeId part fun id => edit req store user id
  | "DELETE", ["messages", part] => routeId part fun id => delete store user id
  | "POST", [route] =>
    if ["mark_all_as_read", "mark_stream_as_read", "mark_topic_as_read"].contains route then
      return some (← markRead req store user route)
    else return none
  | _, _ => return none

end Lip.Messages
