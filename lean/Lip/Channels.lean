import Lip.Api
import Lip.Markdown
import Lip.Store
import Std.Data.HashMap

namespace Lip.Channels

open Lean

private def _root_.Option.toChannelResult (value : Option α) (error : ApiError) : Except ApiError α :=
  match value with
  | some result => .ok result
  | none => .error error

private def boolParam (req : Request) (key : String) (fallback : Bool) : Bool :=
  if (req.param key).isSome then req.bool key else fallback

private def field (object : Json) (key : String) (fallback : Json) : Json :=
  (object.getObjVal? key).toOption.getD fallback

private def permissionDefaults : List (String × Nat) :=
  [("can_add_subscribers_group", 2), ("can_create_topic_group", 3),
    ("can_delete_any_message_group", 2), ("can_delete_own_message_group", 2),
    ("can_move_messages_out_of_channel_group", 2), ("can_move_messages_within_channel_group", 2),
    ("can_remove_subscribers_group", 7), ("can_resolve_topics_group", 2),
    ("can_send_message_group", 3), ("can_subscribe_group", 2)]

private def creatorGroup (channel : Channel) : Json :=
  Json.mkObj [("direct_members", toJson #[channel.creatorId]), ("direct_subgroups", .arr #[])]

private def channelPermission (channel : Channel) (name : String) (fallback : Nat) : Json :=
  field channel.settings name (toJson fallback)

private def canAdminister (user : User) (channel : Channel) : Bool :=
  user.isAdministrator ||
    user.inPermissionGroup (field channel.settings "can_administer_channel_group" (creatorGroup channel))

private def canSee (user : User) (channel : Channel) : Bool :=
  channel.canReadBy user ||
    user.inPermissionGroup (channelPermission channel "can_subscribe_group" 2) ||
    user.inPermissionGroup (channelPermission channel "can_add_subscribers_group" 2) ||
    user.inPermissionGroup (field channel.settings "can_administer_channel_group" (creatorGroup channel))

def canSeeChannel (state : ChatState) (user : User) (channel : Channel) : Bool :=
  (state.user? user.id).any (fun current => canSee current channel)

private def visibleUsers (state : ChatState) (channel : Channel) : Array Nat :=
  (state.users.filter (fun user => canSee user channel)).map (·.id)

private def subscribers (state : ChatState) (channel : Channel) : Array Nat :=
  channel.subscribers.filter fun id => (state.user? id).any (·.active)

private def recentlyActive (state : ChatState) (channel : Channel) : Bool :=
  !channel.isArchived &&
    (state.messages.any (fun message => message.channelId? == some channel.id) ||
      channel.createdAt != 0)

def channelJson (state : ChatState) (channel : Channel) : Json :=
  let firstMessage := state.messages.find? (fun message => message.channelId? == some channel.id)
  let policy : Nat := match jget channel.settings "can_send_message_group" with
    | some 7 => 2
    | some 5 => 3
    | some 6 => 4
    | _ => 1
  Json.mkObj <| (permissionDefaults.map fun (key, value) => (key, channelPermission channel key value)) ++
    [("can_administer_channel_group", field channel.settings "can_administer_channel_group" (creatorGroup channel)),
      ("stream_id", toJson channel.id), ("name", toJson channel.name),
      ("description", toJson channel.description), ("rendered_description", toJson (Markdown.render channel.description)),
      ("creator_id", if channel.creatorId == 0 then .null else toJson channel.creatorId),
      ("date_created", toJson channel.createdAt), ("invite_only", toJson channel.isPrivate),
      ("is_web_public", toJson channel.isWebPublic), ("is_archived", toJson channel.isArchived),
      ("history_public_to_subscribers", toJson channel.historyPublicToSubscribers),
      ("first_message_id", toJson (firstMessage.map (·.id))),
      ("is_recently_active", toJson (recentlyActive state channel)),
      ("is_announcement_only", toJson (policy == 2)),
      ("stream_post_policy", toJson policy),
      ("stream_weekly_traffic", .null),
      ("subscriber_count", toJson (subscribers state channel).size),
      ("default_push_notifications", field channel.settings "default_push_notifications" (toJson false)),
      ("folder_id", field channel.settings "folder_id" .null),
      ("message_retention_days", field channel.settings "message_retention_days" .null),
      ("topics_policy", field channel.settings "topics_policy" (toJson "inherit"))]

private def subscriptionProperties : List (String × Json) :=
  [("color", toJson "#76ce90"), ("is_muted", toJson false), ("pin_to_top", toJson false),
    ("web_left_sidebar_topics_order", toJson (0 : Nat)), ("push_notifications", .null),
    ("audible_notifications", .null), ("desktop_notifications", .null),
    ("email_notifications", .null), ("wildcard_mentions_notify", .null)]

def neverSubscribedJson (state : ChatState) (user : User) (channel : Channel) : Json :=
  let data := channelJson state channel
  if state.canReadChannel user.id channel then
    data.mergeObj <| Json.mkObj [("subscribers", toJson (subscribers state channel))]
  else
    data

def subscriptionJson (state : ChatState) (user : User) (channel : Channel) : Json :=
  let settings := (state.subscription? user.id channel.id).map Subscription.settings |>.getD (Json.mkObj [])
  let settings := subscriptionProperties.map fun (key, fallback) => (key, field settings key fallback)
  let muted : Bool := (jget (Json.mkObj settings) "is_muted").getD false
  let data := channelJson state channel |>.mergeObj (Json.mkObj settings)
  data.mergeObj <| Json.mkObj
    [("subscribers", toJson (subscribers state channel)), ("in_home_view", toJson (!muted)),
      ("is_default", toJson (state.defaultChannelIds.contains channel.id))]

def topicPreferenceJson (pref : TopicPreference) : Json :=
  Json.mkObj [("stream_id", toJson pref.channelId), ("topic_name", toJson pref.topic),
    ("last_updated", toJson pref.lastUpdated), ("visibility_policy", toJson pref.visibilityPolicy)]

def defaultChannelIds (state : ChatState) : Array Nat := state.defaultChannelIds

private def channelFolderJson (folder : ChannelFolder) : Json :=
  Json.mkObj [("id", toJson folder.id), ("name", toJson folder.name),
    ("description", toJson folder.description), ("rendered_description", toJson (Markdown.render folder.description)),
    ("creator_id", toJson folder.creatorId), ("date_created", toJson folder.createdAt),
    ("order", toJson folder.order), ("is_archived", toJson folder.isArchived)]

def channelFoldersJson (state : ChatState) (includeArchived : Bool := true) : Json :=
  let folders := state.channelFolders.filter (fun folder => includeArchived || !folder.isArchived)
  let folders := folders.qsort (fun a b => a.order < b.order)
  toJson (folders.map channelFolderJson)

private def invalidChannel (value : String) : ApiError :=
  ApiError.badRequest s!"Invalid channel ID or name: {value}"

private def channelById (state : ChatState) (user : User) (rawId : String)
    (requireContent : Bool := false) : Except ApiError Channel := do
  let some channel := rawId.toNat?.bind state.channel? | throw (invalidChannel rawId)
  let permitted := if requireContent then state.canReadChannel user.id channel else canSeeChannel state user channel
  unless permitted do throw (invalidChannel rawId)
  return channel

private def activeUser (state : ChatState) (id : Nat) : Except ApiError User :=
  match state.user? id with
  | some user => if user.active then .ok user else .error (ApiError.unauthorized "User deactivated")
  | none => .error (ApiError.unauthorized "Unknown user")

private def change (store : Store) (user : User)
    (action : ChatState → User → Except ApiError (Json × ChatState × Array PendingEvent)) : IO ApiResult :=
  store.modify fun state => do
    action state (← activeUser state user.id)

private def channelName (raw : String) : Except ApiError String := do
  let name := raw.trimAscii.toString
  if name.isEmpty then throw (ApiError.badRequest "Channel name can't be empty")
  if name.length > 60 then throw (ApiError.badRequest "Channel name is too long")
  if name.toList.any (fun char => char.toNat < 32 || (char.toNat ≥ 127 && char.toNat < 160)) then
    throw (ApiError.badRequest "Invalid character in channel name")
  return name

private def channelDescription (raw : String) : Except ApiError String := do
  if raw.length > 1024 then throw (ApiError.badRequest "Channel description is too long")
  return raw.replace "\n" " " |>.replace "\r" " "

private def colorValid (color : String) : Bool :=
  color.startsWith "#" && color.length ≥ 4 && color.length ≤ 7 &&
    (color.drop 1).toString.toList.all (fun c => c.isDigit || ('a' ≤ c.toLower && c.toLower ≤ 'f'))

private def parsePrincipals (state : ChatState) (req : Request) (fieldName : String)
    (fallback : Array Nat) : Except ApiError (Array Nat) := do
  if (req.param fieldName).isNone then return fallback
  let some principals := req.get (α := Array Json) fieldName
    | throw (ApiError.badRequest s!"Invalid {fieldName}")
  let mut ids : Array Nat := #[]
  for principal in principals do
    let target := match principal with
      | .str email => state.userByEmail? email
      | value => value.getNat?.toOption.bind state.user?
    let some user := target.filter (·.active) | throw (ApiError.badRequest "Invalid user in principals")
    unless ids.contains user.id do ids := ids.push user.id
  return ids

private def groupSettings (req : Request) (settings : Json) : Except ApiError Json := do
  let permissionKeys := "can_administer_channel_group" :: permissionDefaults.map Prod.fst
  let mut result := settings
  for key in permissionKeys do
    if (req.param key).isSome then
      let some raw := req.json key | throw (ApiError.badRequest s!"Invalid {key}")
      let value := field raw "new" raw
      let numeric := value.getNat?.toOption.any (fun id => id ≥ 1 && id ≤ 8)
      let anonymous := (jget (α := Array Nat) value "direct_members").isSome &&
        (jget (α := Array Nat) value "direct_subgroups").isSome
      unless numeric || anonymous do throw (ApiError.badRequest s!"Invalid {key}")
      result := setField result key value
  return result

private def channelSettings (state : ChatState) (req : Request) (user : User) (prior : Json) : Except ApiError Json := do
  let mut settings ← groupSettings req prior
  if let some _ := req.param "topics_policy" then
    let topics := (req.get (α := String) "topics_policy").getD (req.string "topics_policy")
    unless ["inherit", "allow_empty_topic", "disable_empty_topic", "empty_topic_only"].contains topics do
      throw (ApiError.badRequest "Invalid topics policy")
    settings := setField settings "topics_policy" (toJson topics)
  if let some _ := req.param "folder_id" then
    let folder := settingsValue req "folder_id"
    if folder != .null && !(folder.getNat?.toOption.bind state.channelFolder?).any (!·.isArchived) then
      throw (ApiError.badRequest "Invalid channel folder ID")
    settings := setField settings "folder_id" folder
  if let some _ := req.param "default_push_notifications" then
    unless user.isAdministrator do throw (ApiError.forbidden "Insufficient permission")
    settings := setField settings "default_push_notifications" (toJson (req.bool "default_push_notifications"))
  if let some _ := req.param "message_retention_days" then
    let days := settingsValue req "message_retention_days"
    let days ← match days with
      | .str "realm_default" | .null => pure .null
      | .str "unlimited" => pure (toJson (-1 : Int))
      | value =>
        if value.getInt?.toOption.any (· ≥ -1) then pure value
        else throw (ApiError.badRequest "Invalid message retention")
    if days != .null && !user.isAdministrator then throw (ApiError.forbidden "Insufficient permission")
    settings := setField settings "message_retention_days" days
  if let some policy := req.nat "stream_post_policy" then
    let groupId ← match policy with
      | 1 => pure 3
      | 2 => pure 7
      | 3 => pure 5
      | 4 => pure 6
      | _ => throw (ApiError.badRequest "Invalid channel posting policy")
    settings := setField settings "can_send_message_group" (toJson (groupId : Nat))
  return settings

private def newChannel (state : ChatState) (req : Request) (actor : User) (name description : String)
    (now : Nat) : Except ApiError Channel := do
  if actor.isGuest then throw (ApiError.forbidden "Guests cannot create channels")
  let isPrivate := req.bool "invite_only" || req.bool "is_private"
  let isWebPublic := req.bool "is_web_public"
  if isPrivate && isWebPublic then throw (ApiError.badRequest "A private channel cannot be web-public")
  if isWebPublic && !actor.isAdministrator then throw (ApiError.forbidden "Insufficient permission")
  let settings ← channelSettings state req actor (Json.mkObj [])
  return {
    id := state.nextChannelId
    name
    description
    creatorId := actor.id
    createdAt := now
    isPrivate
    isWebPublic
    historyPublicToSubscribers := !isPrivate || req.bool "history_public_to_subscribers"
    settings
  }

private def putChannel (state : ChatState) (channel : Channel) : ChatState :=
  { state with channels := state.channels.map (fun other => if other.id == channel.id then channel else other) }

private def putSubscription (state : ChatState) (sub : Subscription) : ChatState :=
  let retained := state.subscriptions.filter fun other =>
    other.channelId != sub.channelId || other.userId != sub.userId
  { state with subscriptions := retained.push sub }

private def channelEvent (channel : Channel) (op : String) (values : List (String × Json))
    (ids : Array Nat) : PendingEvent :=
  { audience := some ids, data := Json.mkObj <|
    [("type", toJson "stream"), ("op", toJson op), ("stream_id", toJson channel.id),
      ("name", toJson channel.name)] ++ values }

private def creationEvent (state : ChatState) (channel : Channel) (ids : Array Nat) : PendingEvent :=
  let streamJson :=
    if channel.isPrivate then channelJson state channel
    else channelJson state channel |>.mergeObj <| Json.mkObj [("subscribers", toJson (subscribers state channel))]
  channelEvent channel "create" [("streams", .arr #[streamJson])] ids

private def removalEvent (channel : Channel) (ids : Array Nat) : PendingEvent :=
  channelEvent channel "delete" [("stream_ids", toJson #[channel.id]),
    ("streams", .arr #[Json.mkObj [("stream_id", toJson channel.id)]])] ids

private def subscriptionEvent (op : String) (values : List (String × Json))
    (ids : Array Nat) : PendingEvent :=
  { audience := some ids, data := Json.mkObj ([("type", toJson "subscription"), ("op", toJson op)] ++ values) }

private def subscriptionChange (state : ChatState) (channel : Channel) (userId : Nat)
    (color : Option String) : ChatState :=
  let sub := (state.subscription? userId channel.id).getD { userId, channelId := channel.id }
  let settings := color.map (fun value => setField sub.settings "color" (toJson value)) |>.getD sub.settings
  let settings := if (jget (α := Bool) channel.settings "default_push_notifications").getD false &&
      (settings.getObjVal? "push_notifications").isOk == false then
      setField settings "push_notifications" (toJson true)
    else settings
  putSubscription state { sub with historyStartId := state.nextMessageId, settings }

private def mayJoin (state : ChatState) (user : User) (channel : Channel) : Bool :=
  !channel.isArchived && (state.canReadChannel user.id channel ||
    user.inPermissionGroup (channelPermission channel "can_subscribe_group" 2))

private def mayAddMembers (state : ChatState) (user : User) (channel : Channel) : Bool :=
  canAdminister user channel || (state.canReadChannel user.id channel &&
    (!channel.isPrivate || user.inPermissionGroup (channelPermission channel "can_add_subscribers_group" 2)))

private def subscriptionNames (result : Json) (userId : Nat) (name : String) : Json :=
  let names := (jget (α := Array String) result (toString userId)).getD #[]
  setField result (toString userId) (toJson (names.push name))

private def defaultEvent (state : ChatState) : PendingEvent :=
  { audience := some ((state.users.filter (fun user => user.active && !user.isGuest)).map (·.id))
    data := Json.mkObj [("type", toJson "default_streams"), ("default_streams", toJson state.defaultChannelIds)] }

private def appendDefault (state : ChatState) (actor : User) (channel : Channel) : Except ApiError ChatState := do
  unless actor.isAdministrator do throw (ApiError.forbidden "Insufficient permission")
  if channel.isPrivate || channel.isArchived then
    throw (ApiError.badRequest "Only active public channels can be made default")
  if state.defaultChannelIds.contains channel.id then return state
  return { state with defaultChannelIds := state.defaultChannelIds.push channel.id }

private def subscribe (req : Request) (store : Store) (user : User)
    (createOnly : Bool := false) : IO ApiResult := do
  let now ← unixSeconds
  change store user fun initial actor => do
    if actor.isGuest then throw (ApiError.forbidden "Guests cannot subscribe to channels")
    let entries ← if createOnly then
        pure #[Json.mkObj [("name", toJson (req.string "name")), ("description", toJson (req.string "description"))]]
      else (req.get (α := Array Json) "subscriptions").toChannelResult (ApiError.badRequest "Invalid subscriptions")
    let targetIds ← parsePrincipals initial req (if createOnly then "subscribers" else "principals") #[actor.id]
    let targetIds := if !createOnly && targetIds.isEmpty then #[actor.id] else targetIds
    let fatal := boolParam req "authorization_errors_fatal" true
    let mut state := initial
    let mut subscribed := Json.mkObj []
    let mut already := Json.mkObj []
    let mut unauthorized : Array String := #[]
    let mut events : Array PendingEvent := #[]
    let mut createdId := 0
    for entry in entries do
      let raw ← (jget (α := String) entry "name").toChannelResult (ApiError.badRequest "Invalid channel name")
      let name ← channelName raw
      let description ← channelDescription ((jget (α := String) entry "description").getD "")
      let color := jget (α := String) entry "color"
      if color.any (fun value => !colorValid value) then throw (ApiError.badRequest "Invalid color")
      let old := state.channelByName? name
      if createOnly && old.isSome then throw (ApiError.badRequest "A channel with that name already exists")
      let channel ← match old with
        | some channel => pure channel
        | none => newChannel state req actor name description now
      if old.isSome && !mayJoin state actor channel then
        if fatal then throw (ApiError.badRequest s!"Unable to access channel ({name})")
        unauthorized := unauthorized.push name
        continue
      if old.isSome && targetIds.any (· != actor.id) && !mayAddMembers state actor channel then
        throw (ApiError.forbidden "Insufficient permission to add channel subscribers")
      let added := targetIds.filter (fun id => !channel.subscribers.contains id)
      for id in targetIds do
        if added.contains id then subscribed := subscriptionNames subscribed id channel.name
        else already := subscriptionNames already id channel.name
      let updated := { channel with subscribers := channel.subscribers ++ added }
      if old.isNone then
        state := { state with channels := state.channels.push updated, nextChannelId := state.nextChannelId + 1 }
        createdId := updated.id
        if req.bool "is_default_stream" then state ← appendDefault state actor updated
      else
        state := putChannel state updated
      for id in added do state := subscriptionChange state updated id color
      let visible := visibleUsers state updated
      let priorVisible := old.map (visibleUsers initial) |>.getD #[]
      let gained := visible.filter (fun id => !priorVisible.contains id)
      if !gained.isEmpty then events := events.push (creationEvent state updated gained)
      for id in added do
        if let some member := state.user? id then
          events := events.push (subscriptionEvent "add"
            [("subscriptions", .arr #[subscriptionJson state member updated])] #[id])
      if !added.isEmpty then
        let peerAudience := visible.filter fun id => !added.contains id && state.canReadChannel id updated
        if !peerAudience.isEmpty then
          events := events.push (subscriptionEvent "peer_add"
            [("stream_ids", toJson #[updated.id]), ("user_ids", toJson added)]
            peerAudience)
    if state.defaultChannelIds != initial.defaultChannelIds then events := events.push (defaultEvent state)
    let response := if createOnly then ok [("id", toJson createdId)]
      else ok <| [("subscribed", subscribed), ("already_subscribed", already),
        ("new_subscription_messages_sent", toJson false)] ++
        (if fatal then [] else [("unauthorized", toJson unauthorized)])
    return (response, state, events)

private def unsubscribe (req : Request) (store : Store) (user : User) : IO ApiResult :=
  change store user fun initial actor => do
    let names ← (req.get (α := Array String) "subscriptions").toChannelResult (ApiError.badRequest "Invalid subscriptions")
    let principalIds ← parsePrincipals initial req "principals" #[actor.id]
    let principalIds := if principalIds.isEmpty then #[actor.id] else principalIds
    let mut state := initial
    let mut removed : Array String := #[]
    let mut missing : Array String := #[]
    let mut events : Array PendingEvent := #[]
    for name in names do
      let some channel := state.channelByName? name | throw (invalidChannel name)
      unless canSeeChannel state actor channel do throw (invalidChannel name)
      let mayRemove := canAdminister actor channel ||
        actor.inPermissionGroup (channelPermission channel "can_remove_subscribers_group" 7)
      let controls (id : Nat) := id == actor.id || (state.user? id).any (·.botOwnerId == some actor.id)
      unless mayRemove || principalIds.all controls do throw (ApiError.forbidden "Insufficient permission")
      let affected := principalIds.filter channel.subscribers.contains
      for id in principalIds do
        if affected.contains id then removed := removed.push channel.name
        else missing := missing.push channel.name
      unless affected.isEmpty do
        let updated := { channel with subscribers := channel.subscribers.filter (fun id => !affected.contains id) }
        state := putChannel state updated
        let detail := Json.mkObj [("stream_id", toJson channel.id), ("name", toJson channel.name)]
        events := events.push (subscriptionEvent "remove" [("subscriptions", .arr #[detail])] affected)
        let visible := visibleUsers state updated
        let peerAudience := visible.filter fun id => !affected.contains id && state.canReadChannel id updated
        if !peerAudience.isEmpty then
          events := events.push (subscriptionEvent "peer_remove"
            [("stream_ids", toJson #[channel.id]), ("user_ids", toJson affected)]
            peerAudience)
        let lost := affected.filter (fun id => !visible.contains id)
        if !lost.isEmpty then events := events.push (removalEvent updated lost)
    return (ok [("removed", toJson removed), ("not_removed", toJson missing),
      ("messages_sent_to_removed_subscribers", toJson false)], state, events)

private def editChannel (req : Request) (store : Store) (user : User) (rawId : String)
    (archive : Bool := false) : IO ApiResult :=
  change store user fun initial actor => do
    let current ← channelById initial actor rawId
    unless canAdminister actor current do throw (ApiError.forbidden "Insufficient permission")
    let name ← match req.param "new_name" <|> req.param "name" with
      | some name => channelName name
      | none => pure current.name
    if (initial.channelByName? name).any (·.id != current.id) then
      throw (ApiError.badRequest "A channel with that name already exists")
    let description ← channelDescription ((req.param "description").getD current.description)
    let privateParam := if (req.param "is_private").isSome then "is_private" else "invite_only"
    let isPrivate := boolParam req privateParam current.isPrivate
    let isWebPublic := boolParam req "is_web_public" current.isWebPublic
    if isPrivate && isWebPublic then throw (ApiError.badRequest "A private channel cannot be web-public")
    if isWebPublic && !current.isWebPublic && !actor.isAdministrator then
      throw (ApiError.forbidden "Insufficient permission")
    let isArchived := archive || boolParam req "is_archived" current.isArchived
    let defaultHistory := current.isPrivate && current.historyPublicToSubscribers
    let settings ← channelSettings initial req actor current.settings
    let updated := { current with
      name
      description
      isPrivate
      isWebPublic
      isArchived
      historyPublicToSubscribers := !isPrivate || boolParam req "history_public_to_subscribers" defaultHistory
      settings
    }
    let mut state := putChannel initial updated
    if isArchived || isPrivate || ((req.param "is_default_stream").isSome && !req.bool "is_default_stream") then
      if initial.defaultChannelIds.contains current.id && !actor.isAdministrator then
        throw (ApiError.forbidden "Insufficient permission to change a default channel")
      state := { state with defaultChannelIds := state.defaultChannelIds.filter (· != current.id) }
    if req.bool "is_default_stream" then state ← appendDefault state actor updated
    let oldUsers := visibleUsers initial current
    let newUsers := visibleUsers state updated
    let gained := newUsers.filter (fun id => !oldUsers.contains id)
    let lost := oldUsers.filter (fun id => !newUsers.contains id)
    let retained := newUsers.filter oldUsers.contains
    let mut events : Array PendingEvent := #[]
    if !gained.isEmpty then events := events.push (creationEvent state updated gained)
    if !lost.isEmpty then events := events.push (removalEvent updated lost)
    let oldData := channelJson initial current
    let newData := channelJson state updated
    let privacyChanged := current.isPrivate != updated.isPrivate || current.isWebPublic != updated.isWebPublic ||
      current.historyPublicToSubscribers != updated.historyPublicToSubscribers
    if privacyChanged then
      events := events.push (channelEvent current "update"
        [("property", toJson "invite_only"), ("value", toJson updated.isPrivate),
          ("history_public_to_subscribers", toJson updated.historyPublicToSubscribers),
          ("is_web_public", toJson updated.isWebPublic)] retained)
    let keys := ["name", "description", "is_archived", "topics_policy", "folder_id",
      "message_retention_days", "stream_post_policy", "default_push_notifications",
      "can_administer_channel_group"] ++ permissionDefaults.map Prod.fst
    for key in keys do
      let value := field newData key .null
      if field oldData key .null != value then
        let extra := if key == "description" then [("rendered_description", field newData "rendered_description" .null)]
          else []
        -- Renames use the old name so the browser can update its name index.
        events := events.push (channelEvent current "update"
          ([("property", toJson key), ("value", value)] ++ extra) retained)
    if state.defaultChannelIds != initial.defaultChannelIds then events := events.push (defaultEvent state)
    return (ok [], state, events)

private def editSubscription (state : ChatState) (user : User) (streamId : Nat) (key : String)
    (value : Json) : Except ApiError (ChatState × PendingEvent) := do
  let channel ← channelById state user (toString streamId) true
  unless channel.subscribers.contains user.id do throw (ApiError.badRequest "Not subscribed to this channel")
  let mut key := key
  let mut value := value
  if key == "in_home_view" then
    let on ← value.getBool?.mapError (fun _ => ApiError.badRequest "Invalid in_home_view value")
    key := "is_muted"
    value := toJson (!on)
  if key == "color" then
    unless value.getStr?.toOption.any colorValid do throw (ApiError.badRequest "Invalid color")
  else if key == "web_left_sidebar_topics_order" then
    unless value.getNat?.toOption.any (· ≤ 2) do throw (ApiError.badRequest "Invalid topics order")
  else
    unless subscriptionProperties.any (·.1 == key) do
      throw (ApiError.badRequest s!"Unknown subscription property: {key}")
    let mayInherit := ["push_notifications", "audible_notifications", "desktop_notifications",
      "email_notifications", "wildcard_mentions_notify"].contains key
    unless value.getBool?.isOk || (mayInherit && value == .null) do
      throw (ApiError.badRequest s!"Invalid {key} value")
  let sub := (state.subscription? user.id channel.id).getD { userId := user.id, channelId := channel.id }
  let sub := { sub with settings := setField sub.settings key value }
  return (putSubscription state sub, subscriptionEvent "update"
    [("stream_id", toJson channel.id), ("property", toJson key), ("value", value)] #[user.id])

private def editSubscriptions (req : Request) (store : Store) (user : User)
    (rawId : Option String := none) : IO ApiResult :=
  change store user fun initial actor => do
    let updates ← match rawId with
      | some raw =>
        let id ← raw.toNat?.toChannelResult (invalidChannel raw)
        let key ← (req.param "property").toChannelResult (ApiError.badRequest "Missing subscription property")
        unless (req.param "value").isSome do throw (ApiError.badRequest "Missing subscription value")
        pure #[Json.mkObj [("stream_id", toJson id), ("property", toJson key), ("value", settingsValue req "value")]]
      | none =>
        (req.get (α := Array Json) "subscription_data").toChannelResult (ApiError.badRequest "Invalid subscription data")
    let mut state := initial
    let mut events : Array PendingEvent := #[]
    for update in updates do
      let raw := field update "stream_id" .null
      let id ← (raw.getNat?.toOption <|> raw.getStr?.toOption.bind String.toNat?).toChannelResult
        (ApiError.badRequest "Invalid stream_id")
      let key ← (jget (α := String) update "property").toChannelResult (ApiError.badRequest "Invalid subscription property")
      let value ← (update.getObjVal? "value").mapError (fun _ => ApiError.badRequest "Missing subscription value")
      let (newState, event) ← editSubscription state actor id key value
      state := newState
      events := events.push event
    return (ok [], state, events)

private def listChannels (req : Request) (state : ChatState) (user : User) : ApiResult := do
  let user ← activeUser state user.id
  let includePublic := boolParam req "include_public" true
  let includeSubscribed := boolParam req "include_subscribed" true
  let includeWeb := req.bool "include_web_public"
  let includeDefault := req.bool "include_default"
  let includeAll := (req.bool "include_all" || req.bool "include_all_active") && user.isAdministrator
  let channels := state.channels.filter fun channel =>
    (canSee user channel || includeAll) &&
    (!channel.isArchived || (!boolParam req "exclude_archived" true && !req.bool "include_all_active")) &&
    (includeAll || (includePublic && !channel.isPrivate && !user.isGuest) ||
      (includeSubscribed && channel.subscribers.contains user.id) || (includeWeb && channel.isWebPublic) ||
      (includeDefault && state.defaultChannelIds.contains channel.id) ||
      (req.bool "include_can_access_content" && channel.canReadBy user) ||
      (req.bool "include_owner_subscribed" && state.users.any (fun owner =>
        owner.role == 100 && channel.subscribers.contains owner.id)))
  return ok [("streams", toJson (channels.map (channelJson state)))]

private def topics (req : Request) (state : ChatState) (user : User) (rawId : String) : ApiResult := do
  let channel ← channelById state user rawId true
  let mut indexed : Std.HashMap String (Nat × String) := {}
  for message in state.messages do
    if message.channelId? == some channel.id && state.canReadMessage user.id message then
      let canonical := message.topic.toLower
      if (indexed[canonical]?.map Prod.fst |>.getD 0) < message.id then
        let topic := if message.topic.isEmpty && !req.bool "allow_empty_topic_name" then "general chat" else message.topic
        indexed := indexed.insert canonical (message.id, topic)
  let newest := (indexed.toArray.map Prod.snd).qsort (fun a b => a.1 > b.1)
  return ok [("topics", toJson (newest.map (fun (id, topic) =>
    Json.mkObj [("name", toJson topic), ("max_id", toJson id)])))]

private def setTopicPreference (store : Store) (user : User) (rawId topic : String) (policy : Nat) :
    IO ApiResult := do
  let now ← unixSeconds
  change store user fun state actor => do
    if policy > 3 then throw (ApiError.badRequest "Invalid topic visibility policy")
    if topic.length > 60 then throw (ApiError.badRequest "Topic name is too long")
    let topic := if topic == "general chat" then "" else topic
    let previous := rawId.toNat?.bind (fun id => state.topicPref? actor.id id topic)
    let channel ← if policy == 0 && previous.isSome then
        (rawId.toNat?.bind state.channel?).toChannelResult (invalidChannel rawId)
      else channelById state actor rawId true
    let old := state.topicPref? actor.id channel.id topic
    if (old.map TopicPreference.visibilityPolicy |>.getD 0) == policy then return (ok [], state, #[])
    let pref := { userId := actor.id, channelId := channel.id, topic, visibilityPolicy := policy, lastUpdated := now }
    let prefs := state.topicPrefs.filter fun old =>
      old.userId != actor.id || old.channelId != channel.id || old.topic.toLower != topic.toLower
    let prefs := if policy == 0 then prefs else prefs.push pref
    let event : PendingEvent := {
      data := setField (topicPreferenceJson pref) "type" (toJson "user_topic")
      audience := some #[actor.id]
    }
    return (ok [], { state with topicPrefs := prefs }, #[event])

private def membership (state : ChatState) (user : User) (rawUser rawChannel : String) : ApiResult := do
  let channel ← channelById state user rawChannel
  let userId ← (if rawUser == "me" then some user.id else rawUser.toNat?).toChannelResult
      (ApiError.badRequest "Invalid user ID")
  unless (state.user? userId).isSome do throw (ApiError.badRequest "Invalid user ID")
  return ok [("is_subscribed", toJson (channel.subscribers.contains userId))]

private def deleteTopic (req : Request) (store : Store) (user : User) (rawId : String) : IO ApiResult :=
  change store user fun state actor => do
    let channel ← channelById state actor rawId true
    unless actor.isAdministrator do throw (ApiError.forbidden "Insufficient permission")
    let topic ← (req.param "topic_name").toChannelResult (ApiError.badRequest "Missing topic_name")
    let topic := if topic == "general chat" then "" else topic
    let inTopic (message : Message) :=
      message.channelId? == some channel.id && message.topic.toLower == topic.toLower &&
        state.canReadMessage actor.id message
    let mut events : Array PendingEvent := #[]
    for message in state.messages do
      if inTopic message then
        let audience := (state.users.filter (fun recipient =>
          state.canReadMessage recipient.id message)).map (·.id)
        let data := Json.mkObj [("type", toJson "delete_message"), ("message_type", toJson "stream"),
          ("stream_id", toJson channel.id), ("topic", toJson message.topic),
          ("message_id", toJson message.id), ("message_ids", toJson #[message.id])]
        events := events.push { audience := some audience, data }
    let messages := state.messages.filter (fun message => !inTopic message)
    let remaining := messages.filter (fun message =>
      message.channelId? == some channel.id && message.topic.toLower == topic.toLower)
    let mut prefs := #[]
    for pref in state.topicPrefs do
      if pref.channelId == channel.id && pref.topic.toLower == topic.toLower &&
          !remaining.any (state.canReadMessage pref.userId) then
        let data := topicPreferenceJson { pref with visibilityPolicy := 0 }
        events := events.push { data := setField data "type" (toJson "user_topic"), audience := some #[pref.userId] }
      else
        prefs := prefs.push pref
    return (ok [("complete", toJson true)], { state with messages, topicPrefs := prefs }, events)

private def changeDefault (req : Request) (store : Store) (user : User) : IO ApiResult :=
  change store user fun state actor => do
    unless actor.isAdministrator do throw (ApiError.forbidden "Insufficient permission")
    let channel ← channelById state actor (req.string "stream_id")
    let updated ← if req.method == "POST" then appendDefault state actor channel
      else pure { state with defaultChannelIds := state.defaultChannelIds.filter (· != channel.id) }
    return (ok [], updated, if updated.defaultChannelIds == state.defaultChannelIds then #[] else #[defaultEvent updated])


private def folderEvent (op : String) (values : List (String × Json)) : PendingEvent :=
  { data := Json.mkObj ([("type", toJson "channel_folder"), ("op", toJson op)] ++ values) }

private def withFolders (store : Store) (user : User)
    (action : ChatState → User → Except ApiError (Json × ChatState × Array PendingEvent)) : IO ApiResult :=
  change store user fun state actor => do
    unless actor.isAdministrator do throw (ApiError.forbidden "Insufficient permission")
    action state actor

private def folderName (state : ChatState) (raw : String) (currentId : Nat := 0) :
    Except ApiError String := do
  let name ← channelName raw
  if state.channelFolders.any (fun folder =>
      folder.id != currentId && !folder.isArchived && folder.name.toLower == name.toLower) then
    throw (ApiError.badRequest "A channel folder with that name already exists")
  return name

private def createFolder (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let now ← unixSeconds
  withFolders store user fun state actor => do
    let name ← folderName state (req.string "name")
    let description ← channelDescription (req.string "description")
    let id := state.channelFolders.foldl (fun maxId folder => max maxId folder.id) 0 + 1
    let folder := { id, name, description, creatorId := actor.id, createdAt := now, order := id }
    return (ok [("channel_folder_id", toJson id)], { state with channelFolders := state.channelFolders.push folder },
      #[folderEvent "add" [("channel_folder", channelFolderJson folder)]])

private def editFolder (req : Request) (store : Store) (user : User) (rawId : String) : IO ApiResult :=
  withFolders store user fun state _ => do
    let some folder := rawId.toNat?.bind state.channelFolder?
      | throw (ApiError.badRequest "Invalid channel folder ID")
    let isArchived := boolParam req "is_archived" folder.isArchived
    let name ← if isArchived then channelName ((req.param "name").getD folder.name)
      else folderName state ((req.param "name").getD folder.name) folder.id
    let description ← channelDescription ((req.param "description").getD folder.description)
    if isArchived && !folder.isArchived &&
        state.channels.any (fun channel => jget (α := Nat) channel.settings "folder_id" == some folder.id) then
      throw (ApiError.badRequest "Remove all channels from this folder before archiving it")
    let updated := { folder with name, description, isArchived }
    let folders := state.channelFolders.map (fun entry => if entry.id == folder.id then updated else entry)
    let values := (if name != folder.name then [("name", toJson name)] else []) ++
      (if description != folder.description then
        [("description", toJson description), ("rendered_description", toJson (Markdown.render description))] else []) ++
      (if isArchived != folder.isArchived then [("is_archived", toJson isArchived)] else [])
    let events := if values.isEmpty then #[] else
      #[folderEvent "update" [("channel_folder_id", toJson folder.id), ("data", Json.mkObj values)]]
    return (ok [], { state with channelFolders := folders }, events)

private def reorderFolders (req : Request) (store : Store) (user : User) : IO ApiResult :=
  withFolders store user fun state _ => do
    let some order := req.get (α := Array Nat) "order" | throw (ApiError.badRequest "Invalid order mapping")
    let folders := state.channelFolders
    unless order.size == folders.size && folders.all (fun folder => order.contains folder.id) do
      throw (ApiError.badRequest "Invalid order mapping")
    let folders := folders.map fun folder =>
      { folder with order := (order.findIdx? (· == folder.id)).getD folder.order }
    return (ok [], { state with channelFolders := folders }, #[folderEvent "reorder" [("order", toJson order)]])

def dispatch (req : Request) (store : Store) (user : User) : IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["streams"] | "GET", ["channels"] =>
    return some (listChannels req (← store.read) user)
  | "GET", ["get_stream_id"] =>
    let state ← store.read
    let name := req.string "stream"
    return some <| do
      let some channel := state.channelByName? name | throw (invalidChannel name)
      unless canSeeChannel state user channel do throw (invalidChannel name)
      return ok [("stream_id", toJson channel.id)]
  | "POST", ["channels", "create"] => return some (← subscribe req store user true)
  | "POST", ["channel_folders", "create"] => return some (← createFolder req store user)
  | "GET", ["channel_folders"] =>
    return some (.ok (ok [("channel_folders", channelFoldersJson (← store.read) (req.bool "include_archived"))]))
  | "PATCH", ["channel_folders"] => return some (← reorderFolders req store user)
  | "PATCH", ["channel_folders", rawId] => return some (← editFolder req store user rawId)
  | "GET", ["streams", rawId] | "GET", ["channels", rawId] | "HEAD", ["streams", rawId] =>
    let state ← store.read
    return some <| do
      let channel ← channelById state user rawId
      return ok [("stream", channelJson state channel)]
  | "PATCH", ["streams", rawId] | "PATCH", ["channels", rawId] =>
    return some (← editChannel req store user rawId)
  | "DELETE", ["streams", rawId] | "DELETE", ["channels", rawId] =>
    return some (← editChannel req store user rawId true)
  | "GET", ["streams", rawId, "members"] | "GET", ["channels", rawId, "members"] =>
    let state ← store.read
    return some <| do
      let channel ← channelById state user rawId
      -- A permission to browse metadata does not expose a private membership list.
      let members := if state.canReadChannel user.id channel then subscribers state channel else #[]
      return ok [("subscribers", toJson members)]
  | "GET", ["users", "me", rawId, "topics"] | "GET", ["streams", rawId, "topics"]
  | "GET", ["channels", rawId, "topics"] =>
    return some (topics req (← store.read) user rawId)
  | "POST", ["streams", rawId, "delete_topic"] =>
    return some (← deleteTopic req store user rawId)
  | "GET", ["users", "me", "subscriptions"] =>
    let state ← store.read
    return some <| do
      let user ← activeUser state user.id
      let channels := state.channels.filter (fun channel => channel.subscribers.contains user.id)
      let encode (channel : Channel) : Json :=
        let data := subscriptionJson state user channel
        match req.string "include_subscribers", data with
        | "partial", .obj fields =>
          .obj (fields.erase "subscribers" |>.insert "partial_subscribers" (toJson (subscribers state channel)))
        | "true", _ => data
        | _, .obj fields => .obj (fields.erase "subscribers")
        | _, _ => data
      return ok [("subscriptions", toJson (channels.map encode))]
  | "POST", ["users", "me", "subscriptions"] => return some (← subscribe req store user)
  | "DELETE", ["users", "me", "subscriptions"] => return some (← unsubscribe req store user)
  | "POST", ["users", "me", "subscriptions", "properties"] => return some (← editSubscriptions req store user)
  | "PATCH", ["users", "me", "subscriptions", "muted_topics"] =>
    let state ← store.read
    let channelId := req.param "stream_id" <|> ((state.channelByName? (req.string "stream")).map (toString ·.id))
    let policy := if req.string "op" == "remove" then 0 else 1
    return some (← setTopicPreference store user (channelId.getD "") (req.string "topic") policy)
  | "PATCH", ["users", "me", "subscriptions", rawId] =>
    return some (← editSubscriptions req store user (some rawId))
  | "GET", ["users", rawUser, "subscriptions", rawId] =>
    return some (membership (← store.read) user rawUser rawId)
  | "GET", ["users", rawUser, "channels"] | "GET", ["users", rawUser, "subscribed_channels"] =>
    let state ← store.read
    return some <| do
      let userId ← rawUser.toNat?.toChannelResult (ApiError.badRequest "Invalid user ID")
      unless (state.user? userId).isSome do throw (ApiError.badRequest "Invalid user ID")
      let channels := state.channels.filter (fun channel =>
        channel.subscribers.contains userId && canSeeChannel state user channel)
      return ok [("subscribed_channel_ids", toJson (channels.map (·.id)))]
  | "POST", ["user_topics"] | "PATCH", ["user_topics"] =>
    match req.nat "visibility_policy" with
    | some policy =>
      return some (← setTopicPreference store user (req.string "stream_id") (req.string "topic") policy)
    | none => return some (.error (ApiError.badRequest "Invalid topic visibility policy"))
  | "POST", ["default_streams"] | "DELETE", ["default_streams"] =>
    return some (← changeDefault req store user)
  | _, _ => return none

end Lip.Channels
