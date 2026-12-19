import Lip.Api
import Lip.Markdown
import Lip.Store
import Std.Data.HashMap

namespace Lip.Channels

open Lean Std.Async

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

private def recentlyActive (channel : Channel) (firstMessageId : Option Nat) : Bool :=
  !channel.isArchived && (firstMessageId.isSome || channel.createdAt != 0)

def channelJson (state : ChatState) (channel : Channel)
    (firstMessages : Std.HashMap Nat Nat := {}) : Json :=
  let firstMessageId := firstMessages[channel.id]?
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
      ("first_message_id", toJson firstMessageId),
      ("is_recently_active", toJson (recentlyActive channel firstMessageId)),
      ("is_announcement_only", toJson (policy == 2)),
      ("stream_post_policy", toJson policy),
      ("stream_weekly_traffic", .null),
      ("subscriber_count", toJson (subscribers state channel).size),
      ("default_push_notifications", field channel.settings "default_push_notifications" (toJson false)),
      ("folder_id", field channel.settings "folder_id" .null),
      -- Ignore legacy finite settings until the server can enforce them.
      ("message_retention_days", toJson ((jget (α := Int) channel.settings "message_retention_days").filter (· == -1))),
      ("topics_policy", field channel.settings "topics_policy" (toJson "inherit"))]

private def subscriptionProperties : List (String × Json) :=
  [("color", toJson "#76ce90"), ("is_muted", toJson false), ("pin_to_top", toJson false),
    ("web_left_sidebar_topics_order", toJson (0 : Nat)), ("push_notifications", .null),
    ("audible_notifications", .null), ("desktop_notifications", .null),
    ("email_notifications", .null), ("wildcard_mentions_notify", .null)]

def neverSubscribedJson (state : ChatState) (user : User) (channel : Channel)
    (firstMessages : Std.HashMap Nat Nat := {}) : Json :=
  let data := channelJson state channel firstMessages
  if state.canReadChannel user.id channel then
    data.mergeObj <| Json.mkObj [("subscribers", toJson (subscribers state channel))]
  else
    data

def subscriptionJson (state : ChatState) (user : User) (channel : Channel)
    (firstMessages : Std.HashMap Nat Nat := {}) : Json :=
  let settings := (state.subscription? user.id channel.id).map Subscription.settings |>.getD (Json.mkObj [])
  let settings := subscriptionProperties.map fun (key, fallback) => (key, field settings key fallback)
  let muted : Bool := (jget (Json.mkObj settings) "is_muted").getD false
  let data := channelJson state channel firstMessages |>.mergeObj (Json.mkObj settings)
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

def channelFoldersJsonFrom (channelFolders : Array ChannelFolder) (includeArchived : Bool := true) : Json :=
  let folders := channelFolders.filter (fun folder => includeArchived || !folder.isArchived)
  let folders := folders.qsort (fun a b => a.order < b.order)
  toJson (folders.map channelFolderJson)

def channelFoldersJson (state : ChatState) (includeArchived : Bool := true) : Json :=
  channelFoldersJsonFrom state.channelFolders includeArchived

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

private def channelSettings (folders : Array ChannelFolder) (req : Request) (user : User) (prior : Json) :
    Except ApiError Json := do
  let mut settings ← groupSettings req prior
  if let some _ := req.param "topics_policy" then
    let topics := (req.get (α := String) "topics_policy").getD (req.string "topics_policy")
    unless ["inherit", "allow_empty_topic", "disable_empty_topic", "empty_topic_only"].contains topics do
      throw (ApiError.badRequest "Invalid topics policy")
    settings := setField settings "topics_policy" (toJson topics)
  if let some _ := req.param "folder_id" then
    let folder := settingsValue req "folder_id"
    if folder != .null &&
        !(folder.getNat?.toOption.bind (fun id => folders.find? (·.id == id))).any (!·.isArchived) then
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
        if value.getInt?.toOption == some (-1) then pure value
        else if value.getNat?.isOk then throw (ApiError.badRequest "Finite message retention is not supported")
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

private def newChannel (folders : Array ChannelFolder) (nextId : Nat) (req : Request) (actor : User)
    (name description : String) (now : Nat) : Except ApiError Channel := do
  if actor.isGuest then throw (ApiError.forbidden "Guests cannot create channels")
  let isPrivate := req.bool "invite_only" || req.bool "is_private"
  let isWebPublic := req.bool "is_web_public"
  if isPrivate && isWebPublic then throw (ApiError.badRequest "A private channel cannot be web-public")
  if isWebPublic && !actor.isAdministrator then throw (ApiError.forbidden "Insufficient permission")
  let settings ← channelSettings folders req actor (Json.mkObj [])
  return {
    id := nextId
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

private def creationEvent (state : ChatState) (channel : Channel) (ids : Array Nat)
    (firstMessages : Std.HashMap Nat Nat := {}) : PendingEvent :=
  let streamJson :=
    if channel.isPrivate then channelJson state channel firstMessages
    else channelJson state channel firstMessages |>.mergeObj <| Json.mkObj [("subscribers", toJson (subscribers state channel))]
  channelEvent channel "create" [("streams", .arr #[streamJson])] ids

private def removalEvent (channel : Channel) (ids : Array Nat) : PendingEvent :=
  channelEvent channel "delete" [("stream_ids", toJson #[channel.id]),
    ("streams", .arr #[Json.mkObj [("stream_id", toJson channel.id)]])] ids

private def subscriptionEvent (op : String) (values : List (String × Json))
    (ids : Array Nat) : PendingEvent :=
  { audience := some ids, data := Json.mkObj ([("type", toJson "subscription"), ("op", toJson op)] ++ values) }

private def buildSubscription (existing? : Option Subscription) (channel : Channel) (userId nextMessageId : Nat)
    (color : Option String) : Subscription :=
  let sub := existing?.getD { userId, channelId := channel.id }
  let settings := color.map (fun value => setField sub.settings "color" (toJson value)) |>.getD sub.settings
  let settings := if (jget (α := Bool) channel.settings "default_push_notifications").getD false &&
      (settings.getObjVal? "push_notifications").isOk == false then
      setField settings "push_notifications" (toJson true)
    else settings
  { sub with historyStartId := nextMessageId, settings }

private def mayJoin (state : ChatState) (user : User) (channel : Channel) : Bool :=
  !channel.isArchived && (state.canReadChannel user.id channel ||
    user.inPermissionGroup (channelPermission channel "can_subscribe_group" 2))

private def mayAddMembers (state : ChatState) (user : User) (channel : Channel) : Bool :=
  canAdminister user channel || (state.canReadChannel user.id channel &&
    (!channel.isPrivate || user.inPermissionGroup (channelPermission channel "can_add_subscribers_group" 2)))

private def subscriptionNames (result : Json) (userId : Nat) (name : String) : Json :=
  let names := (jget (α := Array String) result (toString userId)).getD #[]
  setField result (toString userId) (toJson (names.push name))

private def defaultEvent (users : Array User) (defaultIds : Array Nat) : PendingEvent :=
  { audience := some ((users.filter (fun user => user.active && !user.isGuest)).map (·.id))
    data := Json.mkObj [("type", toJson "default_streams"), ("default_streams", toJson defaultIds)] }

private def appendDefault (defaultIds : Array Nat) (actor : User) (channel : Channel) :
    Except ApiError (Array Nat) := do
  unless actor.isAdministrator do throw (ApiError.forbidden "Insufficient permission")
  if channel.isPrivate || channel.isArchived then
    throw (ApiError.badRequest "Only active public channels can be made default")
  if defaultIds.contains channel.id then return defaultIds
  return defaultIds.push channel.id

private def loadChannelState (db : DbConn) : Async ChatState := do
  let r ← Db.getRealm db
  return {
    realmName := r.realmName
    realmSettings := r.realmSettings
    defaultChannelIds := r.defaultChannelIds
    users := ← Db.listUsers db
    channels := ← Db.listChannels db
    channelFolders := ← Db.listChannelFolders db
    nextUserId := r.nextUserId
    nextChannelId := r.nextChannelId
    nextMessageId := r.nextMessageId
  }

private def membershipEvents (state : ChatState) (updated : Channel) (added : Array Nat)
    (firstMessages : Std.HashMap Nat Nat) : Array PendingEvent := Id.run do
  let visible := visibleUsers state updated
  let mut events := #[]
  for id in added do
    if let some member := state.user? id then
      events := events.push (subscriptionEvent "add"
        [("subscriptions", .arr #[subscriptionJson state member updated firstMessages])] #[id])
  if !added.isEmpty then
    let peerAudience := visible.filter fun id => !added.contains id && state.canReadChannel id updated
    if !peerAudience.isEmpty then
      events := events.push (subscriptionEvent "peer_add"
        [("stream_ids", toJson #[updated.id]), ("user_ids", toJson added)]
        peerAudience)
  return events

def subscribeToDefaultsInTx (db : DbConn) (user : User) : Async (Array PendingEvent) := do
  if user.isGuest then return #[]
  let state ← loadChannelState db
  if state.defaultChannelIds.isEmpty then return #[]
  let firstMessages ← Db.listChannelFirstMessages db
  let mut events := #[]
  for channel in state.channels do
    if state.defaultChannelIds.contains channel.id && !channel.isPrivate && !channel.isArchived &&
        !channel.subscribers.contains user.id then
      let updated := { channel with subscribers := channel.subscribers.push user.id }
      let sub := buildSubscription none updated user.id state.nextMessageId none
      Db.upsertChannel db updated
      Db.upsertSubscription db sub
      let current := putSubscription (putChannel state updated) sub
      events := events ++ membershipEvents current updated #[user.id] firstMessages
  return events

private def subscribe (req : Request) (store : Store) (user : User)
    (createOnly : Bool := false) : IO ApiResult := do
  let now ← unixSeconds
  store.withEventTx fun db => do
    let initial ← loadChannelState db
    let actor ← match activeUser initial user.id with
      | .ok a => pure a | .error err => return .error err
    if actor.isGuest then return .error (ApiError.forbidden "Guests cannot subscribe to channels")
    let entries ← match (if createOnly then
        .ok #[Json.mkObj [("name", toJson (req.string "name")), ("description", toJson (req.string "description"))]]
      else (req.get (α := Array Json) "subscriptions").toChannelResult (ApiError.badRequest "Invalid subscriptions")) with
      | .ok v => pure v | .error err => return .error err
    let targetIds ← match parsePrincipals initial req (if createOnly then "subscribers" else "principals") #[actor.id] with
      | .ok v => pure v | .error err => return .error err
    let targetIds := if !createOnly && targetIds.isEmpty then #[actor.id] else targetIds
    let fatal := boolParam req "authorization_errors_fatal" true
    let firstMessages ← Db.listChannelFirstMessages db
    let mut state := initial
    let mut subscribed := Json.mkObj []
    let mut already := Json.mkObj []
    let mut unauthorized : Array String := #[]
    let mut events : Array PendingEvent := #[]
    let mut createdId := 0
    for entry in entries do
      let raw ← match (jget (α := String) entry "name").toChannelResult (ApiError.badRequest "Invalid channel name") with
        | .ok v => pure v | .error err => return .error err
      let name ← match channelName raw with
        | .ok v => pure v | .error err => return .error err
      let description ← match channelDescription ((jget (α := String) entry "description").getD "") with
        | .ok v => pure v | .error err => return .error err
      let color := jget (α := String) entry "color"
      if color.any (fun value => !colorValid value) then return .error (ApiError.badRequest "Invalid color")
      let old := state.channelByName? name
      if createOnly && old.isSome then return .error (ApiError.badRequest "A channel with that name already exists")
      let channel ← match old with
        | some channel => pure channel
        | none =>
          -- Validate before allocating a channel ID so rejected requests do not burn IDs.
          let preview ← match newChannel state.channelFolders 0 req actor name description now with
            | .ok c => pure c | .error err => return .error err
          let id ← Db.allocChannelId db
          pure { preview with id }
      if old.isSome && !mayJoin state actor channel then
        if fatal then return .error (ApiError.badRequest s!"Unable to access channel ({name})")
        unauthorized := unauthorized.push name
        continue
      if old.isSome && targetIds.any (· != actor.id) && !mayAddMembers state actor channel then
        return .error (ApiError.forbidden "Insufficient permission to add channel subscribers")
      let added := targetIds.filter (fun id => !channel.subscribers.contains id)
      for id in targetIds do
        if added.contains id then subscribed := subscriptionNames subscribed id channel.name
        else already := subscriptionNames already id channel.name
      let updated := { channel with subscribers := channel.subscribers ++ added }
      Db.upsertChannel db updated
      if old.isNone then
        state := { state with channels := state.channels.push updated }
        createdId := updated.id
        if req.bool "is_default_stream" then
          let nextDefaults ← match appendDefault state.defaultChannelIds actor updated with
            | .ok v => pure v | .error err => return .error err
          state := { state with defaultChannelIds := nextDefaults }
      else
        state := putChannel state updated
      for id in added do
        let existingSub? ← Db.getSubscription db id updated.id
        let sub := buildSubscription existingSub? updated id state.nextMessageId color
        Db.upsertSubscription db sub
        state := putSubscription state sub
      let visible := visibleUsers state updated
      let priorVisible := old.map (visibleUsers initial) |>.getD #[]
      let gained := visible.filter (fun id => !priorVisible.contains id)
      if !gained.isEmpty then events := events.push (creationEvent state updated gained firstMessages)
      events := events ++ membershipEvents state updated added firstMessages
    if state.defaultChannelIds != initial.defaultChannelIds then
      Db.updateRealmDefaults db state.defaultChannelIds
      events := events.push (defaultEvent state.users state.defaultChannelIds)
    let response := if createOnly then ok [("id", toJson createdId)]
      else ok <| [("subscribed", subscribed), ("already_subscribed", already),
        ("new_subscription_messages_sent", toJson false)] ++
        (if fatal then [] else [("unauthorized", toJson unauthorized)])
    return .ok (response, events)

private def unsubscribe (req : Request) (store : Store) (user : User) : IO ApiResult :=
  store.withEventTx fun db => do
    let initial ← loadChannelState db
    let actor ← match activeUser initial user.id with
      | .ok a => pure a | .error err => return .error err
    let names ← match (req.get (α := Array String) "subscriptions").toChannelResult (ApiError.badRequest "Invalid subscriptions") with
      | .ok v => pure v | .error err => return .error err
    let principalIds ← match parsePrincipals initial req "principals" #[actor.id] with
      | .ok v => pure v | .error err => return .error err
    let principalIds := if principalIds.isEmpty then #[actor.id] else principalIds
    let mut state := initial
    let mut removed : Array String := #[]
    let mut missing : Array String := #[]
    let mut events : Array PendingEvent := #[]
    for name in names do
      let some channel := state.channelByName? name | return .error (invalidChannel name)
      unless canSeeChannel state actor channel do return .error (invalidChannel name)
      let mayRemove := canAdminister actor channel ||
        actor.inPermissionGroup (channelPermission channel "can_remove_subscribers_group" 7)
      let controls (id : Nat) := id == actor.id || (state.user? id).any (·.botOwnerId == some actor.id)
      unless mayRemove || principalIds.all controls do return .error (ApiError.forbidden "Insufficient permission")
      let affected := principalIds.filter channel.subscribers.contains
      for id in principalIds do
        if affected.contains id then removed := removed.push channel.name
        else missing := missing.push channel.name
      unless affected.isEmpty do
        let updated := { channel with subscribers := channel.subscribers.filter (fun id => !affected.contains id) }
        Db.upsertChannel db updated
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
    return .ok (ok [("removed", toJson removed), ("not_removed", toJson missing),
      ("messages_sent_to_removed_subscribers", toJson false)], events)

private def editChannel (req : Request) (store : Store) (user : User) (rawId : String)
    (archive : Bool := false) : IO ApiResult :=
  store.withEventTx fun db => do
    let initial ← loadChannelState db
    let actor ← match activeUser initial user.id with
      | .ok a => pure a | .error err => return .error err
    let current ← match channelById initial actor rawId with
      | .ok c => pure c | .error err => return .error err
    unless canAdminister actor current do return .error (ApiError.forbidden "Insufficient permission")
    let name ← match (match req.param "new_name" <|> req.param "name" with
      | some name => channelName name
      | none => pure current.name) with
      | .ok v => pure v | .error err => return .error err
    if (initial.channelByName? name).any (·.id != current.id) then
      return .error (ApiError.badRequest "A channel with that name already exists")
    let description ← match channelDescription ((req.param "description").getD current.description) with
      | .ok v => pure v | .error err => return .error err
    let privateParam := if (req.param "is_private").isSome then "is_private" else "invite_only"
    let isPrivate := boolParam req privateParam current.isPrivate
    let isWebPublic := boolParam req "is_web_public" current.isWebPublic
    if isPrivate && isWebPublic then return .error (ApiError.badRequest "A private channel cannot be web-public")
    if isWebPublic && !current.isWebPublic && !actor.isAdministrator then
      return .error (ApiError.forbidden "Insufficient permission")
    let isArchived := archive || boolParam req "is_archived" current.isArchived
    let defaultHistory := current.isPrivate && current.historyPublicToSubscribers
    let settings ← match channelSettings initial.channelFolders req actor current.settings with
      | .ok v => pure v | .error err => return .error err
    let updated := { current with
      name
      description
      isPrivate
      isWebPublic
      isArchived
      historyPublicToSubscribers := !isPrivate || boolParam req "history_public_to_subscribers" defaultHistory
      settings
    }
    let mut defaultIds := initial.defaultChannelIds
    if isArchived || isPrivate || ((req.param "is_default_stream").isSome && !req.bool "is_default_stream") then
      if initial.defaultChannelIds.contains current.id && !actor.isAdministrator then
        return .error (ApiError.forbidden "Insufficient permission to change a default channel")
      defaultIds := defaultIds.filter (· != current.id)
    if req.bool "is_default_stream" then
      match appendDefault defaultIds actor updated with
      | .ok v => defaultIds := v
      | .error err => return .error err
    Db.upsertChannel db updated
    if defaultIds != initial.defaultChannelIds then
      Db.updateRealmDefaults db defaultIds
    let state := { putChannel initial updated with defaultChannelIds := defaultIds }
    let firstMsg? ← Db.getChannelFirstMessage db updated.id
    let firstMessages : Std.HashMap Nat Nat := match firstMsg? with
      | some mid => ({} : Std.HashMap Nat Nat).insert updated.id mid
      | none => {}
    let oldUsers := visibleUsers initial current
    let newUsers := visibleUsers state updated
    let gained := newUsers.filter (fun id => !oldUsers.contains id)
    let lost := oldUsers.filter (fun id => !newUsers.contains id)
    let retained := newUsers.filter oldUsers.contains
    let mut events : Array PendingEvent := #[]
    if !gained.isEmpty then events := events.push (creationEvent state updated gained firstMessages)
    if !lost.isEmpty then events := events.push (removalEvent updated lost)
    let oldData := channelJson initial current firstMessages
    let newData := channelJson state updated firstMessages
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
        events := events.push (channelEvent current "update"
          ([("property", toJson key), ("value", value)] ++ extra) retained)
    if defaultIds != initial.defaultChannelIds then events := events.push (defaultEvent state.users defaultIds)
    return .ok (ok [], events)

private def editSubscription (state : ChatState) (user : User) (streamId : Nat) (key : String)
    (value : Json) : Except ApiError (Subscription × PendingEvent) := do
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
  return (sub, subscriptionEvent "update"
    [("stream_id", toJson channel.id), ("property", toJson key), ("value", value)] #[user.id])

private def editSubscriptions (req : Request) (store : Store) (user : User)
    (rawId : Option String := none) : IO ApiResult :=
  store.withEventTx fun db => do
    let initial ← Db.loadCoreContext db user.id
    let actor ← match activeUser initial user.id with
      | .ok a => pure a | .error err => return .error err
    let updates ← match (match rawId with
      | some raw => do
        let id ← raw.toNat?.toChannelResult (invalidChannel raw)
        let key ← (req.param "property").toChannelResult (ApiError.badRequest "Missing subscription property")
        unless (req.param "value").isSome do throw (ApiError.badRequest "Missing subscription value")
        pure #[Json.mkObj [("stream_id", toJson id), ("property", toJson key), ("value", settingsValue req "value")]]
      | none =>
        (req.get (α := Array Json) "subscription_data").toChannelResult (ApiError.badRequest "Invalid subscription data")) with
      | .ok v => pure v | .error err => return .error err
    let mut state := initial
    let mut events : Array PendingEvent := #[]
    for update in updates do
      let raw := field update "stream_id" .null
      let id ← match (raw.getNat?.toOption <|> raw.getStr?.toOption.bind String.toNat?).toChannelResult
          (ApiError.badRequest "Invalid stream_id") with
        | .ok v => pure v | .error err => return .error err
      let key ← match (jget (α := String) update "property").toChannelResult
          (ApiError.badRequest "Invalid subscription property") with
        | .ok v => pure v | .error err => return .error err
      let value ← match (update.getObjVal? "value").mapError (fun _ => ApiError.badRequest "Missing subscription value") with
        | .ok v => pure v | .error err => return .error err
      let (sub, event) ← match editSubscription state actor id key value with
        | .ok v => pure v | .error err => return .error err
      Db.upsertSubscription db sub
      state := putSubscription state sub
      events := events.push event
    return .ok (ok [], events)

private def listChannels (req : Request) (store : Store) (user : User) : IO ApiResult :=
  store.withRead fun db => do
    let state ← loadChannelState db
    let firstMessages ← Db.listChannelFirstMessages db
    let user ← match activeUser state user.id with
      | .ok u => pure u | .error err => return .error err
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
    return .ok (ok [("streams", toJson (channels.map (channelJson state · firstMessages)))])

private def topics (req : Request) (store : Store) (user : User) (rawId : String) : IO ApiResult :=
  store.withRead fun db => do
    let some current := (← Db.getUserById db user.id).filter (·.active)
      | return .error (ApiError.unauthorized "Unknown user")
    let some cid := rawId.toNat? | return .error (invalidChannel rawId)
    let some channel ← Db.getChannelById db cid | return .error (invalidChannel rawId)
    unless channel.canReadBy current do return .error (invalidChannel rawId)
    let sub? ← Db.getSubscription db current.id channel.id
    let fullHistory := !channel.isPrivate || channel.historyPublicToSubscribers
    let rows ← Db.listChannelTopics db channel.id fullHistory current.id (sub?.map (·.historyStartId))
    let mut indexed : Std.HashMap String (Nat × String) := {}
    for (rawTopic, maxId) in rows do
      let canonical := rawTopic.toLower
      if (indexed[canonical]?.map Prod.fst |>.getD 0) < maxId then
        let topic ← if rawTopic.isEmpty && !req.bool "allow_empty_topic_name" then do
            pure (emptyTopicDisplayName (← Db.getRealm db).realmSettings)
          else pure rawTopic
        indexed := indexed.insert canonical (maxId, topic)
    let newest := (indexed.toArray.map Prod.snd).qsort (fun a b => a.1 > b.1)
    return .ok (ok [("topics", toJson (newest.map (fun (id, topic) =>
      Json.mkObj [("name", toJson topic), ("max_id", toJson id)])))])

private def setTopicPreference (store : Store) (user : User) (rawId rawTopic : String) (policy : Nat) :
    IO ApiResult := do
  let now ← unixSeconds
  store.withEventTx fun db => do
    let some actor := (← Db.getUserById db user.id).filter (·.active)
      | return .error (ApiError.unauthorized "Unknown user")
    if policy > 3 then return .error (ApiError.badRequest "Invalid topic visibility policy")
    let topic := normalizeTopic (← Db.getRealm db).realmSettings rawTopic
    if topic.length > 60 then return .error (ApiError.badRequest "Topic name is too long")
    let some cid := rawId.toNat? | return .error (invalidChannel rawId)
    let some channel ← Db.getChannelById db cid | return .error (invalidChannel rawId)
    let userPrefs ← Db.listUserTopicPrefs db actor.id
    let old := userPrefs.find? fun p => p.channelId == channel.id && p.topic.toLower == topic.toLower
    unless policy == 0 && old.isSome do
      unless channel.canReadBy actor do return .error (invalidChannel rawId)
    if (old.map TopicPreference.visibilityPolicy |>.getD 0) == policy then return .ok (ok [], #[])
    let pref : TopicPreference := {
      userId := actor.id, channelId := channel.id, topic, visibilityPolicy := policy, lastUpdated := now
    }
    Db.deleteTopicPrefCi db actor.id channel.id topic
    if policy != 0 then
      Db.upsertTopicPref db pref
    let event : PendingEvent := {
      data := setField (topicPreferenceJson pref) "type" (toJson "user_topic")
      audience := some #[actor.id]
    }
    return .ok (ok [], #[event])

private def membership (store : Store) (user : User) (rawUser rawChannel : String) : IO ApiResult :=
  store.withRead fun db => do
    let some current := (← Db.getUserById db user.id).filter (·.active)
      | return .error (ApiError.unauthorized "Unknown user")
    let some cid := rawChannel.toNat? | return .error (invalidChannel rawChannel)
    let some channel ← Db.getChannelById db cid | return .error (invalidChannel rawChannel)
    unless canSee current channel do return .error (invalidChannel rawChannel)
    let some userId := (if rawUser == "me" then some user.id else rawUser.toNat?)
      | return .error (ApiError.badRequest "Invalid user ID")
    unless (← Db.getUserById db userId).isSome do return .error (ApiError.badRequest "Invalid user ID")
    return .ok (ok [("is_subscribed", toJson (channel.subscribers.contains userId))])

private def deleteTopic (req : Request) (store : Store) (user : User) (rawId : String) : IO ApiResult :=
  store.withEventTx fun db => do
    let state ← loadChannelState db
    let subs ← Db.listSubscriptions db
    let state := { state with subscriptions := subs }
    let actor ← match activeUser state user.id with
      | .ok a => pure a | .error err => return .error err
    let channel ← match channelById state actor rawId true with
      | .ok c => pure c | .error err => return .error err
    unless actor.isAdministrator do return .error (ApiError.forbidden "Insufficient permission")
    let some rawTopic := req.param "topic_name" | return .error (ApiError.badRequest "Missing topic_name")
    let topic := normalizeTopic state.realmSettings rawTopic
    if topic.length > 60 then return .error (ApiError.badRequest "Topic name is too long")
    let topicMsgs ← Db.listMessagesByChannelTopic db channel.id topic
    let toDelete := topicMsgs.filter (state.canReadMessage actor.id)
    let remaining := topicMsgs.filter (!state.canReadMessage actor.id ·)
    let mut events : Array PendingEvent := #[]
    for message in toDelete do
      let audience := (state.users.filter (fun recipient =>
        state.canReadMessage recipient.id message)).map (·.id)
      let data := Json.mkObj [("type", toJson "delete_message"), ("message_type", toJson "stream"),
        ("stream_id", toJson channel.id), ("topic", toJson message.topic),
        ("message_id", toJson message.id), ("message_ids", toJson #[message.id])]
      events := events.push { audience := some audience, data }
    Db.deleteMessagesByIds db (toDelete.map (·.id))
    let prefs ← Db.listChannelTopicPrefs db channel.id topic
    for pref in prefs do
      if !remaining.any (state.canReadMessage pref.userId) then
        Db.deleteTopicPrefCi db pref.userId pref.channelId pref.topic
        let data := topicPreferenceJson { pref with visibilityPolicy := 0 }
        events := events.push { data := setField data "type" (toJson "user_topic"), audience := some #[pref.userId] }
    return .ok (ok [("complete", toJson true)], events)

private def changeDefault (req : Request) (store : Store) (user : User) : IO ApiResult :=
  store.withEventTx fun db => do
    let state ← loadChannelState db
    let actor ← match activeUser state user.id with
      | .ok a => pure a | .error err => return .error err
    unless actor.isAdministrator do return .error (ApiError.forbidden "Insufficient permission")
    let channel ← match channelById state actor (req.string "stream_id") with
      | .ok c => pure c | .error err => return .error err
    let nextDefaults ← if req.method == "POST" then
        match appendDefault state.defaultChannelIds actor channel with
        | .ok v => pure v | .error err => return .error err
      else pure (state.defaultChannelIds.filter (· != channel.id))
    if nextDefaults != state.defaultChannelIds then
      Db.updateRealmDefaults db nextDefaults
      return .ok (ok [], #[defaultEvent state.users nextDefaults])
    else
      return .ok (ok [], #[])

private def folderEvent (op : String) (values : List (String × Json)) : PendingEvent :=
  { data := Json.mkObj ([("type", toJson "channel_folder"), ("op", toJson op)] ++ values) }

private def folderName (folders : Array ChannelFolder) (raw : String) (currentId : Nat := 0) :
    Except ApiError String := do
  let name ← channelName raw
  if folders.any (fun folder =>
      folder.id != currentId && !folder.isArchived && folder.name.toLower == name.toLower) then
    throw (ApiError.badRequest "A channel folder with that name already exists")
  return name

private def createFolder (req : Request) (store : Store) (user : User) : IO ApiResult := do
  let now ← unixSeconds
  store.withEventTx fun db => do
    let some actor := (← Db.getUserById db user.id).filter (·.active)
      | return .error (ApiError.unauthorized "Unknown user")
    unless actor.isAdministrator do return .error (ApiError.forbidden "Insufficient permission")
    let folders ← Db.listChannelFolders db
    let name ← match folderName folders (req.string "name") with
      | .ok v => pure v | .error err => return .error err
    let description ← match channelDescription (req.string "description") with
      | .ok v => pure v | .error err => return .error err
    let id := folders.foldl (fun maxId folder => max maxId folder.id) 0 + 1
    let folder : ChannelFolder := { id, name, description, creatorId := actor.id, createdAt := now, order := id }
    Db.upsertChannelFolder db folder
    return .ok (ok [("channel_folder_id", toJson id)],
      #[folderEvent "add" [("channel_folder", channelFolderJson folder)]])

private def editFolder (req : Request) (store : Store) (user : User) (rawId : String) : IO ApiResult :=
  store.withEventTx fun db => do
    let some actor := (← Db.getUserById db user.id).filter (·.active)
      | return .error (ApiError.unauthorized "Unknown user")
    unless actor.isAdministrator do return .error (ApiError.forbidden "Insufficient permission")
    let folders ← Db.listChannelFolders db
    let some folder := rawId.toNat?.bind (fun id => folders.find? (·.id == id))
      | return .error (ApiError.badRequest "Invalid channel folder ID")
    let isArchived := boolParam req "is_archived" folder.isArchived
    let name ← match (if isArchived then channelName ((req.param "name").getD folder.name)
      else folderName folders ((req.param "name").getD folder.name) folder.id) with
      | .ok v => pure v | .error err => return .error err
    let description ← match channelDescription ((req.param "description").getD folder.description) with
      | .ok v => pure v | .error err => return .error err
    if isArchived && !folder.isArchived then
      let channels ← Db.listChannels db
      if channels.any (fun channel => jget (α := Nat) channel.settings "folder_id" == some folder.id) then
        return .error (ApiError.badRequest "Remove all channels from this folder before archiving it")
    let updated := { folder with name, description, isArchived }
    Db.upsertChannelFolder db updated
    let values := (if name != folder.name then [("name", toJson name)] else []) ++
      (if description != folder.description then
        [("description", toJson description), ("rendered_description", toJson (Markdown.render description))] else []) ++
      (if isArchived != folder.isArchived then [("is_archived", toJson isArchived)] else [])
    let events := if values.isEmpty then #[] else
      #[folderEvent "update" [("channel_folder_id", toJson folder.id), ("data", Json.mkObj values)]]
    return .ok (ok [], events)

private def reorderFolders (req : Request) (store : Store) (user : User) : IO ApiResult :=
  store.withEventTx fun db => do
    let some actor := (← Db.getUserById db user.id).filter (·.active)
      | return .error (ApiError.unauthorized "Unknown user")
    unless actor.isAdministrator do return .error (ApiError.forbidden "Insufficient permission")
    let some order := req.get (α := Array Nat) "order"
      | return .error (ApiError.badRequest "Invalid order mapping")
    let folders ← Db.listChannelFolders db
    unless order.size == folders.size && folders.all (fun folder => order.contains folder.id) do
      return .error (ApiError.badRequest "Invalid order mapping")
    for folder in folders do
      let nextOrder := (order.findIdx? (· == folder.id)).getD folder.order
      if nextOrder != folder.order then
        Db.upsertChannelFolder db { folder with order := nextOrder }
    return .ok (ok [], #[folderEvent "reorder" [("order", toJson order)]])

def dispatch (req : Request) (store : Store) (user : User) : IO (Option ApiResult) := do
  match req.method, req.path with
  | "GET", ["streams"] | "GET", ["channels"] =>
    return some (← listChannels req store user)
  | "GET", ["get_stream_id"] =>
    let name := req.string "stream"
    return some (← store.withRead fun db => do
      let some current := (← Db.getUserById db user.id).filter (·.active)
        | return .error (invalidChannel name)
      let some channel ← Db.getChannelByName db name | return .error (invalidChannel name)
      unless canSee current channel do return .error (invalidChannel name)
      return .ok (ok [("stream_id", toJson channel.id)]))
  | "POST", ["channels", "create"] => return some (← subscribe req store user true)
  | "POST", ["channel_folders", "create"] => return some (← createFolder req store user)
  | "GET", ["channel_folders"] =>
    let folders ← store.withReadIO Db.listChannelFolders
    return some (.ok (ok [("channel_folders", channelFoldersJsonFrom folders (req.bool "include_archived"))]))
  | "PATCH", ["channel_folders"] => return some (← reorderFolders req store user)
  | "PATCH", ["channel_folders", rawId] => return some (← editFolder req store user rawId)
  | "GET", ["streams", rawId] | "GET", ["channels", rawId] | "HEAD", ["streams", rawId] =>
    return some (← store.withRead fun db => do
      let some current := (← Db.getUserById db user.id).filter (·.active)
        | return .error (invalidChannel rawId)
      let some cid := rawId.toNat? | return .error (invalidChannel rawId)
      let some channel ← Db.getChannelById db cid | return .error (invalidChannel rawId)
      unless canSee current channel do return .error (invalidChannel rawId)
      let users ← Db.listUsers db
      let firstMsg? ← Db.getChannelFirstMessage db cid
      let firstMessages : Std.HashMap Nat Nat := match firstMsg? with
        | some mid => ({} : Std.HashMap Nat Nat).insert cid mid
        | none => {}
      return .ok (ok [("stream", channelJson { users } channel firstMessages)]))
  | "PATCH", ["streams", rawId] | "PATCH", ["channels", rawId] =>
    return some (← editChannel req store user rawId)
  | "DELETE", ["streams", rawId] | "DELETE", ["channels", rawId] =>
    return some (← editChannel req store user rawId true)
  | "GET", ["streams", rawId, "members"] | "GET", ["channels", rawId, "members"] =>
    return some (← store.withRead fun db => do
      let some current := (← Db.getUserById db user.id).filter (·.active)
        | return .error (invalidChannel rawId)
      let some cid := rawId.toNat? | return .error (invalidChannel rawId)
      let some channel ← Db.getChannelById db cid | return .error (invalidChannel rawId)
      unless canSee current channel do return .error (invalidChannel rawId)
      let users ← Db.listUsers db
      let members := if channel.canReadBy current then subscribers { users } channel else #[]
      return .ok (ok [("subscribers", toJson members)]))
  | "GET", ["users", "me", rawId, "topics"] | "GET", ["streams", rawId, "topics"]
  | "GET", ["channels", rawId, "topics"] =>
    return some (← topics req store user rawId)
  | "POST", ["streams", rawId, "delete_topic"] =>
    return some (← deleteTopic req store user rawId)
  | "GET", ["users", "me", "subscriptions"] =>
    return some (← store.withRead fun db => do
      let state ← Db.loadCoreContext db user.id
      let firstMessages ← Db.listChannelFirstMessages db
      let current ← match activeUser state user.id with
        | .ok u => pure u | .error err => return .error err
      let channels := state.channels.filter (fun channel => channel.subscribers.contains current.id)
      let encode (channel : Channel) : Json :=
        let data := subscriptionJson state current channel firstMessages
        match req.string "include_subscribers", data with
        | "partial", .obj fields =>
          .obj (fields.erase "subscribers" |>.insert "partial_subscribers" (toJson (subscribers state channel)))
        | "true", _ => data
        | _, .obj fields => .obj (fields.erase "subscribers")
        | _, _ => data
      return .ok (ok [("subscriptions", toJson (channels.map encode))]))
  | "POST", ["users", "me", "subscriptions"] => return some (← subscribe req store user)
  | "DELETE", ["users", "me", "subscriptions"] => return some (← unsubscribe req store user)
  | "POST", ["users", "me", "subscriptions", "properties"] => return some (← editSubscriptions req store user)
  | "PATCH", ["users", "me", "subscriptions", "muted_topics"] =>
    let channelId ← match req.param "stream_id" with
      | some id => pure (some id)
      | none =>
        let ch? ← store.withReadIO (Db.getChannelByName · (req.string "stream"))
        pure (ch?.map (toString ·.id))
    let policy := if req.string "op" == "remove" then 0 else 1
    return some (← setTopicPreference store user (channelId.getD "") (req.string "topic") policy)
  | "PATCH", ["users", "me", "subscriptions", rawId] =>
    return some (← editSubscriptions req store user (some rawId))
  | "GET", ["users", rawUser, "subscriptions", rawId] =>
    return some (← membership store user rawUser rawId)
  | "GET", ["users", rawUser, "channels"] | "GET", ["users", rawUser, "subscribed_channels"] =>
    return some (← store.withRead fun db => do
      let some current := (← Db.getUserById db user.id).filter (·.active)
        | return .error ApiError.unauthorized
      let some userId := rawUser.toNat? | return .error (ApiError.badRequest "Invalid user ID")
      unless (← Db.getUserById db userId).isSome do return .error (ApiError.badRequest "Invalid user ID")
      let channels ← Db.listChannels db
      let visible := channels.filter (fun channel => channel.subscribers.contains userId && canSee current channel)
      return .ok (ok [("subscribed_channel_ids", toJson (visible.map (·.id)))]))
  | "POST", ["user_topics"] | "PATCH", ["user_topics"] =>
    match req.nat "visibility_policy" with
    | some policy =>
      return some (← setTopicPreference store user (req.string "stream_id") (req.string "topic") policy)
    | none => return some (.error (ApiError.badRequest "Invalid topic visibility policy"))
  | "POST", ["default_streams"] | "DELETE", ["default_streams"] =>
    return some (← changeDefault req store user)
  | _, _ => return none

end Lip.Channels
