import Lip.Auth
import Lip.Channels
import Lip.Messages
import Lip.Scheduled
import Lip.Preferences
import Lip.Users
import Lip.WebDefaults
import Std.Async
import Std.Data.HashMap

namespace Lip.Realm
open Lean Std.Async

private def objectFields (value : Json) : List (String × Json) :=
  value.getObj?.toOption.map (·.toList) |>.getD []

private def roleGroups (users : Array User) : Array Json :=
  let specifications : Array (Nat × String × (User → Bool) × Array Nat) := #[
    (1, "internet", fun _ => false, #[3]),
    (2, "nobody", fun _ => false, #[]),
    (3, "everyone", fun user => user.role == 600, #[4]),
    (4, "members", fun _ => false, #[5]),
    (5, "fullmembers", fun user => user.role == 400, #[6]),
    (6, "moderators", fun user => user.role == 300, #[7]),
    (7, "administrators", fun user => user.role == 200, #[8]),
    (8, "owners", fun user => user.role == 100, #[])
  ]
  specifications.map fun (id, name, member, subgroups) =>
    Json.mkObj [
      ("id", toJson id), ("name", toJson s!"role:{name}"), ("description", toJson ""),
      ("is_system_group", toJson true), ("deactivated", toJson false),
      ("creator_id", Json.null), ("date_created", Json.null),
      ("members", toJson ((users.filter (fun user => user.active && member user)).map (·.id))),
      ("direct_subgroup_ids", toJson subgroups),
      ("can_manage_group", toJson (2 : Nat)), ("can_add_members_group", toJson (2 : Nat)),
      ("can_remove_members_group", toJson (2 : Nat)), ("can_join_group", toJson (2 : Nat)),
      ("can_leave_group", toJson (2 : Nat)), ("can_mention_group", toJson (2 : Nat))
    ]

private def directConversations (state : ChatState) (user : User) : Array Json := Id.run do
  let mut conversations : Std.HashMap (List Nat) Nat := {}
  for message in state.messages do
    if let .direct participants := message.recipient then
      if state.canReadMessage user.id message then
        let participants := participants.filter (· != user.id)
        let key := if participants.isEmpty then [user.id] else participants.toList.mergeSort
        let id := max message.id (conversations[key]?.getD 0)
        conversations := conversations.insert key id
  return (conversations.toArray.qsort (fun a b => a.2 > b.2)).map fun (ids, messageId) =>
    Json.mkObj [("max_message_id", toJson messageId), ("user_ids", toJson ids)]

def serverSettings (realm : RealmMeta) (baseUrl : String) : Json := ok [
  ("zulip_version", toJson "13.3"), ("zulip_feature_level", toJson (517 : Nat)),
  ("zulip_merge_base", toJson "13.3"), ("realm_name", toJson realm.realmName),
  ("realm_uri", toJson baseUrl), ("realm_url", toJson baseUrl),
  ("realm_icon", toJson "/static/favicon.svg"),
  ("realm_description", toJson ((jget realm.realmSettings "description" : Option String).getD "")),
  ("authentication_methods", Json.mkObj [("password", toJson true), ("email", toJson true)]),
  ("external_authentication_methods", Json.arr #[]),
  ("email_auth_enabled", toJson true), ("require_email_format_usernames", toJson true),
  ("realm_web_public_access_enabled", toJson false), ("is_incompatible", toJson false),
  ("push_notifications_enabled", toJson false), ("server_generation", toJson (1 : Nat))
]

private def initialState (state : ChatState) (firstMessages : Std.HashMap Nat Nat)
    (user : User) (baseUrl queueId : String) (cursor : Int)
    (presence : List (String × Json)) : Json :=
  let canCreate := !user.isGuest
  let channels := state.channels.filter (Channels.canSeeChannel state user)
  let subscribed := channels.filter (·.subscribers.contains user.id)
  let remaining := channels.filter (fun c => !c.subscribers.contains user.id)
  let unsubscribed := remaining.filter (fun c => (state.subscription? user.id c.id).isSome && !c.isPrivate)
  let neverSubscribed := remaining.filter (fun c => !unsubscribed.any (·.id == c.id))
  let messages := state.messages.filter (state.canReadMessage user.id)
  let settings := Json.mkObj (objectFields WebDefaults.userSettings ++ objectFields user.settings)
  let channelList := channels.map (Channels.channelJson state · firstMessages)
  let avatar := user.publicAvatarUrl.getD ""
  ok (presence ++ Scheduled.initialJson state user.id ++ Preferences.initialJson user ++ [
    ("queue_id", toJson queueId), ("last_event_id", toJson cursor),
    ("event_queue_longpoll_timeout_seconds", toJson (30 : Nat)),
    ("server_generation", toJson (1 : Nat)), ("max_message_id", toJson (messages.foldl (fun acc m => max acc m.id) 0)),
    ("user_id", toJson user.id), ("email", toJson user.email), ("delivery_email", toJson user.email),
    ("full_name", toJson user.fullName), ("avatar_source", toJson (if user.avatarUrl.isSome then "U" else "G")),
    ("avatar_url", toJson avatar), ("avatar_url_medium", toJson avatar),
    ("is_owner", toJson (user.role == 100)), ("is_admin", toJson user.isAdministrator),
    ("is_moderator", toJson user.isModerator), ("is_guest", toJson user.isGuest),
    ("role", toJson user.role), ("can_create_streams", toJson canCreate),
    ("can_create_private_streams", toJson canCreate), ("can_create_public_streams", toJson canCreate),
    ("can_create_web_public_streams", toJson false), ("can_invite_others_to_realm", toJson false),
    ("realm_name", toJson state.realmName), ("realm_url", toJson baseUrl), ("realm_uri", toJson baseUrl),
    ("realm_description", toJson ((jget state.realmSettings "description" : Option String).getD "")),
    ("empty_topic_display_name", toJson (emptyTopicDisplayName state.realmSettings)),
    ("realm_users", toJson ((state.users.filter (·.active)).map Auth.person)),
    ("realm_non_active_users", toJson ((state.users.filter (!·.active)).map Auth.person)),
    ("realm_user_groups", toJson (roleGroups state.users)),
    ("realm_default_streams", toJson (if user.isGuest then #[] else Channels.defaultChannelIds state)),
    ("channel_folders", Channels.channelFoldersJson state),
    ("subscriptions", toJson (subscribed.map (Channels.subscriptionJson state user · firstMessages))),
    ("unsubscribed", toJson (unsubscribed.map (Channels.subscriptionJson state user · firstMessages))),
    ("never_subscribed", toJson (neverSubscribed.map (Channels.neverSubscribedJson state user · firstMessages))),
    ("streams", toJson channelList), ("user_settings", settings),
    ("drafts", toJson ((state.drafts.filter (·.userId == user.id)).map Users.draftJson)),
    ("user_topics", toJson ((state.topicPrefs.filter (·.userId == user.id)).map Channels.topicPreferenceJson)),
    ("user_status", Json.mkObj (state.userStatuses.toList.map fun entry => (toString entry.userId, Users.statusJson entry))),
    ("recent_private_conversations", toJson (directConversations state user)),
    ("unread_msgs", Messages.unreadState state user.id),
    ("starred_messages", toJson ((messages.filter (fun message => (message.flagsFor user.id).contains "starred")).map (·.id)))
  ])

def register (store : Store) (presence : Users.Presence) (baseUrl : String) (req : Request)
    (user : User) : IO ApiResult := do
  let eventTypes : Option (Array String) := req.get "event_types"
  if (req.param "event_types").isSome && eventTypes.isNone then
    return .error (ApiError.badRequest "Invalid event_types")
  let queueId ← randomToken 16
  let snapshotResult ← store.registerWith user.id queueId { eventTypes } fun db => do
    let realm ← Db.getRealm db
    let users ← Db.listUsers db
    let some liveUser := (users.find? (·.id == user.id)).filter (·.active)
      | return .error ApiError.unauthorized
    let channels ← Db.listChannels db
    let firstMessages ← Db.listChannelFirstMessages db
    let channelFolders ← Db.listChannelFolders db
    let subscriptions ← Db.listUserSubscriptions db user.id
    let topicPrefs ← Db.listUserTopicPrefs db user.id
    let userStatuses ← Db.listUserStatuses db
    let drafts ← Db.listUserDrafts db user.id
    let scheduledMessages ← Db.listUserScheduledMessages db user.id
    let reminders ← Db.listUserReminders db user.id
    let mut messages ← Db.listMessagesForUser db user.id
    let missingReminderIds := (reminders.map (·.messageId)).filter fun mid =>
      !messages.any (·.id == mid)
    if !missingReminderIds.isEmpty then
      let extra ← Db.listMessagesByIds db (missingReminderIds.toList.eraseDups.toArray)
      messages := messages ++ extra
    let state : ChatState := {
      realmName := realm.realmName
      realmSettings := realm.realmSettings
      defaultChannelIds := realm.defaultChannelIds
      users
      channels
      channelFolders
      subscriptions
      messages
      topicPrefs
      userStatuses
      drafts
      scheduledMessages
      reminders
      nextUserId := realm.nextUserId
      nextChannelId := realm.nextChannelId
      nextMessageId := realm.nextMessageId
    }
    return .ok (state, firstMessages, liveUser)
  match snapshotResult with
  | .error err => return .error err
  | .ok ((state, firstMessages, liveUser), cursor, rev) =>
    let presence ← Users.presenceSnapshot presence
    return .ok ((initialState state firstMessages liveUser baseUrl queueId cursor presence).setObjValAs! "snapshot_rev" rev)

private def poll (store : Store) (userId : Nat) (queueId : String) (lastId : Int) (immediate : Bool) :
    ContextAsync ApiResult := do
  let pending ← store.pollReady userId queueId lastId
  let .ok pending := pending | return pending.map (fun _ => Json.null)
  if immediate || !pending.events.isEmpty then return .ok (ok [("events", toJson pending.events)])
  for _ in [:300] do
    if (← IO.getTaskState pending.changed) == .finished || (← ContextAsync.isCancelled) then break
    Std.Async.sleep (Std.Time.Millisecond.Offset.ofInt 100)
  return (← store.poll userId queueId lastId).map (fun events => ok [("events", toJson events)])

def dispatch (req : Request) (store : Store) (presence : Users.Presence)
    (baseUrl : String) (user : User) : ContextAsync (Option ApiResult) := do
  match req.method, req.path with
  | "POST", ["register"] => return some (← register store presence baseUrl req user)
  | "GET", ["events"] =>
    let some queueId := req.param "queue_id" | return some (.error (ApiError.badRequest "Missing queue_id"))
    return some (← poll store user.id queueId ((req.int "last_event_id").getD (-1)) (req.bool "dont_block"))
  | "DELETE", ["events"] =>
    let some queueId := req.param "queue_id" | return some (.error (ApiError.badRequest "Missing queue_id"))
    return some ((← store.deleteQueue user.id queueId).map fun _ => ok [])
  | "GET", ["user_groups"] =>
    let users ← store.withReadIO Db.listUsers
    return some (.ok (ok [("user_groups", toJson (roleGroups users))]))
  | "GET", ["realm", "emoji"] => return some (.ok (ok [("emoji", Json.mkObj [])]))
  | "GET", ["realm", "linkifiers"] => return some (.ok (ok [("linkifiers", Json.arr #[])]))
  | "GET", ["realm", "profile_fields"] => return some (.ok (ok [("custom_fields", Json.arr #[])]))
  | _, _ => return none

end Lip.Realm
