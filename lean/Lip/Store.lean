module

public import Lip.Model
import LipDb
import LipDb.Migrations
import Pg
import Std.Data.HashMap
import Std.Sync.Mutex

public section

namespace Lip

open Lean Std.Async System

structure QueueOptions where
  eventTypes : Option (Array String) := none
  accepts : Json → Bool := fun _ => true

structure QueuePoll where
  events : Array Json
  changed : Task (Option Unit)

private structure QueuedEvent where
  id : Nat
  data : Json

private structure Queue where
  userId : Nat
  options : QueueOptions
  lastPollMs : Nat
  nextEventId : Nat := 0
  events : Array QueuedEvent := #[]
  changed : IO.Promise Unit

private abbrev CheckedDb := Pgx.Typed.CheckedConnection LipDb.database

private structure StoreState where
  chat : ChatState
  db : CheckedDb
  closed : Bool := false
  queues : Std.HashMap String Queue := {}

structure Store where
  private config : Pg.ConnectConfig
  private exclusiveLock : Bool
  private state : Std.Mutex StoreState

namespace Store

private def lipBootstrapLockKey : Int64 := 76697020

private def lipAdvisoryLockKey : Int64 := 76697021

private def queueLifetimeMs : Nat := 20 * 60 * 1000

private def queueLimit : Nat := 20

private def backlogLimit : Nat := 4096

private def queueMissing (queueId : String) : ApiError :=
  { status := 400, code := "BAD_EVENT_QUEUE_ID", msg := s!"Bad event queue ID: {queueId}" }

private def toInt64 (n : Nat) : Int64 := Int64.ofNat n

private def fromInt64 (n : Int64) : Nat := n.toInt.toNat

private def toInt32 (n : Nat) : Int32 := Int32.ofNat n

private def fromInt32 (n : Int32) : Nat := n.toInt.toNat

private def toPgInt8Array (arr : Array Nat) : LipDb.Types.PgCatalogInt8 :=
  arr.map (fun n => some (toInt64 n))

private def fromPgInt8Array (arr : LipDb.Types.PgCatalogInt8) : Array Nat :=
  arr.filterMap (fun o => o.map fromInt64)

private def toPgTextArray (arr : Array String) : LipDb.Types.PgCatalogText :=
  arr.map some

private def fromPgTextArray (arr : LipDb.Types.PgCatalogText) : Array String :=
  arr.filterMap id

private def encodeRecipient : Recipient →
    (LipDb.Types.LipRecipientKind × Option Int64 × LipDb.Types.PgCatalogInt8)
  | .channel id => (.channel, some (toInt64 id), #[])
  | .direct users => (.direct, none, toPgInt8Array users)

private def decodeRecipient (kind : LipDb.Types.LipRecipientKind)
    (channelId : Option Int64) (directUsers : LipDb.Types.PgCatalogInt8) :
    Except String Recipient :=
  match kind, channelId with
  | .channel, some id => .ok (.channel (fromInt64 id))
  | .channel, none => .error "channel recipient row is missing channel_id"
  | .direct, _ => .ok (.direct (fromPgInt8Array directUsers))

private def decodeJson (label raw : String) : Except String Json :=
  (Json.parse raw).mapError fun err => s!"Invalid JSON in {label}: {err}"

private def decodeJsonAs [FromJson α] (label raw : String) : Except String α := do
  let json ← decodeJson label raw
  (fromJson? json).mapError fun err => s!"Invalid JSON structure in {label}: {err}"

private def indexBy [BEq κ] [Hashable κ] (keyOf : α → κ) (items : Array α) : Std.HashMap κ α :=
  items.foldl (init := {}) fun acc item => acc.insert (keyOf item) item

private def diffRemoved [BEq κ] [Hashable κ] (keyOf : α → κ) (prev next : Array α) : Array κ := Id.run do
  let nextMap := indexBy keyOf next
  let mut removed : Array κ := #[]
  for item in prev do
    let k := keyOf item
    if !nextMap.contains k then
      removed := removed.push k
  return removed

private def diffUpserted [BEq κ] [Hashable κ] [BEq α] (keyOf : α → κ) (prev next : Array α) : Array α := Id.run do
  let prevMap := indexBy keyOf prev
  let mut changed : Array α := #[]
  for item in next do
    let k := keyOf item
    match prevMap[k]? with
    | some old => if old != item then changed := changed.push item
    | none => changed := changed.push item
  return changed

private def realmChanged (prev next : ChatState) : Bool :=
  prev.realmName != next.realmName ||
  prev.realmSettings.compress != next.realmSettings.compress ||
  prev.defaultChannelIds != next.defaultChannelIds ||
  prev.nextUserId != next.nextUserId ||
  prev.nextChannelId != next.nextChannelId ||
  prev.nextMessageId != next.nextMessageId ||
  prev.nextDraftId != next.nextDraftId ||
  prev.nextScheduledMessageId != next.nextScheduledMessageId ||
  prev.nextReminderId != next.nextReminderId ||
  prev.nextUploadId != next.nextUploadId

private def formatTxFailure (context : String) (failure : Pg.Transaction.Failure) : String :=
  match failure.error? with
  | some err => s!"{context}: {err}"
  | none => s!"{context}: {reprStr failure}"

private def liftTyped (context : String) (result : Except Pgx.Typed.Error α) :
    Async (Except Pg.Error α) :=
  match result with
  | .ok value => pure (.ok value)
  | .error (.postgres err) => pure (.error err)
  | .error err => throw (IO.userError s!"{context}: {err}")

private def execChecked (context : String)
    (action : Async (Except Pgx.Typed.Error Pgx.Typed.CommandResult)) :
    Async (Except Pg.Error Unit) := do
  match ← liftTyped context (← action) with
  | .ok _ => pure (.ok ())
  | .error err => pure (.error err)

private def connectAndAttach (config : Pg.ConnectConfig) (exclusiveLock : Bool) :
    Async CheckedDb := do
  let raw ← Pg.connect config
  try
    -- Serialize idempotent schema creation across concurrent startups.
    match ← raw.withTransaction {} fun conn => do
      match ← conn.exec s!"SELECT pg_advisory_xact_lock({lipBootstrapLockKey})" with
      | .error err => return .error err
      | .ok _ =>
        match ← conn.exec LipDb.Migrations.initialSql with
        | .error err => return .error err
        | .ok _ => return .ok ()
    with
    | .ok () => pure ()
    | .error failure => throw (IO.userError (formatTxFailure "Could not initialize Lip schema" failure))
    let db ← match ← LipDb.attach raw with
      | .ok checked => pure checked
      | .error err => throw (IO.userError s!"Could not attach Lip schema: {err}")
    if exclusiveLock then
      match ← LipDb.Queries.AcquireLock.run db { lockKey := lipAdvisoryLockKey } with
      | .error err => throw (IO.userError s!"Could not acquire Lip database lock: {err}")
      | .ok row =>
        unless row.val.acquired == some true do
          throw (IO.userError "The Lip database is already open by another process")
    return db
  catch error =>
    try raw.close catch _ => pure ()
    throw error

private def loadChatState (db : CheckedDb) : Async (Option ChatState) := do
  let result ← db.raw.withTransaction { readOnly := true } fun _ => do
    let realmOpt ← match ← liftTyped "get_realm" (← LipDb.Queries.GetRealm.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let some realmRow := realmOpt | return .ok none
    let userRows ← match ← liftTyped "list_users" (← LipDb.Queries.ListUsers.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let sessionRows ← match ← liftTyped "list_sessions" (← LipDb.Queries.ListSessions.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let extRows ← match ← liftTyped "list_external_identities" (← LipDb.Queries.ListExternalIdentities.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let grantRows ← match ← liftTyped "list_oauth_grants" (← LipDb.Queries.ListOauthGrants.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let channelRows ← match ← liftTyped "list_channels" (← LipDb.Queries.ListChannels.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let folderRows ← match ← liftTyped "list_channel_folders" (← LipDb.Queries.ListChannelFolders.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let subRows ← match ← liftTyped "list_subscriptions" (← LipDb.Queries.ListSubscriptions.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let msgRows ← match ← liftTyped "list_messages" (← LipDb.Queries.ListMessages.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let prefRows ← match ← liftTyped "list_topic_prefs" (← LipDb.Queries.ListTopicPrefs.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let statusRows ← match ← liftTyped "list_user_statuses" (← LipDb.Queries.ListUserStatuses.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let draftRows ← match ← liftTyped "list_drafts" (← LipDb.Queries.ListDrafts.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let schedRows ← match ← liftTyped "list_scheduled_messages" (← LipDb.Queries.ListScheduledMessages.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let remRows ← match ← liftTyped "list_reminders" (← LipDb.Queries.ListReminders.run db {}) with
      | .error err => return .error err
      | .ok v => pure v
    let uploadRows ← match ← liftTyped "list_uploads" (← LipDb.Queries.ListUploads.run db {}) with
      | .error err => return .error err
      | .ok v => pure v

    let decodeAll : Except String ChatState := do
      let r := realmRow.val
      let realmSettings ← decodeJson "lip.realm.realm_settings" r.realmSettings
      let users ← userRows.mapM fun row => do
        let u := row.val
        return ({
          id := fromInt64 u.id
          email := u.email
          fullName := u.fullName
          apiKey := u.apiKey
          passwordHash := u.passwordHash
          active := u.active
          role := fromInt32 u.role
          joinedAt := fromInt64 u.joinedAt
          avatarUrl := u.avatarUrl
          isBot := u.isBot
          botOwnerId := u.botOwnerId.map fromInt64
          settings := ← decodeJson "lip.users.settings" u.settings
        } : User)
      let sessions := sessionRows.map fun row =>
        let s := row.val
        ({
          token := s.token
          csrf := s.csrf
          userId := fromInt64 s.userId
          expiresAt := fromInt64 s.expiresAt
        } : Session)
      let externalIdentities := extRows.map fun row =>
        let e := row.val
        ({
          provider := e.provider
          issuer := e.issuer
          subject := e.subject
          email := e.email
          userId := fromInt64 e.userId
          linkedAt := fromInt64 e.linkedAt
        } : ExternalIdentity)
      let oauthGrants := grantRows.map fun row =>
        let g := row.val
        ({
          provider := g.provider
          issuer := g.issuer
          subject := g.subject
          userId := fromInt64 g.userId
          scopes := fromPgTextArray g.scopes
          encryptedToken := g.encryptedToken
          expiresAt := g.expiresAt.map fromInt64
          updatedAt := fromInt64 g.updatedAt
        } : OAuthGrant)
      let channels ← channelRows.mapM fun row => do
        let c := row.val
        return ({
          id := fromInt64 c.id
          name := c.name
          description := c.description
          isPrivate := c.isPrivate
          isArchived := c.isArchived
          isWebPublic := c.isWebPublic
          historyPublicToSubscribers := c.historyPublicToSubscribers
          subscribers := fromPgInt8Array c.subscribers
          creatorId := fromInt64 c.creatorId
          createdAt := fromInt64 c.createdAt
          settings := ← decodeJson "lip.channels.settings" c.settings
        } : Channel)
      let channelFolders := folderRows.map fun row =>
        let f := row.val
        ({
          id := fromInt64 f.id
          name := f.name
          description := f.description
          creatorId := fromInt64 f.creatorId
          createdAt := fromInt64 f.createdAt
          order := fromInt32 f.sortOrder
          isArchived := f.isArchived
        } : ChannelFolder)
      let subscriptions ← subRows.mapM fun row => do
        let s := row.val
        return ({
          userId := fromInt64 s.userId
          channelId := fromInt64 s.channelId
          historyStartId := fromInt64 s.historyStartId
          settings := ← decodeJson "lip.subscriptions.settings" s.settings
        } : Subscription)
      let messages ← msgRows.mapM fun row => do
        let m := row.val
        return ({
          id := fromInt64 m.id
          senderId := fromInt64 m.senderId
          recipient := ← decodeRecipient m.recipientKind m.channelId m.directUserIds
          topic := m.topic
          content := m.content
          timestamp := fromInt64 m.timestamp
          client := m.client
          deliveredTo := fromPgInt8Array m.deliveredTo
          lastEditTimestamp := m.lastEditTimestamp.map fromInt64
          lastMovedTimestamp := m.lastMovedTimestamp.map fromInt64
          editHistory := ← decodeJsonAs "lip.messages.edit_history" m.editHistory
          reactions := ← decodeJsonAs "lip.messages.reactions" m.reactions
          flags := ← decodeJsonAs "lip.messages.flags" m.flags
        } : Message)
      let topicPrefs := prefRows.map fun row =>
        let p := row.val
        ({
          userId := fromInt64 p.userId
          channelId := fromInt64 p.channelId
          topic := p.topic
          visibilityPolicy := fromInt32 p.visibilityPolicy
          lastUpdated := fromInt64 p.lastUpdated
        } : TopicPreference)
      let userStatuses := statusRows.map fun row =>
        let s := row.val
        ({
          userId := fromInt64 s.userId
          text := s.text
          emojiName := s.emojiName
          emojiCode := s.emojiCode
          reactionType := s.reactionType
        } : UserStatus)
      let drafts ← draftRows.mapM fun row => do
        let d := row.val
        return ({
          id := fromInt64 d.id
          userId := fromInt64 d.userId
          recipient := ← decodeRecipient d.recipientKind d.channelId d.directUserIds
          topic := d.topic
          content := d.content
          timestamp := fromInt64 d.timestamp
        } : Draft)
      let scheduledMessages ← schedRows.mapM fun row => do
        let s := row.val
        return ({
          id := fromInt64 s.id
          userId := fromInt64 s.userId
          recipient := ← decodeRecipient s.recipientKind s.channelId s.directUserIds
          topic := s.topic
          content := s.content
          deliveryAt := fromInt64 s.deliveryAt
          client := s.client
          readBySender := s.readBySender
          failed := s.failed
        } : ScheduledMessage)
      let reminders := remRows.map fun row =>
        let rm := row.val
        ({
          id := fromInt64 rm.id
          userId := fromInt64 rm.userId
          messageId := fromInt64 rm.messageId
          scheduledAt := fromInt64 rm.scheduledAt
          note := rm.note
          failed := rm.failed
        } : Reminder)
      let uploads := uploadRows.map fun row =>
        let u := row.val
        ({
          id := fromInt64 u.id
          ownerId := fromInt64 u.ownerId
          path := u.path
          fileName := u.fileName
          contentType := u.contentType
          size := fromInt64 u.size
          timestamp := fromInt64 u.timestamp
        } : Upload)
      return {
        formatVersion := 1
        realmName := r.realmName
        realmSettings
        users
        sessions
        externalIdentities
        oauthGrants
        channels
        channelFolders
        subscriptions
        defaultChannelIds := fromPgInt8Array r.defaultChannelIds
        messages
        topicPrefs
        userStatuses
        drafts
        scheduledMessages
        reminders
        uploads
        nextUserId := fromInt64 r.nextUserId
        nextChannelId := fromInt64 r.nextChannelId
        nextMessageId := fromInt64 r.nextMessageId
        nextDraftId := fromInt64 r.nextDraftId
        nextScheduledMessageId := fromInt64 r.nextScheduledMessageId
        nextReminderId := fromInt64 r.nextReminderId
        nextUploadId := fromInt64 r.nextUploadId
      }

    match decodeAll with
    | .ok chat => return .ok (some chat)
    | .error err => throw (IO.userError s!"Could not decode Lip database state: {err}")
  match result with
  | .ok chatOpt => return chatOpt
  | .error failure => throw (IO.userError (formatTxFailure "Could not read Lip database" failure))

private def persistDiff (db : CheckedDb) (prev next : ChatState)
    (forceRealm : Bool := false) : Async (Except Pg.Transaction.Failure Unit) := do
  let upsertRealm := forceRealm || realmChanged prev next

  let delSessions := diffRemoved Session.token prev.sessions next.sessions
  let delExtIds := diffRemoved (fun e => (e.issuer, e.subject)) prev.externalIdentities next.externalIdentities
  let delGrants := diffRemoved (fun g => (g.provider, g.userId)) prev.oauthGrants next.oauthGrants
  let delSubs := diffRemoved (fun s => (s.userId, s.channelId)) prev.subscriptions next.subscriptions
  let delStatuses := diffRemoved UserStatus.userId prev.userStatuses next.userStatuses
  let delPrefs := diffRemoved (fun p => (p.userId, p.channelId, p.topic)) prev.topicPrefs next.topicPrefs
  let delDrafts := diffRemoved Draft.id prev.drafts next.drafts
  let delSched := diffRemoved ScheduledMessage.id prev.scheduledMessages next.scheduledMessages
  let delReminders := diffRemoved Reminder.id prev.reminders next.reminders
  let delUploads := diffRemoved Upload.id prev.uploads next.uploads
  let delMessages := diffRemoved Message.id prev.messages next.messages
  let delFolders := diffRemoved ChannelFolder.id prev.channelFolders next.channelFolders
  let delChannels := diffRemoved Channel.id prev.channels next.channels
  let delUsers := diffRemoved User.id prev.users next.users

  let upUsers := diffUpserted User.id prev.users next.users
  let upChannels := diffUpserted Channel.id prev.channels next.channels
  let upFolders := diffUpserted ChannelFolder.id prev.channelFolders next.channelFolders
  let upSessions := diffUpserted Session.token prev.sessions next.sessions
  let upExtIds := diffUpserted (fun e => (e.issuer, e.subject)) prev.externalIdentities next.externalIdentities
  let upGrants := diffUpserted (fun g => (g.provider, g.userId)) prev.oauthGrants next.oauthGrants
  let upSubs := diffUpserted (fun s => (s.userId, s.channelId)) prev.subscriptions next.subscriptions
  let upMessages := diffUpserted Message.id prev.messages next.messages
  let upPrefs := diffUpserted (fun p => (p.userId, p.channelId, p.topic)) prev.topicPrefs next.topicPrefs
  let upStatuses := diffUpserted UserStatus.userId prev.userStatuses next.userStatuses
  let upDrafts := diffUpserted Draft.id prev.drafts next.drafts
  let upSched := diffUpserted ScheduledMessage.id prev.scheduledMessages next.scheduledMessages
  let upReminders := diffUpserted Reminder.id prev.reminders next.reminders
  let upUploads := diffUpserted Upload.id prev.uploads next.uploads

  let hasWork := upsertRealm ||
    !delSessions.isEmpty || !delExtIds.isEmpty || !delGrants.isEmpty || !delSubs.isEmpty ||
    !delStatuses.isEmpty || !delPrefs.isEmpty || !delDrafts.isEmpty || !delSched.isEmpty ||
    !delReminders.isEmpty || !delUploads.isEmpty || !delMessages.isEmpty || !delFolders.isEmpty ||
    !delChannels.isEmpty || !delUsers.isEmpty ||
    !upUsers.isEmpty || !upChannels.isEmpty || !upFolders.isEmpty || !upSessions.isEmpty ||
    !upExtIds.isEmpty || !upGrants.isEmpty || !upSubs.isEmpty || !upMessages.isEmpty ||
    !upPrefs.isEmpty || !upStatuses.isEmpty || !upDrafts.isEmpty || !upSched.isEmpty ||
    !upReminders.isEmpty || !upUploads.isEmpty
  unless hasWork do return .ok ()

  db.raw.withTransaction {} fun _ => do
    -- 1. Delete removed child rows before parent rows.
    for token in delSessions do
      if let .error err := ← execChecked "delete_session" (LipDb.Queries.DeleteSession.run db { token }) then
        return .error err
    for (issuer, subject) in delExtIds do
      if let .error err := ← execChecked "delete_external_identity"
          (LipDb.Queries.DeleteExternalIdentity.run db { issuer, subject }) then
        return .error err
    for (provider, userId) in delGrants do
      if let .error err := ← execChecked "delete_oauth_grant"
          (LipDb.Queries.DeleteOauthGrant.run db { provider, userId := toInt64 userId }) then
        return .error err
    for (userId, channelId) in delSubs do
      if let .error err := ← execChecked "delete_subscription"
          (LipDb.Queries.DeleteSubscription.run db { userId := toInt64 userId, channelId := toInt64 channelId }) then
        return .error err
    for userId in delStatuses do
      if let .error err := ← execChecked "delete_user_status"
          (LipDb.Queries.DeleteUserStatus.run db { userId := toInt64 userId }) then
        return .error err
    for (userId, channelId, topic) in delPrefs do
      if let .error err := ← execChecked "delete_topic_pref"
          (LipDb.Queries.DeleteTopicPref.run db { userId := toInt64 userId, channelId := toInt64 channelId, topic }) then
        return .error err
    for id in delDrafts do
      if let .error err := ← execChecked "delete_draft"
          (LipDb.Queries.DeleteDraft.run db { id := toInt64 id }) then
        return .error err
    for id in delSched do
      if let .error err := ← execChecked "delete_scheduled_message"
          (LipDb.Queries.DeleteScheduledMessage.run db { id := toInt64 id }) then
        return .error err
    for id in delReminders do
      if let .error err := ← execChecked "delete_reminder"
          (LipDb.Queries.DeleteReminder.run db { id := toInt64 id }) then
        return .error err
    for id in delUploads do
      if let .error err := ← execChecked "delete_upload"
          (LipDb.Queries.DeleteUpload.run db { id := toInt64 id }) then
        return .error err
    for id in delMessages do
      if let .error err := ← execChecked "delete_message"
          (LipDb.Queries.DeleteMessage.run db { id := toInt64 id }) then
        return .error err
    for id in delFolders do
      if let .error err := ← execChecked "delete_channel_folder"
          (LipDb.Queries.DeleteChannelFolder.run db { id := toInt64 id }) then
        return .error err
    for id in delChannels do
      if let .error err := ← execChecked "delete_channel"
          (LipDb.Queries.DeleteChannel.run db { id := toInt64 id }) then
        return .error err
    for id in delUsers do
      if let .error err := ← execChecked "delete_user"
          (LipDb.Queries.DeleteUser.run db { id := toInt64 id }) then
        return .error err

    -- 2. Upsert realm and parent rows before child rows.
    if upsertRealm then
      if let .error err := ← execChecked "upsert_realm" (LipDb.Queries.UpsertRealm.run db {
        realmName := next.realmName
        realmSettings := next.realmSettings.compress
        defaultChannelIds := toPgInt8Array next.defaultChannelIds
        nextUserId := toInt64 next.nextUserId
        nextChannelId := toInt64 next.nextChannelId
        nextMessageId := toInt64 next.nextMessageId
        nextDraftId := toInt64 next.nextDraftId
        nextScheduledMessageId := toInt64 next.nextScheduledMessageId
        nextReminderId := toInt64 next.nextReminderId
        nextUploadId := toInt64 next.nextUploadId
      }) then return .error err

    for u in upUsers do
      if let .error err := ← execChecked "upsert_user" (LipDb.Queries.UpsertUser.run db {
        id := toInt64 u.id
        email := u.email
        fullName := u.fullName
        apiKey := u.apiKey
        passwordHash := u.passwordHash
        active := u.active
        role := toInt32 u.role
        joinedAt := toInt64 u.joinedAt
        avatarUrl := u.avatarUrl
        isBot := u.isBot
        botOwnerId := u.botOwnerId.map toInt64
        settings := u.settings.compress
      }) then return .error err

    for c in upChannels do
      if let .error err := ← execChecked "upsert_channel" (LipDb.Queries.UpsertChannel.run db {
        id := toInt64 c.id
        name := c.name
        description := c.description
        isPrivate := c.isPrivate
        isArchived := c.isArchived
        isWebPublic := c.isWebPublic
        historyPublicToSubscribers := c.historyPublicToSubscribers
        subscribers := toPgInt8Array c.subscribers
        creatorId := toInt64 c.creatorId
        createdAt := toInt64 c.createdAt
        settings := c.settings.compress
      }) then return .error err

    for f in upFolders do
      if let .error err := ← execChecked "upsert_channel_folder" (LipDb.Queries.UpsertChannelFolder.run db {
        id := toInt64 f.id
        name := f.name
        description := f.description
        creatorId := toInt64 f.creatorId
        createdAt := toInt64 f.createdAt
        sortOrder := toInt32 f.order
        isArchived := f.isArchived
      }) then return .error err

    -- 3. Upsert child rows.
    for s in upSessions do
      if let .error err := ← execChecked "upsert_session" (LipDb.Queries.UpsertSession.run db {
        token := s.token
        csrf := s.csrf
        userId := toInt64 s.userId
        expiresAt := toInt64 s.expiresAt
      }) then return .error err

    for e in upExtIds do
      if let .error err := ← execChecked "upsert_external_identity" (LipDb.Queries.UpsertExternalIdentity.run db {
        issuer := e.issuer
        subject := e.subject
        provider := e.provider
        email := e.email
        userId := toInt64 e.userId
        linkedAt := toInt64 e.linkedAt
      }) then return .error err

    for g in upGrants do
      if let .error err := ← execChecked "upsert_oauth_grant" (LipDb.Queries.UpsertOauthGrant.run db {
        provider := g.provider
        userId := toInt64 g.userId
        issuer := g.issuer
        subject := g.subject
        scopes := toPgTextArray g.scopes
        encryptedToken := g.encryptedToken
        expiresAt := g.expiresAt.map toInt64
        updatedAt := toInt64 g.updatedAt
      }) then return .error err

    for s in upSubs do
      if let .error err := ← execChecked "upsert_subscription" (LipDb.Queries.UpsertSubscription.run db {
        userId := toInt64 s.userId
        channelId := toInt64 s.channelId
        historyStartId := toInt64 s.historyStartId
        settings := s.settings.compress
      }) then return .error err

    for m in upMessages do
      let (recipientKind, channelId, directUserIds) := encodeRecipient m.recipient
      if let .error err := ← execChecked "upsert_message" (LipDb.Queries.UpsertMessage.run db {
        id := toInt64 m.id
        senderId := toInt64 m.senderId
        recipientKind
        channelId
        directUserIds
        topic := m.topic
        content := m.content
        timestamp := toInt64 m.timestamp
        client := m.client
        deliveredTo := toPgInt8Array m.deliveredTo
        lastEditTimestamp := m.lastEditTimestamp.map toInt64
        lastMovedTimestamp := m.lastMovedTimestamp.map toInt64
        editHistory := (toJson m.editHistory).compress
        reactions := (toJson m.reactions).compress
        flags := (toJson m.flags).compress
      }) then return .error err

    for p in upPrefs do
      if let .error err := ← execChecked "upsert_topic_pref" (LipDb.Queries.UpsertTopicPref.run db {
        userId := toInt64 p.userId
        channelId := toInt64 p.channelId
        topic := p.topic
        visibilityPolicy := toInt32 p.visibilityPolicy
        lastUpdated := toInt64 p.lastUpdated
      }) then return .error err

    for s in upStatuses do
      if let .error err := ← execChecked "upsert_user_status" (LipDb.Queries.UpsertUserStatus.run db {
        userId := toInt64 s.userId
        text := s.text
        emojiName := s.emojiName
        emojiCode := s.emojiCode
        reactionType := s.reactionType
      }) then return .error err

    for d in upDrafts do
      let (recipientKind, channelId, directUserIds) := encodeRecipient d.recipient
      if let .error err := ← execChecked "upsert_draft" (LipDb.Queries.UpsertDraft.run db {
        id := toInt64 d.id
        userId := toInt64 d.userId
        recipientKind
        channelId
        directUserIds
        topic := d.topic
        content := d.content
        timestamp := toInt64 d.timestamp
      }) then return .error err

    for s in upSched do
      let (recipientKind, channelId, directUserIds) := encodeRecipient s.recipient
      if let .error err := ← execChecked "upsert_scheduled_message" (LipDb.Queries.UpsertScheduledMessage.run db {
        id := toInt64 s.id
        userId := toInt64 s.userId
        recipientKind
        channelId
        directUserIds
        topic := s.topic
        content := s.content
        deliveryAt := toInt64 s.deliveryAt
        client := s.client
        readBySender := s.readBySender
        failed := s.failed
      }) then return .error err

    for r in upReminders do
      if let .error err := ← execChecked "upsert_reminder" (LipDb.Queries.UpsertReminder.run db {
        id := toInt64 r.id
        userId := toInt64 r.userId
        messageId := toInt64 r.messageId
        scheduledAt := toInt64 r.scheduledAt
        note := r.note
        failed := r.failed
      }) then return .error err

    for u in upUploads do
      if let .error err := ← execChecked "upsert_upload" (LipDb.Queries.UpsertUpload.run db {
        id := toInt64 u.id
        ownerId := toInt64 u.ownerId
        path := u.path
        fileName := u.fileName
        contentType := u.contentType
        size := toInt64 u.size
        timestamp := toInt64 u.timestamp
      }) then return .error err

    return .ok ()

/-- Connect to PostgreSQL, initialize and verify the `lip` schema via `lean-pgx`,
acquire the session advisory lock when `exclusiveLock` is set, and load (or seed) state. -/
def «open» (databaseUrl : String) (initial : ChatState := {})
    (exclusiveLock : Bool := true) (seedIfEmpty : Bool := true) : IO Store := do
  let config ← match Pg.ConnectConfig.parseUri databaseUrl with
    | .ok cfg => pure cfg
    | .error err => throw (IO.userError s!"Invalid PostgreSQL database URL: {err}")
  let (db, chat) ← Async.block do
    let db ← connectAndAttach config exclusiveLock
    try
      let chat ← match ← loadChatState db with
        | some existing => pure existing
        | none =>
          if seedIfEmpty then
            match ← persistDiff db {} initial (forceRealm := true) with
            | .ok () => pure initial
            | .error failure =>
              throw (IO.userError (formatTxFailure "Could not initialize Lip realm" failure))
          else
            pure initial
      return (db, chat)
    catch error =>
      try db.raw.close catch _ => pure ()
      throw error
  return { config, exclusiveLock, state := ← Std.Mutex.new { chat, db } }

/-- Close the PostgreSQL connection and release the session advisory lock. -/
def close (store : Store) : IO Unit :=
  store.state.atomically do
    let current ← get
    unless current.closed do
      try current.db.raw.close.block catch _ => pure ()
      for (_, queue) in current.queues.toArray do
        queue.changed.resolve ()
      set { current with closed := true, queues := {} }

def read (store : Store) : IO ChatState :=
  store.state.atomically do return (← get).chat

private def prune (queues : Std.HashMap String Queue) (now : Nat) :
    BaseIO (Std.HashMap String Queue) := do
  let mut remaining := queues
  for (queueId, queue) in queues.toArray do
    if queue.lastPollMs + queueLifetimeMs ≤ now then
      queue.changed.resolve ()
      remaining := remaining.erase queueId
  return remaining

private def visible (queue : Queue) (event : PendingEvent) : Bool :=
  event.audience.all (·.contains queue.userId) &&
    queue.options.eventTypes.all (fun eventTypes =>
      (event.data.getObjValAs? String "type").toOption.any eventTypes.contains) &&
    queue.options.accepts event.data

private def eventData (queueId : String) (event : PendingEvent) : Json :=
  if event.localQueueId.any (· != queueId) then
    match event.data with
    | .obj fields => .obj (fields.erase "local_message_id")
    | other => other
  else event.data

private def distribute (queues : Std.HashMap String Queue) (pending : Array PendingEvent)
    (now : Nat) : BaseIO (Std.HashMap String Queue) := do
  let queues ← prune queues now
  let mut updated := queues
  for (queueId, queue) in queues.toArray do
    let mut events := queue.events
    let mut nextId := queue.nextEventId
    for event in pending do
      if visible queue event then
        let data := (eventData queueId event).setObjValAs! "id" nextId
        events := events.push { id := nextId, data }
        nextId := nextId + 1
    if nextId != queue.nextEventId then
      queue.changed.resolve ()
      if events.size > backlogLimit then
        updated := updated.erase queueId
      else
        let changed ← IO.Promise.new
        updated := updated.insert queueId { queue with nextEventId := nextId, events, changed }
  return updated

/-- Commit the incremental diff to PostgreSQL before exposing the next state or events.
Rejected changes or failed transactions leave both PostgreSQL and the event queues alone. -/
def modify (store : Store) (f : ChatState → Except ApiError (α × ChatState × Array PendingEvent)) :
    IO (Except ApiError α) :=
  store.state.atomically do
    let current ← get
    if current.closed then
      throw (IO.userError "Lip store is closed")
    match f current.chat with
    | .error error => return .error error
    | .ok (result, chat, events) =>
      let db ← match ← (persistDiff current.db current.chat chat).block with
        | .ok () => pure current.db
        | .error (.connectionLost .begin _) =>
          -- The idle connection dropped before BEGIN; reconnect once and retry cleanly.
          try current.db.raw.close.block catch _ => pure ()
          let fresh ← (connectAndAttach store.config store.exclusiveLock).block
          match ← (persistDiff fresh current.chat chat).block with
          | .ok () => pure fresh
          | .error failure =>
            set { current with db := fresh }
            throw (IO.userError (formatTxFailure "Could not commit Lip transaction" failure))
        | .error failure =>
          throw (IO.userError (formatTxFailure "Could not commit Lip transaction" failure))
      let queues ← distribute current.queues events (← IO.monoMsNow)
      set ({ current with chat, db, queues } : StoreState)
      return .ok result

def publish (store : Store) (events : Array PendingEvent) : IO Unit :=
  store.state.atomically do
    let current ← get
    let queues ← distribute current.queues events (← IO.monoMsNow)
    set { current with queues }

/-- Install the event queue and capture its initial-state snapshot under the same lock. -/
def register (store : Store) (userId : Nat) (queueId : String)
    (options : QueueOptions := {}) : IO (ChatState × Int) :=
  store.state.atomically do
    let current ← get
    let now ← IO.monoMsNow
    let mut queues ← prune current.queues now
    let owned := queues.toArray.filter (fun (_, queue) => queue.userId == userId)
    if owned.size ≥ queueLimit then
      if let some (oldId, oldQueue) := (owned.qsort (fun a b => a.2.lastPollMs < b.2.lastPollMs))[0]? then
        oldQueue.changed.resolve ()
        queues := queues.erase oldId
    if let some previous := queues[queueId]? then previous.changed.resolve ()
    let queue := { userId, options, lastPollMs := now, changed := ← IO.Promise.new }
    set { current with queues := queues.insert queueId queue }
    return (current.chat, -1)

/-- Return buffered events and a wake-up task from the same lock acquisition. Callers can wait
on the task or a timeout without racing a new event. -/
def pollReady (store : Store) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError QueuePoll) :=
  store.state.atomically do
    let current ← get
    let now ← IO.monoMsNow
    let some queue := current.queues[queueId]? | return .error (queueMissing queueId)
    if queue.userId != userId then return .error (queueMissing queueId)
    if queue.lastPollMs + queueLifetimeMs ≤ now then
      queue.changed.resolve ()
      set { current with queues := current.queues.erase queueId }
      return .error (queueMissing queueId)
    if lastEventId < -1 || lastEventId ≥ Int.ofNat queue.nextEventId then
      return .error (ApiError.badRequest "Invalid last_event_id")
    let events := queue.events.filter (fun event => Int.ofNat event.id > lastEventId)
    let updated := { queue with events, lastPollMs := now }
    set { current with queues := current.queues.insert queueId updated }
    return .ok { events := events.map (·.data), changed := queue.changed.result? }

def poll (store : Store) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError (Array Json)) := do
  return (← store.pollReady userId queueId lastEventId).map (·.events)

def deleteQueue (store : Store) (userId : Nat) (queueId : String) :
    IO (Except ApiError Unit) :=
  store.state.atomically do
    let current ← get
    let some queue := current.queues[queueId]? | return .error (queueMissing queueId)
    if queue.userId != userId then return .error (queueMissing queueId)
    queue.changed.resolve ()
    set { current with queues := current.queues.erase queueId }
    return .ok ()

end Store
end Lip
