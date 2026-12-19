module

public import Lip.Model
public import LipDb
public import Pg
import Std.Data.HashMap

public section

namespace Lip

open Lean Std.Async

abbrev DbConn := Pgx.Typed.CheckedConnection LipDb.database

structure RealmMeta where
  realmName : String := "Lip"
  realmSettings : Json := Json.mkObj []
  defaultChannelIds : Array Nat := #[]
  nextUserId : Nat := 1
  nextChannelId : Nat := 1
  nextMessageId : Nat := 1
  nextDraftId : Nat := 1
  nextScheduledMessageId : Nat := 1
  nextReminderId : Nat := 1
  nextUploadId : Nat := 1
  deriving Inhabited

namespace Db

/-- PostgreSQL BIGINT is signed. Int64.ofNat alone wraps modulo 2^64,
so an oversized request ID could otherwise select a different account. -/
def toInt64? (n : Nat) : Option Int64 :=
  if n ≤ Int64.maxValue.toInt.toNat then some (Int64.ofNat n) else none

def toInt64 (n : Nat) : Async Int64 := do
  let some value := toInt64? n
    | throw (IO.Error.invalidArgument none 0 "Value out of range for PostgreSQL BIGINT")
  return value

def fromInt64 (n : Int64) : Nat := n.toInt.toNat

def toInt32 (n : Nat) : Int32 := Int32.ofNat n

def fromInt32 (n : Int32) : Nat := n.toInt.toNat

def toPgInt8Array (arr : Array Nat) : Async LipDb.Types.PgCatalogInt8 :=
  arr.mapM fun n => some <$> toInt64 n

def fromPgInt8Array (arr : LipDb.Types.PgCatalogInt8) : Array Nat :=
  arr.filterMap (fun o => o.map fromInt64)

def toPgTextArray (arr : Array String) : LipDb.Types.PgCatalogText :=
  arr.map some

def fromPgTextArray (arr : LipDb.Types.PgCatalogText) : Array String :=
  arr.filterMap id

private def encodeRecipient : Recipient →
    Async (LipDb.Types.LipRecipientKind × Option Int64 × LipDb.Types.PgCatalogInt8)
  | .channel id => do return (.channel, some (← toInt64 id), #[])
  | .direct users => do return (.direct, none, ← toPgInt8Array users)

private def decodeRecipient (kind : LipDb.Types.LipRecipientKind)
    (channelId : Option Int64) (directUsers : LipDb.Types.PgCatalogInt8) :
    Except String Recipient :=
  match kind, channelId with
  | .channel, some id => .ok (.channel (fromInt64 id))
  | .channel, none => .error "channel recipient row is missing channel_id"
  | .direct, _ => .ok (.direct (fromPgInt8Array directUsers))

private def decodeJson (label raw : String) : IO Json :=
  match Json.parse raw with
  | .ok j => pure j
  | .error err => throw (IO.userError s!"Invalid JSON in {label}: {err}")

private def decodeJsonAs [FromJson α] (label raw : String) : IO α := do
  let json ← decodeJson label raw
  match fromJson? json with
  | .ok v => pure v
  | .error err => throw (IO.userError s!"Invalid JSON structure in {label}: {err}")

private def unwrap (context : String) (result : Except Pgx.Typed.Error α) : Async α :=
  match result with
  | .ok value => pure value
  | .error err => throw (IO.userError s!"{context}: {err}")

private def exec (context : String)
    (action : Async (Except Pgx.Typed.Error Pgx.Typed.CommandResult)) : Async Unit := do
  let _ ← unwrap context (← action)

private def mkUser (id : Int64) (email fullName apiKey passwordHash : String)
    (active : Bool) (role : Int32) (joinedAt : Int64) (avatarUrl : Option String)
    (isBot : Bool) (botOwnerId : Option Int64) (settings : String) : IO User := do
  return {
    id := fromInt64 id
    email
    fullName
    apiKey
    passwordHash
    active
    role := fromInt32 role
    joinedAt := fromInt64 joinedAt
    avatarUrl
    isBot
    botOwnerId := botOwnerId.map fromInt64
    settings := ← decodeJson "lip.users.settings" settings
  }

private def mkChannel (id : Int64) (name description : String)
    (isPrivate isArchived isWebPublic historyPublicToSubscribers : Bool)
    (subscribers : LipDb.Types.PgCatalogInt8) (creatorId createdAt : Int64)
    (settings : String) : IO Channel := do
  return {
    id := fromInt64 id
    name
    description
    isPrivate
    isArchived
    isWebPublic
    historyPublicToSubscribers
    subscribers := fromPgInt8Array subscribers
    creatorId := fromInt64 creatorId
    createdAt := fromInt64 createdAt
    settings := ← decodeJson "lip.channels.settings" settings
  }

private def mkMessage (id senderId : Int64) (recipientKind : LipDb.Types.LipRecipientKind)
    (channelId : Option Int64) (directUserIds : LipDb.Types.PgCatalogInt8)
    (topic content renderedContent : String) (timestamp : Int64) (client : String)
    (deliveredTo : LipDb.Types.PgCatalogInt8) (metadata : Option String) : IO Message := do
  let recipient ← IO.ofExcept ((decodeRecipient recipientKind channelId directUserIds).mapError IO.userError)
  let metaJson ← decodeJson "lip.messages.meta" (metadata.getD "{}")
  let optNat (key : String) : Option Nat :=
    match metaJson.getObjVal? key with
    | .ok (.num n) => n.toString.toNat?
    | _ => none
  let decodeField {α : Type} [FromJson α] (key : String) (fallback : α) : IO α := do
    match metaJson.getObjVal? key with
    | .error _ | .ok .null => pure fallback
    | .ok v =>
      match fromJson? v with
      | .ok parsed => pure parsed
      | .error err => throw (IO.userError s!"Invalid JSON structure in lip.messages.{key}: {err}")
  return {
    id := fromInt64 id
    senderId := fromInt64 senderId
    recipient
    topic
    content
    renderedContent
    timestamp := fromInt64 timestamp
    client
    deliveredTo := fromPgInt8Array deliveredTo
    lastEditTimestamp := optNat "last_edit_timestamp"
    lastMovedTimestamp := optNat "last_moved_timestamp"
    editHistory := ← decodeField "edit_history" #[]
    reactions := ← decodeField "reactions" #[]
    flags := ← decodeField "flags" #[]
  }

private def mkDraft (id userId : Int64) (recipientKind : LipDb.Types.LipRecipientKind)
    (channelId : Option Int64) (directUserIds : LipDb.Types.PgCatalogInt8)
    (topic content : String) (timestamp : Int64) : IO Draft := do
  let recipient ← IO.ofExcept ((decodeRecipient recipientKind channelId directUserIds).mapError IO.userError)
  return {
    id := fromInt64 id
    userId := fromInt64 userId
    recipient
    topic
    content
    timestamp := fromInt64 timestamp
  }

private def mkScheduled (id userId : Int64) (recipientKind : LipDb.Types.LipRecipientKind)
    (channelId : Option Int64) (directUserIds : LipDb.Types.PgCatalogInt8)
    (topic content : String) (deliveryAt : Int64) (client : String)
    (readBySender failed : Bool) (origin : Option String) : Option ScheduledMessage := do
  let recipient ← (decodeRecipient recipientKind channelId directUserIds).toOption
  return {
    id := fromInt64 id
    userId := fromInt64 userId
    recipient
    topic
    content
    deliveryAt := fromInt64 deliveryAt
    client
    origin
    readBySender
    failed
  }

private def mkSubscription (userId channelId historyStartId : Int64) (settings : String) : IO Subscription := do
  return {
    userId := fromInt64 userId
    channelId := fromInt64 channelId
    historyStartId := fromInt64 historyStartId
    settings := ← decodeJson "lip.subscriptions.settings" settings
  }

private def requireId (context : String) : Option Int64 → Async Nat
  | some id => pure (fromInt64 id)
  | none => throw (IO.userError s!"{context}: missing allocated id")

-- Realm & atomic ID allocation

def getRealm? (db : DbConn) : Async (Option RealmMeta) := do
  match ← unwrap "get_realm" (← LipDb.Queries.GetRealm.run db {}) with
  | none => return none
  | some row =>
    let r := row.val
    let realmSettings ← decodeJson "lip.realm.realm_settings" r.realmSettings
    return some {
      realmName := r.realmName
      realmSettings
      defaultChannelIds := fromPgInt8Array r.defaultChannelIds
      nextUserId := fromInt64 r.nextUserId
      nextChannelId := fromInt64 r.nextChannelId
      nextMessageId := fromInt64 r.nextMessageId
      nextDraftId := fromInt64 r.nextDraftId
      nextScheduledMessageId := fromInt64 r.nextScheduledMessageId
      nextReminderId := fromInt64 r.nextReminderId
      nextUploadId := fromInt64 r.nextUploadId
    }

def getRealm (db : DbConn) : Async RealmMeta := do
  return (← getRealm? db).getD {}

def upsertRealm (db : DbConn) (r : RealmMeta) : Async Unit := do
  exec "upsert_realm" (LipDb.Queries.UpsertRealm.run db {
    realmName := r.realmName
    realmSettings := r.realmSettings.compress
    defaultChannelIds := ← toPgInt8Array r.defaultChannelIds
    nextUserId := ← toInt64 r.nextUserId
    nextChannelId := ← toInt64 r.nextChannelId
    nextMessageId := ← toInt64 r.nextMessageId
    nextDraftId := ← toInt64 r.nextDraftId
    nextScheduledMessageId := ← toInt64 r.nextScheduledMessageId
    nextReminderId := ← toInt64 r.nextReminderId
    nextUploadId := ← toInt64 r.nextUploadId
  })

def updateRealmDefaults (db : DbConn) (ids : Array Nat) : Async Unit := do
  exec "update_realm_defaults" (LipDb.Queries.UpdateRealmDefaults.run db {
    defaultChannelIds := ← toPgInt8Array ids
  })

def allocUserId (db : DbConn) : Async Nat := do
  let row ← unwrap "alloc_user_id" (← LipDb.Queries.AllocUserId.run db {})
  requireId "alloc_user_id" row.val.id

def allocChannelId (db : DbConn) : Async Nat := do
  let row ← unwrap "alloc_channel_id" (← LipDb.Queries.AllocChannelId.run db {})
  requireId "alloc_channel_id" row.val.id

def allocMessageId (db : DbConn) : Async Nat := do
  let row ← unwrap "alloc_message_id" (← LipDb.Queries.AllocMessageId.run db {})
  requireId "alloc_message_id" row.val.id

def allocDraftIds (db : DbConn) (count : Nat) : Async Nat := do
  let row ← unwrap "alloc_draft_ids" (← LipDb.Queries.AllocDraftIds.run db { count := ← toInt64 count })
  requireId "alloc_draft_ids" row.val.startId

def allocScheduledMessageId (db : DbConn) : Async Nat := do
  let row ← unwrap "alloc_scheduled_message_id" (← LipDb.Queries.AllocScheduledMessageId.run db {})
  requireId "alloc_scheduled_message_id" row.val.id

def allocReminderId (db : DbConn) : Async Nat := do
  let row ← unwrap "alloc_reminder_id" (← LipDb.Queries.AllocReminderId.run db {})
  requireId "alloc_reminder_id" row.val.id

def allocUploadId (db : DbConn) : Async Nat := do
  let row ← unwrap "alloc_upload_id" (← LipDb.Queries.AllocUploadId.run db {})
  requireId "alloc_upload_id" row.val.id

-- Users

def getUserById (db : DbConn) (id : Nat) : Async (Option User) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_user_by_id" (← LipDb.Queries.GetUserById.run db { id }) with
  | none => return none
  | some row =>
    let u := row.val
    return some (← mkUser u.id u.email u.fullName u.apiKey u.passwordHash u.active u.role
      u.joinedAt u.avatarUrl u.isBot u.botOwnerId u.settings)

def getUserForUpdate (db : DbConn) (id : Nat) : Async (Option User) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_user_for_update" (← LipDb.Queries.GetUserForUpdate.run db { id }) with
  | none => return none
  | some row =>
    let u := row.val
    return some (← mkUser u.id u.email u.fullName u.apiKey u.passwordHash u.active u.role
      u.joinedAt u.avatarUrl u.isBot u.botOwnerId u.settings)

def getUserByEmail (db : DbConn) (email : String) : Async (Option User) := do
  let email := email.trimAscii.toString.toLower
  match ← unwrap "get_user_by_email" (← LipDb.Queries.GetUserByEmail.run db { email }) with
  | none => return none
  | some row =>
    let u := row.val
    return some (← mkUser u.id u.email u.fullName u.apiKey u.passwordHash u.active u.role
      u.joinedAt u.avatarUrl u.isBot u.botOwnerId u.settings)

def listUsers (db : DbConn) : Async (Array User) := do
  let rows ← unwrap "list_users" (← LipDb.Queries.ListUsers.run db {})
  rows.mapM fun row =>
    let u := row.val
    mkUser u.id u.email u.fullName u.apiKey u.passwordHash u.active u.role
      u.joinedAt u.avatarUrl u.isBot u.botOwnerId u.settings

def countUsers (db : DbConn) : Async Nat := do
  let row ← unwrap "count_users" (← LipDb.Queries.CountUsers.run db {})
  return row.val.count.map fromInt64 |>.getD 0

def upsertUser (db : DbConn) (u : User) : Async Unit := do
  exec "upsert_user" (LipDb.Queries.UpsertUser.run db {
    id := ← toInt64 u.id
    email := u.email
    fullName := u.fullName
    apiKey := u.apiKey
    passwordHash := u.passwordHash
    active := u.active
    role := toInt32 u.role
    joinedAt := ← toInt64 u.joinedAt
    avatarUrl := u.avatarUrl
    isBot := u.isBot
    botOwnerId := ← u.botOwnerId.mapM toInt64
    settings := u.settings.compress
  })

-- Sessions

def getSessionByToken (db : DbConn) (token : String) (now : Nat) : Async (Option Session) := do
  match ← unwrap "get_session_by_token"
      (← LipDb.Queries.GetSessionByToken.run db { token, now := ← toInt64 now }) with
  | none => return none
  | some row =>
    let s := row.val
    return some { token := s.token, csrf := s.csrf, userId := fromInt64 s.userId, expiresAt := fromInt64 s.expiresAt }

def listSessions (db : DbConn) : Async (Array Session) := do
  let rows ← unwrap "list_sessions" (← LipDb.Queries.ListSessions.run db {})
  return rows.map fun row =>
    let s := row.val
    { token := s.token, csrf := s.csrf, userId := fromInt64 s.userId, expiresAt := fromInt64 s.expiresAt }

def upsertSession (db : DbConn) (s : Session) : Async Unit := do
  exec "upsert_session" (LipDb.Queries.UpsertSession.run db {
    token := s.token, csrf := s.csrf, userId := ← toInt64 s.userId, expiresAt := ← toInt64 s.expiresAt
  })

def deleteSession (db : DbConn) (token : String) : Async Unit :=
  exec "delete_session" (LipDb.Queries.DeleteSession.run db { token })

def deleteExpiredSessions (db : DbConn) (now : Nat) : Async Unit := do
  exec "delete_expired_sessions" (LipDb.Queries.DeleteExpiredSessions.run db { now := ← toInt64 now })

def deleteUserSessions (db : DbConn) (userId : Nat) : Async Unit := do
  exec "delete_user_sessions" (LipDb.Queries.DeleteUserSessions.run db { userId := ← toInt64 userId })

def deleteUserSessionsExcept (db : DbConn) (userId : Nat) (keepToken : String) : Async Unit := do
  exec "delete_user_sessions_except" (LipDb.Queries.DeleteUserSessionsExcept.run db {
    userId := ← toInt64 userId, keepToken
  })

-- External Identities & OAuth Grants

def getExternalIdentity (db : DbConn) (issuer subject : String) : Async (Option ExternalIdentity) := do
  match ← unwrap "get_external_identity" (← LipDb.Queries.GetExternalIdentity.run db { issuer, subject }) with
  | none => return none
  | some row =>
    let e := row.val
    return some {
      provider := e.provider, issuer := e.issuer, subject := e.subject
      email := e.email, userId := fromInt64 e.userId, linkedAt := fromInt64 e.linkedAt
    }

def listUserExternalIdentities (db : DbConn) (userId : Nat) : Async (Array ExternalIdentity) := do
  let rows ← unwrap "list_user_external_identities"
    (← LipDb.Queries.ListUserExternalIdentities.run db { userId := ← toInt64 userId })
  return rows.map fun row =>
    let e := row.val
    { provider := e.provider, issuer := e.issuer, subject := e.subject
      email := e.email, userId := fromInt64 e.userId, linkedAt := fromInt64 e.linkedAt }

def listExternalIdentities (db : DbConn) : Async (Array ExternalIdentity) := do
  let rows ← unwrap "list_external_identities" (← LipDb.Queries.ListExternalIdentities.run db {})
  return rows.map fun row =>
    let e := row.val
    { provider := e.provider, issuer := e.issuer, subject := e.subject
      email := e.email, userId := fromInt64 e.userId, linkedAt := fromInt64 e.linkedAt }

def upsertExternalIdentity (db : DbConn) (e : ExternalIdentity) : Async Unit := do
  let _ ← unwrap "upsert_external_identity" (← LipDb.Queries.UpsertExternalIdentity.run db {
    issuer := e.issuer, subject := e.subject, provider := e.provider
    email := e.email, userId := ← toInt64 e.userId, linkedAt := ← toInt64 e.linkedAt
  })

def deleteExternalIdentity (db : DbConn) (e : ExternalIdentity) : Async Unit :=
  exec "delete_external_identity" (LipDb.Queries.DeleteExternalIdentity.run db {
    issuer := e.issuer, subject := e.subject
  })

def getOAuthGrant (db : DbConn) (provider : String) (userId : Nat) : Async (Option OAuthGrant) := do
  match ← unwrap "get_oauth_grant"
      (← LipDb.Queries.GetOauthGrant.run db { provider, userId := ← toInt64 userId }) with
  | none => return none
  | some row =>
    let g := row.val
    return some {
      provider := g.provider, issuer := g.issuer, subject := g.subject
      userId := fromInt64 g.userId, scopes := fromPgTextArray g.scopes
      encryptedToken := g.encryptedToken, expiresAt := g.expiresAt.map fromInt64
      updatedAt := fromInt64 g.updatedAt
    }

def listUserOAuthGrants (db : DbConn) (userId : Nat) : Async (Array OAuthGrant) := do
  let rows ← unwrap "list_user_oauth_grants"
    (← LipDb.Queries.ListUserOauthGrants.run db { userId := ← toInt64 userId })
  return rows.map fun row =>
    let g := row.val
    { provider := g.provider, issuer := g.issuer, subject := g.subject
      userId := fromInt64 g.userId, scopes := fromPgTextArray g.scopes
      encryptedToken := g.encryptedToken, expiresAt := g.expiresAt.map fromInt64
      updatedAt := fromInt64 g.updatedAt }

def listOAuthGrants (db : DbConn) : Async (Array OAuthGrant) := do
  let rows ← unwrap "list_oauth_grants" (← LipDb.Queries.ListOauthGrants.run db {})
  return rows.map fun row =>
    let g := row.val
    { provider := g.provider, issuer := g.issuer, subject := g.subject
      userId := fromInt64 g.userId, scopes := fromPgTextArray g.scopes
      encryptedToken := g.encryptedToken, expiresAt := g.expiresAt.map fromInt64
      updatedAt := fromInt64 g.updatedAt }

def upsertOAuthGrant (db : DbConn) (g : OAuthGrant) : Async Unit := do
  exec "upsert_oauth_grant" (LipDb.Queries.UpsertOauthGrant.run db {
    provider := g.provider, userId := ← toInt64 g.userId, issuer := g.issuer
    subject := g.subject, scopes := toPgTextArray g.scopes
    encryptedToken := g.encryptedToken, expiresAt := ← g.expiresAt.mapM toInt64
    updatedAt := ← toInt64 g.updatedAt
  })

def deleteOAuthGrant (db : DbConn) (provider : String) (userId : Nat) : Async Unit := do
  exec "delete_oauth_grant" (LipDb.Queries.DeleteOauthGrant.run db {
    provider, userId := ← toInt64 userId
  })

-- User Statuses

def getUserStatus (db : DbConn) (userId : Nat) : Async (Option UserStatus) := do
  let some userId := toInt64? userId | return none
  match ← unwrap "get_user_status" (← LipDb.Queries.GetUserStatus.run db { userId }) with
  | none => return none
  | some row =>
    let s := row.val
    return some {
      userId := fromInt64 s.userId, text := s.text, emojiName := s.emojiName
      emojiCode := s.emojiCode, reactionType := s.reactionType
    }

def listUserStatuses (db : DbConn) : Async (Array UserStatus) := do
  let rows ← unwrap "list_user_statuses" (← LipDb.Queries.ListUserStatuses.run db {})
  return rows.map fun row =>
    let s := row.val
    { userId := fromInt64 s.userId, text := s.text, emojiName := s.emojiName
      emojiCode := s.emojiCode, reactionType := s.reactionType }

def upsertUserStatus (db : DbConn) (s : UserStatus) : Async Unit := do
  exec "upsert_user_status" (LipDb.Queries.UpsertUserStatus.run db {
    userId := ← toInt64 s.userId, text := s.text, emojiName := s.emojiName
    emojiCode := s.emojiCode, reactionType := s.reactionType
  })

def deleteUserStatus (db : DbConn) (userId : Nat) : Async Unit := do
  exec "delete_user_status" (LipDb.Queries.DeleteUserStatus.run db { userId := ← toInt64 userId })

-- Channels, Folders, Subscriptions, Topic Preferences

def getChannelById (db : DbConn) (id : Nat) : Async (Option Channel) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_channel_by_id" (← LipDb.Queries.GetChannelById.run db { id }) with
  | none => return none
  | some row =>
    let c := row.val
    return some (← mkChannel c.id c.name c.description c.isPrivate c.isArchived c.isWebPublic
      c.historyPublicToSubscribers c.subscribers c.creatorId c.createdAt c.settings)

def getChannelForUpdate (db : DbConn) (id : Nat) : Async (Option Channel) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_channel_for_update" (← LipDb.Queries.GetChannelForUpdate.run db { id }) with
  | none => return none
  | some row =>
    let c := row.val
    return some (← mkChannel c.id c.name c.description c.isPrivate c.isArchived c.isWebPublic
      c.historyPublicToSubscribers c.subscribers c.creatorId c.createdAt c.settings)

def getChannelByName (db : DbConn) (name : String) : Async (Option Channel) := do
  match ← unwrap "get_channel_by_name" (← LipDb.Queries.GetChannelByName.run db { name }) with
  | none => return none
  | some row =>
    let c := row.val
    return some (← mkChannel c.id c.name c.description c.isPrivate c.isArchived c.isWebPublic
      c.historyPublicToSubscribers c.subscribers c.creatorId c.createdAt c.settings)

def listChannels (db : DbConn) : Async (Array Channel) := do
  let rows ← unwrap "list_channels" (← LipDb.Queries.ListChannels.run db {})
  rows.mapM fun row =>
    let c := row.val
    mkChannel c.id c.name c.description c.isPrivate c.isArchived c.isWebPublic
      c.historyPublicToSubscribers c.subscribers c.creatorId c.createdAt c.settings

def upsertChannel (db : DbConn) (c : Channel) : Async Unit := do
  exec "upsert_channel" (LipDb.Queries.UpsertChannel.run db {
    id := ← toInt64 c.id, name := c.name, description := c.description
    isPrivate := c.isPrivate, isArchived := c.isArchived, isWebPublic := c.isWebPublic
    historyPublicToSubscribers := c.historyPublicToSubscribers
    subscribers := ← toPgInt8Array c.subscribers, creatorId := ← toInt64 c.creatorId
    createdAt := ← toInt64 c.createdAt, settings := c.settings.compress
  })

def getChannelFolder (db : DbConn) (id : Nat) : Async (Option ChannelFolder) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_channel_folder" (← LipDb.Queries.GetChannelFolder.run db { id }) with
  | none => return none
  | some row =>
    let f := row.val
    return some {
      id := fromInt64 f.id, name := f.name, description := f.description
      creatorId := fromInt64 f.creatorId, createdAt := fromInt64 f.createdAt
      order := fromInt32 f.sortOrder, isArchived := f.isArchived
    }

def listChannelFolders (db : DbConn) : Async (Array ChannelFolder) := do
  let rows ← unwrap "list_channel_folders" (← LipDb.Queries.ListChannelFolders.run db {})
  return rows.map fun row =>
    let f := row.val
    { id := fromInt64 f.id, name := f.name, description := f.description
      creatorId := fromInt64 f.creatorId, createdAt := fromInt64 f.createdAt
      order := fromInt32 f.sortOrder, isArchived := f.isArchived }

def upsertChannelFolder (db : DbConn) (f : ChannelFolder) : Async Unit := do
  exec "upsert_channel_folder" (LipDb.Queries.UpsertChannelFolder.run db {
    id := ← toInt64 f.id, name := f.name, description := f.description
    creatorId := ← toInt64 f.creatorId, createdAt := ← toInt64 f.createdAt
    sortOrder := toInt32 f.order, isArchived := f.isArchived
  })

def getSubscription (db : DbConn) (userId channelId : Nat) : Async (Option Subscription) := do
  match ← unwrap "get_subscription"
      (← LipDb.Queries.GetSubscription.run db { userId := ← toInt64 userId, channelId := ← toInt64 channelId }) with
  | none => return none
  | some row =>
    let s := row.val
    return some (← mkSubscription s.userId s.channelId s.historyStartId s.settings)

def listUserSubscriptions (db : DbConn) (userId : Nat) : Async (Array Subscription) := do
  let rows ← unwrap "list_user_subscriptions"
    (← LipDb.Queries.ListUserSubscriptions.run db { userId := ← toInt64 userId })
  rows.mapM fun row =>
    let s := row.val
    mkSubscription s.userId s.channelId s.historyStartId s.settings

def listSubscriptions (db : DbConn) : Async (Array Subscription) := do
  let rows ← unwrap "list_subscriptions" (← LipDb.Queries.ListSubscriptions.run db {})
  rows.mapM fun row =>
    let s := row.val
    mkSubscription s.userId s.channelId s.historyStartId s.settings

def upsertSubscription (db : DbConn) (s : Subscription) : Async Unit := do
  exec "upsert_subscription" (LipDb.Queries.UpsertSubscription.run db {
    userId := ← toInt64 s.userId, channelId := ← toInt64 s.channelId
    historyStartId := ← toInt64 s.historyStartId, settings := s.settings.compress
  })

def listUserTopicPrefs (db : DbConn) (userId : Nat) : Async (Array TopicPreference) := do
  let rows ← unwrap "list_user_topic_prefs"
    (← LipDb.Queries.ListUserTopicPrefs.run db { userId := ← toInt64 userId })
  return rows.map fun row =>
    let p := row.val
    { userId := fromInt64 p.userId, channelId := fromInt64 p.channelId, topic := p.topic
      visibilityPolicy := fromInt32 p.visibilityPolicy, lastUpdated := fromInt64 p.lastUpdated }

def listChannelTopicPrefs (db : DbConn) (channelId : Nat) (topic : String) : Async (Array TopicPreference) := do
  let rows ← unwrap "list_channel_topic_prefs"
    (← LipDb.Queries.ListChannelTopicPrefs.run db { channelId := ← toInt64 channelId, topic })
  return rows.map fun row =>
    let p := row.val
    { userId := fromInt64 p.userId, channelId := fromInt64 p.channelId, topic := p.topic
      visibilityPolicy := fromInt32 p.visibilityPolicy, lastUpdated := fromInt64 p.lastUpdated }

def listTopicPrefs (db : DbConn) : Async (Array TopicPreference) := do
  let rows ← unwrap "list_topic_prefs" (← LipDb.Queries.ListTopicPrefs.run db {})
  return rows.map fun row =>
    let p := row.val
    { userId := fromInt64 p.userId, channelId := fromInt64 p.channelId, topic := p.topic
      visibilityPolicy := fromInt32 p.visibilityPolicy, lastUpdated := fromInt64 p.lastUpdated }

def upsertTopicPref (db : DbConn) (p : TopicPreference) : Async Unit := do
  exec "upsert_topic_pref" (LipDb.Queries.UpsertTopicPref.run db {
    userId := ← toInt64 p.userId, channelId := ← toInt64 p.channelId, topic := p.topic
    visibilityPolicy := toInt32 p.visibilityPolicy, lastUpdated := ← toInt64 p.lastUpdated
  })

def deleteTopicPrefCi (db : DbConn) (userId channelId : Nat) (topic : String) : Async Unit := do
  exec "delete_topic_pref_ci" (LipDb.Queries.DeleteTopicPrefCi.run db {
    userId := ← toInt64 userId, channelId := ← toInt64 channelId, topic
  })

-- Channel message summaries & topic aggregates

def listChannelFirstMessages (db : DbConn) : Async (Std.HashMap Nat Nat) := do
  let rows ← unwrap "list_channel_first_messages" (← LipDb.Queries.ListChannelFirstMessages.run db {})
  let mut out : Std.HashMap Nat Nat := {}
  for row in rows do
    if let (some cid, some mid) := (row.val.channelId, row.val.firstMessageId) then
      out := out.insert (fromInt64 cid) (fromInt64 mid)
  return out

def getChannelFirstMessage (db : DbConn) (channelId : Nat) : Async (Option Nat) := do
  match ← unwrap "get_channel_first_message"
      (← LipDb.Queries.GetChannelFirstMessage.run db { channelId := ← toInt64 channelId }) with
  | none => return none
  | some row => return some (fromInt64 row.val.firstMessageId)

def listChannelTopics (db : DbConn) (channelId : Nat) (fullHistory : Bool)
    (userId : Nat) (historyStartId : Option Nat) : Async (Array (String × Nat)) := do
  let startId ← toInt64 (historyStartId.getD Int64.maxValue.toInt.toNat)
  let rows ← unwrap "list_channel_topics" (← LipDb.Queries.ListChannelTopics.run db {
    channelId := ← toInt64 channelId, fullHistory, userId := ← toInt64 userId, historyStartId := startId
  })
  return rows.filterMap fun row =>
    row.val.maxId.map fun maxId => (row.val.topic, fromInt64 maxId)

def checkTopicExists (db : DbConn) (channelId : Nat) (topic : String) (fullHistory : Bool)
    (userId : Nat) (historyStartId : Option Nat) : Async Bool := do
  let startId ← toInt64 (historyStartId.getD Int64.maxValue.toInt.toNat)
  let row? ← unwrap "check_topic_exists" (← LipDb.Queries.CheckTopicExists.run db {
    channelId := ← toInt64 channelId, topic, fullHistory, userId := ← toInt64 userId, historyStartId := startId
  })
  return row?.isSome

-- Messages

def getMessageById (db : DbConn) (id : Nat) : Async (Option Message) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_message_by_id" (← LipDb.Queries.GetMessageById.run db { id }) with
  | none => return none
  | some row =>
    let m := row.val
    return some (← mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata)

def getMessageForUpdate (db : DbConn) (id : Nat) : Async (Option Message) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_message_for_update" (← LipDb.Queries.GetMessageForUpdate.run db { id }) with
  | none => return none
  | some row =>
    let m := row.val
    return some (← mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata)

def listMessages (db : DbConn) : Async (Array Message) := do
  let rows ← unwrap "list_messages" (← LipDb.Queries.ListMessages.run db {})
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesByIds (db : DbConn) (ids : Array Nat) : Async (Array Message) := do
  if ids.isEmpty then return #[]
  let rows ← unwrap "list_messages_by_ids"
    (← LipDb.Queries.ListMessagesByIds.run db { ids := ← toPgInt8Array ids })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesByChannel (db : DbConn) (channelId : Nat) : Async (Array Message) := do
  let rows ← unwrap "list_messages_by_channel"
    (← LipDb.Queries.ListMessagesByChannel.run db { channelId := ← toInt64 channelId })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesByChannelTopic (db : DbConn) (channelId : Nat) (topic : String) : Async (Array Message) := do
  let rows ← unwrap "list_messages_by_channel_topic"
    (← LipDb.Queries.ListMessagesByChannelTopic.run db { channelId := ← toInt64 channelId, topic })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesByChannelIds (db : DbConn) (channelIds : Array Nat) : Async (Array Message) := do
  if channelIds.isEmpty then return #[]
  let rows ← unwrap "list_messages_by_channel_ids"
    (← LipDb.Queries.ListMessagesByChannelIds.run db { channelIds := ← toPgInt8Array channelIds })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesDirectForUser (db : DbConn) (userId : Nat) : Async (Array Message) := do
  let rows ← unwrap "list_messages_direct_for_user"
    (← LipDb.Queries.ListMessagesDirectForUser.run db { userId := ← toInt64 userId })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesForUser (db : DbConn) (userId : Nat) : Async (Array Message) := do
  let rows ← unwrap "list_messages_for_user"
    (← LipDb.Queries.ListMessagesForUser.run db { userId := ← toInt64 userId })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesSearch (db : DbConn) (query : String) : Async (Array Message) := do
  let rows ← unwrap "list_messages_search"
    (← LipDb.Queries.ListMessagesSearch.run db { query })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesSearchChannel (db : DbConn) (channelId : Nat) (query : String) : Async (Array Message) := do
  let rows ← unwrap "list_messages_search_channel"
    (← LipDb.Queries.ListMessagesSearchChannel.run db { channelId := ← toInt64 channelId, query })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesBySender (db : DbConn) (senderId : Nat) : Async (Array Message) := do
  let rows ← unwrap "list_messages_by_sender"
    (← LipDb.Queries.ListMessagesBySender.run db { senderId := ← toInt64 senderId })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesByTimeRange (db : DbConn) (startTs endTs : Nat) : Async (Array Message) := do
  let rows ← unwrap "list_messages_by_time_range"
    (← LipDb.Queries.ListMessagesByTimeRange.run db { startTs := ← toInt64 startTs, endTs := ← toInt64 endTs })
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMessagesWithReactions (db : DbConn) : Async (Array Message) := do
  let rows ← unwrap "list_messages_with_reactions"
    (← LipDb.Queries.ListMessagesWithReactions.run db {})
  rows.mapM fun row =>
    let m := row.val
    mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listMissingAttachmentPaths (db : DbConn) (afterId : Nat) : Async (Array (Nat × String)) := do
  let rows ← unwrap "list_missing_attachment_paths"
    (← LipDb.Queries.ListMissingAttachmentPaths.run db { afterId := ← toInt64 afterId })
  return rows.map fun row => (fromInt64 row.val.id, row.val.content)

def updateAttachmentPaths (db : DbConn) (id : Nat) (paths : List String) : Async Unit := do
  exec "update_attachment_paths" (LipDb.Queries.UpdateAttachmentPaths.run db {
    id := ← toInt64 id, paths := (toJson paths).compress
  })

def listMessagesForAttachment (db : DbConn) (path : String) (legacyPaths : String → List String) :
    Async (Array Message) := do
  let rows ← unwrap "list_messages_for_attachment"
    (← LipDb.Queries.ListMessagesForAttachment.run db { path })
  rows.filterMapM fun row => do
    let m := row.val
    if m.attachmentPaths.isNone && !(legacyPaths m.content).contains path then return none
    some <$> mkMessage m.id m.senderId m.recipientKind m.channelId m.directUserIds m.topic
      m.content m.renderedContent m.timestamp m.client m.deliveredTo m.metadata

def listUnrenderedMessages (db : DbConn) : Async (Array (Nat × String)) := do
  let rows ← unwrap "list_unrendered_messages" (← LipDb.Queries.ListUnrenderedMessages.run db {})
  return rows.map fun row => (fromInt64 row.val.id, row.val.content)

def upsertMessage (db : DbConn) (m : Message) (attachmentPaths : Option (List String) := none) :
    Async Unit := do
  let (recipientKind, channelId, directUserIds) ← encodeRecipient m.recipient
  exec "upsert_message" (LipDb.Queries.UpsertMessage.run db {
    id := ← toInt64 m.id
    senderId := ← toInt64 m.senderId
    recipientKind
    channelId
    directUserIds
    topic := m.topic
    content := m.content
    renderedContent := m.renderedContent
    timestamp := ← toInt64 m.timestamp
    client := m.client
    deliveredTo := ← toPgInt8Array m.deliveredTo
    lastEditTimestamp := ← m.lastEditTimestamp.mapM toInt64
    lastMovedTimestamp := ← m.lastMovedTimestamp.mapM toInt64
    editHistory := (toJson m.editHistory).compress
    reactions := (toJson m.reactions).compress
    flags := (toJson m.flags).compress
    attachmentPaths := attachmentPaths.map fun paths => (toJson paths).compress
  })

def updateMessageRenderedContent (db : DbConn) (id : Nat) (renderedContent : String) : Async Unit := do
  exec "update_message_rendered_content" (LipDb.Queries.UpdateMessageRenderedContent.run db {
    id := ← toInt64 id, renderedContent
  })

def deleteMessage (db : DbConn) (id : Nat) : Async Unit := do
  exec "delete_message" (LipDb.Queries.DeleteMessage.run db { id := ← toInt64 id })

def deleteMessagesByIds (db : DbConn) (ids : Array Nat) : Async Unit := do
  unless ids.isEmpty do
    exec "delete_messages_by_ids" (LipDb.Queries.DeleteMessagesByIds.run db { ids := ← toPgInt8Array ids })

-- Drafts

def listUserDrafts (db : DbConn) (userId : Nat) : Async (Array Draft) := do
  let rows ← unwrap "list_user_drafts" (← LipDb.Queries.ListUserDrafts.run db { userId := ← toInt64 userId })
  rows.mapM fun row =>
    let d := row.val
    mkDraft d.id d.userId d.recipientKind d.channelId d.directUserIds d.topic d.content d.timestamp

def listDrafts (db : DbConn) : Async (Array Draft) := do
  let rows ← unwrap "list_drafts" (← LipDb.Queries.ListDrafts.run db {})
  rows.mapM fun row =>
    let d := row.val
    mkDraft d.id d.userId d.recipientKind d.channelId d.directUserIds d.topic d.content d.timestamp

def getDraftById (db : DbConn) (id : Nat) : Async (Option Draft) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_draft_by_id" (← LipDb.Queries.GetDraftById.run db { id }) with
  | none => return none
  | some row =>
    let d := row.val
    return some (← mkDraft d.id d.userId d.recipientKind d.channelId d.directUserIds d.topic d.content d.timestamp)

def upsertDraft (db : DbConn) (d : Draft) : Async Unit := do
  let (recipientKind, channelId, directUserIds) ← encodeRecipient d.recipient
  exec "upsert_draft" (LipDb.Queries.UpsertDraft.run db {
    id := ← toInt64 d.id, userId := ← toInt64 d.userId, recipientKind, channelId, directUserIds
    topic := d.topic, content := d.content, timestamp := ← toInt64 d.timestamp
  })

def deleteDraft (db : DbConn) (id : Nat) : Async Unit := do
  exec "delete_draft" (LipDb.Queries.DeleteDraft.run db { id := ← toInt64 id })

-- Scheduled Messages & Reminders

/-- Keep the generated contract and decoder, but isolate bad values in each row.
Connection errors, schema drift and other query failures must still propagate. -/
private def scheduledRows (spec : Pgx.Typed.QuerySpec LipDb.database α β card) :
    Pgx.Typed.QuerySpec LipDb.database α (Option β) card :=
  { spec with
    decode := fun catalog columns values =>
      match spec.decode catalog columns values with
      | .ok row => .ok (some row)
      | .error (.decode _) | .error (.constraintViolation _) => .ok none
      | .error err => .error err
    preparedDecode := none
    preparedSpanDecode := none
    preparedSpanDecoderBundle := none }

def listUserScheduledMessages (db : DbConn) (userId : Nat) : Async (Array ScheduledMessage) := do
  let rows ← unwrap "list_user_scheduled_messages"
    (← Pgx.Typed.fetchMany (scheduledRows LipDb.Queries.ListUserScheduledMessages.spec) db
      { userId := ← toInt64 userId })
  return rows.filterMap fun row => do
    let s := (← row).val
    mkScheduled s.id s.userId s.recipientKind s.channelId s.directUserIds s.topic s.content
      s.deliveryAt s.client s.readBySender s.failed s.origin

structure DueCursor where
  time : Int64 := Int64.minValue
  id : Int64 := 0

def listDueScheduledMessageIds (db : DbConn) (now : Nat) (cursor : DueCursor) : Async (Array DueCursor) := do
  let rows ← unwrap "list_due_scheduled_messages"
    (← LipDb.Queries.ListDueScheduledMessages.run db {
      now := ← toInt64 now, afterTime := cursor.time, afterId := cursor.id })
  return rows.map fun row => { time := row.val.deliveryAt, id := row.val.id }

def listScheduledMessages (db : DbConn) : Async (Array ScheduledMessage) := do
  let rows ← unwrap "list_scheduled_messages"
    (← Pgx.Typed.fetchMany (scheduledRows LipDb.Queries.ListScheduledMessages.spec) db {})
  return rows.filterMap fun row => do
    let s := (← row).val
    mkScheduled s.id s.userId s.recipientKind s.channelId s.directUserIds s.topic s.content
      s.deliveryAt s.client s.readBySender s.failed s.origin

def getScheduledMessageById (db : DbConn) (id : Nat) (quarantineDueAt : Option Nat := none) :
    Async (Option ScheduledMessage) := do
  let some id := toInt64? id | return none
  let some row ← unwrap "get_scheduled_message_by_id"
      (← Pgx.Typed.fetchOptional (scheduledRows LipDb.Queries.GetScheduledMessageById.spec) db { id })
    | return none
  let item := row.bind fun row =>
    let s := row.val
    mkScheduled s.id s.userId s.recipientKind s.channelId s.directUserIds s.topic
      s.content s.deliveryAt s.client s.readBySender s.failed s.origin
  if item.isNone then
    if let some now := quarantineDueAt then
      exec "fail_malformed_scheduled_message" (LipDb.Queries.FailMalformedScheduledMessage.run db {
        id, now := ← toInt64 now
      })
  return item

def upsertScheduledMessage (db : DbConn) (s : ScheduledMessage) : Async Unit := do
  let (recipientKind, channelId, directUserIds) ← encodeRecipient s.recipient
  exec "upsert_scheduled_message" (LipDb.Queries.UpsertScheduledMessage.run db {
    id := ← toInt64 s.id, userId := ← toInt64 s.userId, recipientKind, channelId, directUserIds
    topic := s.topic, content := s.content, deliveryAt := ← toInt64 s.deliveryAt
    client := s.client, readBySender := s.readBySender, failed := s.failed, origin := s.origin
  })

def deleteScheduledMessage (db : DbConn) (id : Nat) : Async Unit := do
  exec "delete_scheduled_message" (LipDb.Queries.DeleteScheduledMessage.run db { id := ← toInt64 id })

def listUserReminders (db : DbConn) (userId : Nat) : Async (Array Reminder) := do
  let rows ← unwrap "list_user_reminders"
    (← LipDb.Queries.ListUserReminders.run db { userId := ← toInt64 userId })
  return rows.map fun row =>
    let r := row.val
    { id := fromInt64 r.id, userId := fromInt64 r.userId, messageId := fromInt64 r.messageId
      scheduledAt := fromInt64 r.scheduledAt, note := r.note, failed := r.failed }

def listDueReminderIds (db : DbConn) (now : Nat) (cursor : DueCursor) : Async (Array DueCursor) := do
  let rows ← unwrap "list_due_reminders"
    (← LipDb.Queries.ListDueReminders.run db {
      now := ← toInt64 now, afterTime := cursor.time, afterId := cursor.id })
  return rows.map fun row => { time := row.val.scheduledAt, id := row.val.id }

def listReminders (db : DbConn) : Async (Array Reminder) := do
  let rows ← unwrap "list_reminders" (← LipDb.Queries.ListReminders.run db {})
  return rows.map fun row =>
    let r := row.val
    { id := fromInt64 r.id, userId := fromInt64 r.userId, messageId := fromInt64 r.messageId
      scheduledAt := fromInt64 r.scheduledAt, note := r.note, failed := r.failed }

def getReminderById (db : DbConn) (id : Nat) : Async (Option Reminder) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_reminder_by_id" (← LipDb.Queries.GetReminderById.run db { id }) with
  | none => return none
  | some row =>
    let r := row.val
    return some {
      id := fromInt64 r.id, userId := fromInt64 r.userId, messageId := fromInt64 r.messageId
      scheduledAt := fromInt64 r.scheduledAt, note := r.note, failed := r.failed
    }

def upsertReminder (db : DbConn) (r : Reminder) : Async Unit := do
  exec "upsert_reminder" (LipDb.Queries.UpsertReminder.run db {
    id := ← toInt64 r.id, userId := ← toInt64 r.userId, messageId := ← toInt64 r.messageId
    scheduledAt := ← toInt64 r.scheduledAt, note := r.note, failed := r.failed
  })

def deleteReminder (db : DbConn) (id : Nat) : Async Unit := do
  exec "delete_reminder" (LipDb.Queries.DeleteReminder.run db { id := ← toInt64 id })

-- Uploads

def getUploadById (db : DbConn) (id : Nat) : Async (Option Upload) := do
  let some id := toInt64? id | return none
  match ← unwrap "get_upload_by_id" (← LipDb.Queries.GetUploadById.run db { id }) with
  | none => return none
  | some row =>
    let u := row.val
    return some {
      id := fromInt64 u.id, ownerId := fromInt64 u.ownerId, path := u.path
      fileName := u.fileName, contentType := u.contentType, size := fromInt64 u.size
      timestamp := fromInt64 u.timestamp
    }

def getUploadByPath (db : DbConn) (path : String) : Async (Option Upload) := do
  match ← unwrap "get_upload_by_path" (← LipDb.Queries.GetUploadByPath.run db { path }) with
  | none => return none
  | some row =>
    let u := row.val
    return some {
      id := fromInt64 u.id, ownerId := fromInt64 u.ownerId, path := u.path
      fileName := u.fileName, contentType := u.contentType, size := fromInt64 u.size
      timestamp := fromInt64 u.timestamp
    }

def listUserUploads (db : DbConn) (ownerId : Nat) : Async (Array (Upload × Bool)) := do
  let rows ← unwrap "list_user_uploads"
    (← LipDb.Queries.ListUserUploads.run db { ownerId := ← toInt64 ownerId })
  return rows.map fun row =>
    let u := row.val
    let file : Upload := {
      id := fromInt64 u.id, ownerId := fromInt64 u.ownerId, path := u.path
      fileName := u.fileName, contentType := u.contentType, size := fromInt64 u.size
      timestamp := fromInt64 u.timestamp
    }
    (file, u.deletionPending)

def listUploads (db : DbConn) : Async (Array Upload) := do
  let rows ← unwrap "list_uploads" (← LipDb.Queries.ListUploads.run db {})
  return rows.map fun row =>
    let u := row.val
    { id := fromInt64 u.id, ownerId := fromInt64 u.ownerId, path := u.path
      fileName := u.fileName, contentType := u.contentType, size := fromInt64 u.size
      timestamp := fromInt64 u.timestamp }

def totalUploadBytes (db : DbConn) : Async Nat := do
  let row ← unwrap "total_upload_bytes" (← LipDb.Queries.TotalUploadBytes.run db {})
  return row.val.total.map fromInt64 |>.getD 0

def upsertUpload (db : DbConn) (u : Upload) : Async Unit := do
  exec "upsert_upload" (LipDb.Queries.UpsertUpload.run db {
    id := ← toInt64 u.id, ownerId := ← toInt64 u.ownerId, path := u.path
    fileName := u.fileName, contentType := u.contentType
    size := ← toInt64 u.size, timestamp := ← toInt64 u.timestamp
  })

def markUploadForDeletion (db : DbConn) (id : Nat) : Async Unit := do
  exec "mark_upload_for_deletion" (LipDb.Queries.MarkUploadForDeletion.run db { id := ← toInt64 id })

def deleteUpload (db : DbConn) (file : Upload) : Async Bool := do
  let row ← unwrap "delete_upload"
    (← LipDb.Queries.DeleteUpload.run db { id := ← toInt64 file.id, path := file.path })
  return row.isSome

-- Full snapshot & initial seeding (used only by tests, CLI tools, and empty-DB bootstrap)

def loadFullChatState (db : DbConn) : Async ChatState := do
  let r ← getRealm db
  return {
    formatVersion := 1
    realmName := r.realmName
    realmSettings := r.realmSettings
    defaultChannelIds := r.defaultChannelIds
    users := ← listUsers db
    sessions := ← listSessions db
    externalIdentities := ← listExternalIdentities db
    oauthGrants := ← listOAuthGrants db
    channels := ← listChannels db
    channelFolders := ← listChannelFolders db
    subscriptions := ← listSubscriptions db
    messages := ← listMessages db
    topicPrefs := ← listTopicPrefs db
    userStatuses := ← listUserStatuses db
    drafts := ← listDrafts db
    scheduledMessages := ← listScheduledMessages db
    reminders := ← listReminders db
    uploads := ← listUploads db
    nextUserId := r.nextUserId
    nextChannelId := r.nextChannelId
    nextMessageId := r.nextMessageId
    nextDraftId := r.nextDraftId
    nextScheduledMessageId := r.nextScheduledMessageId
    nextReminderId := r.nextReminderId
    nextUploadId := r.nextUploadId
  }

def seedChatState (db : DbConn) (initial : ChatState) : Async Unit := do
  upsertRealm db {
    realmName := initial.realmName
    realmSettings := initial.realmSettings
    defaultChannelIds := initial.defaultChannelIds
    nextUserId := initial.nextUserId
    nextChannelId := initial.nextChannelId
    nextMessageId := initial.nextMessageId
    nextDraftId := initial.nextDraftId
    nextScheduledMessageId := initial.nextScheduledMessageId
    nextReminderId := initial.nextReminderId
    nextUploadId := initial.nextUploadId
  }
  for u in initial.users do upsertUser db u
  for c in initial.channels do upsertChannel db c
  for f in initial.channelFolders do upsertChannelFolder db f
  for s in initial.sessions do upsertSession db s
  for e in initial.externalIdentities do upsertExternalIdentity db e
  for g in initial.oauthGrants do upsertOAuthGrant db g
  for s in initial.subscriptions do upsertSubscription db s
  for m in initial.messages do upsertMessage db m
  for p in initial.topicPrefs do upsertTopicPref db p
  for s in initial.userStatuses do upsertUserStatus db s
  for d in initial.drafts do upsertDraft db d
  for s in initial.scheduledMessages do upsertScheduledMessage db s
  for r in initial.reminders do upsertReminder db r
  for u in initial.uploads do upsertUpload db u

/-- Build a lightweight scoped `ChatState` view with only the metadata needed by pure helpers
(never loads sessions, uploads, drafts, or unrelated messages). -/
def loadCoreContext (db : DbConn) (userId : Nat) : Async ChatState := do
  let r ← getRealm db
  return {
    realmName := r.realmName
    realmSettings := r.realmSettings
    defaultChannelIds := r.defaultChannelIds
    users := ← listUsers db
    channels := ← listChannels db
    subscriptions := ← listUserSubscriptions db userId
    topicPrefs := ← listUserTopicPrefs db userId
    nextUserId := r.nextUserId
    nextChannelId := r.nextChannelId
    nextMessageId := r.nextMessageId
    nextDraftId := r.nextDraftId
    nextScheduledMessageId := r.nextScheduledMessageId
    nextReminderId := r.nextReminderId
    nextUploadId := r.nextUploadId
  }

end Db
end Lip
