import Lip.Store
import Lip.Api
import LipProto.Wire
import HaclStar.ConstantTime
import LeanAuth.OAuth
import LeanAuth.Password
import LeanAuth.WebAuth
import Std.Time

namespace Lip.Auth
open Lean Std.Async

def equal (expected actual : String) : Bool :=
  HaclStar.ConstantTime.stringEqual expected actual

def basic (store : Store) (authorization : String) : IO (Option User) := do
  let some (email, apiKey) := LeanAuth.BasicAuth.parse authorization | return none
  store.withReadIO fun db => do
    let some user ← Db.getUserByEmail db email | return none
    if user.active && !user.apiKey.isEmpty && equal user.apiKey apiKey then
      return some user
    else
      return none

private def passwordPolicy : LeanAuth.Password.Policy := {}

private def passwordLengthValid (password : String) : Bool :=
  passwordPolicy.valid password

private def passwordHash (password : String) : IO String := do
  match ← LeanAuth.Password.hash password passwordPolicy with
  | .ok hashed => return hashed
  | .error err => throw (IO.userError s!"Password hashing failed: {err}")

def verify (candidate : Option User) (password : String) : IO (Option User) := do
  let stored := candidate.map (·.passwordHash)
  match LeanAuth.Password.verify stored password passwordPolicy with
  | .ok true => return candidate.filter (·.active)
  | .ok false => return none
  | .error err => throw (IO.userError s!"Password verification failed: {err}")

def changePassword (store : Store) (user : User) (currentSession : Option Session)
    (oldPassword newPassword : String) : IO ApiResult := do
  unless passwordLengthValid newPassword do
    return .error (ApiError.badRequest "Password must contain at least 8 characters and at most 256 UTF-8 bytes")
  let some _ ← verify (some user) oldPassword | return .error (ApiError.badRequest "Password is incorrect")
  let nextHash ← passwordHash newPassword
  store.withTx fun db => do
    let some current ← Db.getUserForUpdate db user.id | return .error ApiError.unauthorized
    unless current.active && equal current.passwordHash user.passwordHash do
      return .error ApiError.unauthorized
    Db.upsertUser db { current with passwordHash := nextHash }
    match currentSession with
    | some active => Db.deleteUserSessionsExcept db user.id active.token
    | none => Db.deleteUserSessions db user.id
    return .ok (ok [])

def person (user : User) : Json :=
  let wire : LipProto.Wire.UserWire := {
    user_id := user.id
    email := user.email
    delivery_email := user.email
    full_name := user.fullName
    avatar_url := user.publicAvatarUrl.getD ""
    avatar_source := if user.avatarUrl.isSome then "U" else "G"
    avatar_version := 1
    is_active := user.active
    is_bot := user.isBot
    is_owner := user.role == 100
    is_admin := user.isAdministrator
    is_moderator := user.isModerator
    is_guest := user.isGuest
    role := user.role
    timezone := (jget user.settings "timezone" : Option String).getD "UTC"
  }
  let extra := [
    ("date_joined", toJson (Std.Time.DateTime.ofTimestampWithZone
      (Std.Time.Timestamp.ofSecondsSinceUnixEpoch (Std.Time.Second.Offset.ofInt user.joinedAt))
      Std.Time.TimeZone.UTC).toISO8601String),
    ("is_imported_stub", toJson false),
    ("profile_data", user.settings.getObjValD "profile_data")
  ].filter (fun entry => entry.1 != "profile_data" || entry.2 != Json.null)
  let botFields := if user.isBot then
    [("bot_type", toJson (1 : Nat)), ("bot_owner_id", toJson user.botOwnerId)] else []
  let systemBot := if (jget user.settings "is_system_bot" : Option Bool) == some true then
    [("is_system_bot", toJson true)] else []
  (toJson wire).mergeObj (Json.mkObj (extra ++ botFields ++ systemBot))

private def subscribeToDefaultsInTx (db : DbConn) (user : User) : Async Unit := do
  if user.isGuest then return
  let realm ← Db.getRealm db
  if realm.defaultChannelIds.isEmpty then return
  let channels ← Db.listChannels db
  for channel in channels do
    if realm.defaultChannelIds.contains channel.id && !channel.isPrivate && !channel.isArchived &&
        !channel.subscribers.contains user.id then
      let notifications := (channel.settings.getObjValAs? Bool "default_push_notifications").toOption.getD false
      let settings := Json.mkObj (if notifications then [("push_notifications", toJson true)] else [])
      Db.upsertChannel db { channel with subscribers := channel.subscribers.push user.id }
      Db.upsertSubscription db {
        userId := user.id
        channelId := channel.id
        historyStartId := realm.nextMessageId
        settings
      }

def addUser (store : Store) (actor : Option Nat) (email fullName password : String)
    (role : Nat := 400) : IO (Except ApiError User) := do
  let email := email.trimAscii.toString.toLower
  let fullName := fullName.trimAscii.toString
  let validEmail := match email.splitOn "@" with
    | [localPart, domain] => !localPart.isEmpty && !domain.isEmpty &&
        email.toList.all (fun c => !c.isWhitespace && c != ':' && c.toNat >= 32)
    | _ => false
  unless validEmail && email.utf8ByteSize <= 254 do
    return .error (ApiError.badRequest "Invalid email address")
  unless !fullName.isEmpty && fullName.length <= 100 && fullName.toList.all (·.toNat >= 32) do
    return .error (ApiError.badRequest "Invalid full name")
  unless passwordLengthValid password do
    return .error (ApiError.badRequest "Password must contain at least 8 characters and at most 256 UTF-8 bytes")
  let hash ← passwordHash password
  let apiKey ← randomToken 16
  let now ← unixSeconds
  store.withEventTx fun db => do
    if let some id := actor then
      unless (← Db.getUserById db id).any (fun user => user.active && user.isAdministrator) do
        return .error (ApiError.forbidden "Organization administrator access required")
    if (← Db.getUserByEmail db email).isSome then
      return .error (ApiError.badRequest "Email address already in use")
    let id ← Db.allocUserId db
    let user : User := {
      id, email, fullName, apiKey, passwordHash := hash
      role, joinedAt := now
    }
    Db.upsertUser db user
    subscribeToDefaultsInTx db user
    let event : PendingEvent := {
      data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "add"), ("person", person user)]
    }
    return .ok (user, #[event])

def createSession (store : Store) (user : User) : IO (Except ApiError Session) := do
  let token ← randomToken
  let csrf ← randomToken 16
  let now ← unixSeconds
  let session : Session := { token, csrf, userId := user.id, expiresAt := now + 14 * 86400 }
  store.withTx fun db => do
    unless (← Db.getUserById db user.id).any (fun current =>
        current.active && equal current.passwordHash user.passwordHash) do
      return .error ApiError.unauthorized
    Db.deleteExpiredSessions db now
    Db.upsertSession db session
    return .ok session

structure OAuthProvisionPolicy where
  allowSignup : Bool := true
  linkByVerifiedEmail : Bool := true
  allowedDomains : Array String := #[]
  deriving Inhabited

private def emailDomain? (email : String) : Option String :=
  match email.splitOn "@" with
  | [localPart, domain] =>
    if !localPart.isEmpty && !domain.isEmpty then some domain.toLower else none
  | _ => none

private def validNormalizedEmail (email : String) : Bool :=
  match email.splitOn "@" with
  | [localPart, domain] =>
    !localPart.isEmpty && !domain.isEmpty && email.utf8ByteSize ≤ 254 &&
      email.toList.all (fun c => !c.isWhitespace && c != ':' && c.toNat ≥ 32)
  | _ => false

private def sanitizeDisplayName (name? : Option String) (email : String) : String :=
  let cleaned := (name?.getD "").trimAscii.toString.toList.filter (fun c => c.toNat ≥ 32 && c != '\x7f')
  let candidate := (String.ofList (cleaned.take 100)).trimAscii.toString
  if !candidate.isEmpty then candidate
  else
    let fallback := (email.splitOn "@").headD "User"
    let fallback := String.ofList (fallback.toList.take 100)
    if fallback.isEmpty then "User" else fallback

private def sanitizeAvatarUrl (url? : Option String) : Option String := do
  let raw ← url?
  let cleaned := raw.trimAscii.toString
  guard (cleaned.startsWith "https://" && cleaned.utf8ByteSize ≤ 1024)
  guard (cleaned.toList.all fun c =>
    c.toNat ≥ 33 && c.toNat < 127 && !(['<', '>', '"', '\''].contains c))
  return cleaned

/-- Resolve an authenticated OIDC identity to a Lip `User`:
1. Existing `(issuer, subject)` binding takes precedence (even if email changed).
2. Otherwise requires `email_verified == true` and optional domain allowlist.
3. If `linkByVerifiedEmail` is enabled and a local account has that email, links it.
4. If `allowSignup` is enabled, provisions a new passwordless account (first user becomes owner). -/
def findOrProvisionOAuthUser (store : Store) (provider : String)
    (claims : LeanAuth.OAuth.OidcClaims) (policy : OAuthProvisionPolicy := {}) :
    IO (Except ApiError User) := do
  let apiKey ← randomToken 16
  let now ← unixSeconds
  let picture? := sanitizeAvatarUrl claims.picture?
  store.withEventTx fun db => do
    -- 1. Existing immutable (issuer, subject) link
    if let some existingLink ← Db.getExternalIdentity db claims.issuer claims.subject then
      let some user ← Db.getUserForUpdate db existingLink.userId
        | return .error (ApiError.unauthorized "Account not found")
      unless user.active do return .error (ApiError.forbidden "Account is deactivated")
      let updatedEmail := (claims.email?.map (·.trimAscii.toString.toLower)).getD existingLink.email
      if updatedEmail != existingLink.email then
        Db.upsertExternalIdentity db { existingLink with email := updatedEmail }
      if picture?.isSome && picture? != user.avatarUrl then
        let nextUser := { user with avatarUrl := picture? }
        Db.upsertUser db nextUser
        let ev : PendingEvent := {
          data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "update"), ("person", person nextUser)]
        }
        return .ok (nextUser, #[ev])
      else
        return .ok (user, #[])

    -- 2. New binding requires verified email
    unless claims.emailVerified do
      return .error (ApiError.forbidden "A verified email address is required to sign in with Google")
    let some rawEmail := claims.email?
      | return .error (ApiError.forbidden "Email claim missing from identity token")
    let email := rawEmail.trimAscii.toString.toLower
    unless validNormalizedEmail email do
      return .error (ApiError.badRequest "Invalid email address")

    -- 3. Optional domain allowlist
    if !policy.allowedDomains.isEmpty then
      let some domain := emailDomain? email
        | return .error (ApiError.forbidden "Email domain not allowed")
      unless policy.allowedDomains.any (fun allowed => allowed.trimAscii.toString.toLower == domain) do
        return .error (ApiError.forbidden "Email domain is not permitted for this organization")

    -- 4. Link to existing account with matching verified email
    if let some existing ← Db.getUserByEmail db email then
      unless policy.linkByVerifiedEmail do
        return .error (ApiError.forbidden "An account with this email already exists")
      unless existing.active do
        return .error (ApiError.forbidden "Account is deactivated")
      let link : ExternalIdentity := {
        provider, issuer := claims.issuer, subject := claims.subject,
        email, userId := existing.id, linkedAt := now
      }
      Db.upsertExternalIdentity db link
      if existing.avatarUrl.isNone && picture?.isSome then
        let nextUser := { existing with avatarUrl := picture? }
        Db.upsertUser db nextUser
        let ev : PendingEvent := {
          data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "update"), ("person", person nextUser)]
        }
        return .ok (nextUser, #[ev])
      else
        return .ok (existing, #[])

    -- 5. Provision a new passwordless account
    unless policy.allowSignup do
      return .error (ApiError.forbidden "New account registration is disabled; contact an administrator")
    let id ← Db.allocUserId db
    let existingCount ← Db.countUsers db
    let role := if existingCount == 0 then 100 else 400
    let fullName := sanitizeDisplayName claims.name? email
    let user : User := {
      id, email, fullName, apiKey, passwordHash := ""
      role, joinedAt := now, avatarUrl := picture?
    }
    let link : ExternalIdentity := {
      provider, issuer := claims.issuer, subject := claims.subject,
      email, userId := user.id, linkedAt := now
    }
    Db.upsertUser db user
    Db.upsertExternalIdentity db link
    subscribeToDefaultsInTx db user
    let event : PendingEvent := {
      data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "add"), ("person", person user)]
    }
    return .ok (user, #[event])

/-- Upsert an AEAD-encrypted OAuth token grant for `userId` and `provider`. -/
def saveOAuthGrant (store : Store) (provider issuer subject : String) (userId : Nat)
    (scopes : Array String) (encryptedToken : String) (expiresAt : Option Nat) :
    IO (Except ApiError Unit) := do
  let now ← unixSeconds
  store.withTx fun db => do
    unless (← Db.getUserById db userId).any (·.active) do return .error ApiError.unauthorized
    let grant : OAuthGrant := {
      provider, issuer, subject, userId, scopes, encryptedToken, expiresAt, updatedAt := now
    }
    Db.upsertOAuthGrant db grant
    return .ok ()

/-- Remove a stored OAuth token grant for `userId` and `provider`. -/
def deleteOAuthGrant (store : Store) (provider : String) (userId : Nat) :
    IO (Except ApiError Unit) :=
  store.withTx fun db => do
    Db.deleteOAuthGrant db provider userId
    return .ok ()

end Lip.Auth
