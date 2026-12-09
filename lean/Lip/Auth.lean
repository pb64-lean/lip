import Lip.Store
import Lip.Api
import LeanAuth.OAuth
import LeanAuth.Pbkdf2
import Std.Time

namespace Lip.Auth
open Lean

def equal (expected actual : String) : Bool := Id.run do
  let expected := expected.toUTF8
  let actual := actual.toUTF8
  let mut difference : UInt8 := if expected.size == actual.size then 0 else 1
  for index in [:max expected.size actual.size] do
    difference := difference ||| ((expected[index]?.getD 0) ^^^ (actual[index]?.getD 0))
  return difference == 0

private def fromBase64 (source : String) : Option String := do
  let alphabet := "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/".toList.toArray
  let characters := source.toList.toArray
  guard (!characters.isEmpty && characters.size % 4 == 0)
  let mut bytes := ByteArray.empty
  for index in [:characters.size / 4] do
    let start := index * 4
    let a ← alphabet.idxOf? characters[start]!
    let b ← alphabet.idxOf? characters[start + 1]!
    bytes := bytes.push (UInt8.ofNat (a * 4 + b / 16))
    if characters[start + 2]! == '=' then
      guard (start + 4 == characters.size && characters[start + 3]! == '=' && b % 16 == 0)
    else
      let c ← alphabet.idxOf? characters[start + 2]!
      bytes := bytes.push (UInt8.ofNat (b % 16 * 16 + c / 4))
      if characters[start + 3]! == '=' then
        guard (start + 4 == characters.size && c % 4 == 0)
      else
        let d ← alphabet.idxOf? characters[start + 3]!
        bytes := bytes.push (UInt8.ofNat (c % 4 * 64 + d))
  String.fromUTF8? bytes

def basic (state : ChatState) (authorization : String) : Option User := do
  let [scheme, encoded] := authorization.splitOn " " | none
  guard (scheme.toLower == "basic")
  let credentials ← fromBase64 encoded
  let [email, apiKey] := credentials.splitOn ":" | none
  let user ← state.userByEmail? email
  guard (user.active && !user.apiKey.isEmpty && equal user.apiKey apiKey)
  return user

private def passwordLengthValid (password : String) : Bool :=
  password.length >= 8 && password.utf8ByteSize <= 256

private def bytesToHex (bytes : ByteArray) : String := Id.run do
  let digits := "0123456789abcdef".toList.toArray
  let mut out := ""
  for byte in bytes.data do
    out := out.push digits[byte.toNat / 16]! |>.push digits[byte.toNat % 16]!
  return out

private def hexDigit? (c : Char) : Option UInt8 :=
  if '0' ≤ c && c ≤ '9' then some (UInt8.ofNat (c.toNat - '0'.toNat))
  else if 'a' ≤ c && c ≤ 'f' then some (UInt8.ofNat (10 + c.toNat - 'a'.toNat))
  else if 'A' ≤ c && c ≤ 'F' then some (UInt8.ofNat (10 + c.toNat - 'A'.toNat))
  else none

private def hexToBytes? (hex : String) : Option ByteArray := do
  let chars := hex.toList.toArray
  guard (chars.size % 2 == 0)
  let mut out := ByteArray.emptyWithCapacity (chars.size / 2)
  for index in [:chars.size / 2] do
    let hi ← hexDigit? chars[2 * index]!
    let lo ← hexDigit? chars[2 * index + 1]!
    out := out.push ((hi <<< 4) ||| lo)
  return out

private def dummySaltBytes : ByteArray := ByteArray.mk (Array.replicate 16 0)

private def derivePassword (saltBytes : ByteArray) (password : String) : IO String := do
  -- Hex-encoding UTF-8 password bytes matches legacy `openssl enc -pbkdf2` hashes byte-for-byte.
  let input := bytesToHex password.toUTF8
  match LeanAuth.Pbkdf2.hmacSha256 input.toUTF8 saltBytes 600000 32 with
  | .ok key => return bytesToHex key
  | .error err => throw (IO.userError s!"PBKDF2-HMAC-SHA256 failed: {err}")

private def passwordHash (password : String) : IO String := do
  let salt ← randomToken 16
  let some saltBytes := hexToBytes? salt | throw (IO.userError "Invalid generated PBKDF2 salt")
  let key ← derivePassword saltBytes password
  return s!"pbkdf2-sha256-600000${salt}${key}"

def verify (candidate : Option User) (password : String) : IO (Option User) := do
  unless passwordLengthValid password do return none
  let stored := candidate.map (·.passwordHash) |>.getD ""
  let (saltBytes, expected) := match stored.splitOn "$" with
    | ["pbkdf2-sha256-600000", salt, key] =>
      match hexToBytes? salt with
      | some bytes => if bytes.size == 16 then (bytes, key.toLower) else (dummySaltBytes, "")
      | none => (dummySaltBytes, "")
    | _ => (dummySaltBytes, "")
  let derived ← derivePassword saltBytes password
  return if !expected.isEmpty && equal expected derived then candidate.filter (·.active) else none

def changePassword (store : Store) (user : User) (currentSession : Option Session)
    (oldPassword newPassword : String) : IO ApiResult := do
  unless passwordLengthValid newPassword do
    return .error (ApiError.badRequest "Password must contain at least 8 characters and at most 256 UTF-8 bytes")
  let some _ ← verify (some user) oldPassword | return .error (ApiError.badRequest "Password is incorrect")
  let nextHash ← passwordHash newPassword
  store.modify fun state => do
    let some current := state.user? user.id | throw (ApiError.unauthorized)
    unless current.active && equal current.passwordHash user.passwordHash do
      throw (ApiError.unauthorized)
    let users := state.users.map (fun candidate =>
      if candidate.id == user.id then { candidate with passwordHash := nextHash } else candidate)
    let sessions := state.sessions.filter (fun session =>
      session.userId != user.id || currentSession.any (fun active => active.token == session.token))
    return (ok [], { state with users, sessions }, #[])

def person (user : User) : Json :=
  let fields := [
  ("user_id", toJson user.id), ("full_name", toJson user.fullName),
  ("email", toJson user.email), ("delivery_email", toJson user.email),
  ("date_joined", toJson (Std.Time.DateTime.ofTimestampWithZone
    (Std.Time.Timestamp.ofSecondsSinceUnixEpoch (Std.Time.Second.Offset.ofInt user.joinedAt))
    Std.Time.TimeZone.UTC).toISO8601String),
  ("avatar_url", toJson (user.publicAvatarUrl.getD "/static/images/default-avatar.png")),
  ("avatar_source", toJson (if user.avatarUrl.isSome then "U" else "G")),
  ("avatar_version", toJson (1 : Nat)),
  ("is_active", toJson user.active), ("is_bot", toJson user.isBot),
  ("is_owner", toJson (user.role == 100)), ("is_admin", toJson user.isAdministrator),
  ("is_moderator", toJson (user.role == 300)), ("is_guest", toJson user.isGuest),
  ("is_imported_stub", toJson false), ("role", toJson user.role),
  ("timezone", toJson ((jget user.settings "timezone" : Option String).getD "UTC")),
  ("profile_data", user.settings.getObjValD "profile_data")
  ].filter (fun entry => entry.1 != "profile_data" || entry.2 != Json.null)
  let botFields := if user.isBot then
    [("bot_type", toJson (1 : Nat)), ("bot_owner_id", toJson user.botOwnerId)] else []
  let systemBot := if (jget user.settings "is_system_bot" : Option Bool) == some true then
    [("is_system_bot", toJson true)] else []
  Json.mkObj (fields ++ botFields ++ systemBot)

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
  store.modify fun state => do
    if let some id := actor then
      unless (state.user? id).any (fun user => user.active && user.isAdministrator) do
        throw (ApiError.forbidden "Organization administrator access required")
    if (state.userByEmail? email).isSome then
      throw (ApiError.badRequest "Email address already in use")
    let user : User := {
      id := state.nextUserId, email, fullName, apiKey, passwordHash := hash
      role, joinedAt := now
    }
    let state := { state with users := state.users.push user, nextUserId := user.id + 1 }
    let state := state.subscribeToDefaults user
    let event : PendingEvent := {
      data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "add"), ("person", person user)]
    }
    return (user, state, #[event])

def createSession (store : Store) (user : User) : IO (Except ApiError Session) := do
  let token ← randomToken
  let csrf ← randomToken 16
  let now ← unixSeconds
  let session : Session := { token, csrf, userId := user.id, expiresAt := now + 14 * 86400 }
  store.modify fun state => do
    unless (state.user? user.id).any (fun current =>
        current.active && equal current.passwordHash user.passwordHash) do
      throw (ApiError.unauthorized)
    let sessions := (state.sessions.filter (now < ·.expiresAt)).push session
    return (session, { state with sessions }, #[])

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
  store.modify fun state => do
    -- 1. Existing immutable (issuer, subject) link
    if let some existingLink := state.externalIdentities.find? (fun ext =>
        ext.issuer == claims.issuer && ext.subject == claims.subject) then
      let some user := state.user? existingLink.userId | throw (ApiError.unauthorized "Account not found")
      unless user.active do throw (ApiError.forbidden "Account is deactivated")
      let updatedEmail := (claims.email?.map (·.trimAscii.toString.toLower)).getD existingLink.email
      let externalIdentities := state.externalIdentities.map fun ext =>
        if ext.issuer == claims.issuer && ext.subject == claims.subject then
          { ext with email := updatedEmail }
        else ext
      let (user, users, events) :=
        if picture?.isSome && picture? != user.avatarUrl then
          let nextUser := { user with avatarUrl := picture? }
          let nextUsers := state.users.map fun u => if u.id == user.id then nextUser else u
          let ev : PendingEvent := {
            data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "update"), ("person", person nextUser)]
          }
          (nextUser, nextUsers, #[ev])
        else
          (user, state.users, #[])
      return (user, { state with users, externalIdentities }, events)

    -- 2. New binding requires verified email
    unless claims.emailVerified do
      throw (ApiError.forbidden "A verified email address is required to sign in with Google")
    let some rawEmail := claims.email? | throw (ApiError.forbidden "Email claim missing from identity token")
    let email := rawEmail.trimAscii.toString.toLower
    unless validNormalizedEmail email do
      throw (ApiError.badRequest "Invalid email address")

    -- 3. Optional domain allowlist
    if !policy.allowedDomains.isEmpty then
      let some domain := emailDomain? email | throw (ApiError.forbidden "Email domain not allowed")
      unless policy.allowedDomains.any (fun allowed => allowed.trimAscii.toString.toLower == domain) do
        throw (ApiError.forbidden "Email domain is not permitted for this organization")

    -- 4. Link to existing account with matching verified email
    if let some existing := state.userByEmail? email then
      unless policy.linkByVerifiedEmail do
        throw (ApiError.forbidden "An account with this email already exists")
      unless existing.active do
        throw (ApiError.forbidden "Account is deactivated")
      let link : ExternalIdentity := {
        provider, issuer := claims.issuer, subject := claims.subject,
        email, userId := existing.id, linkedAt := now
      }
      let (linkedUser, users, events) :=
        if existing.avatarUrl.isNone && picture?.isSome then
          let nextUser := { existing with avatarUrl := picture? }
          let nextUsers := state.users.map fun u => if u.id == existing.id then nextUser else u
          let ev : PendingEvent := {
            data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "update"), ("person", person nextUser)]
          }
          (nextUser, nextUsers, #[ev])
        else
          (existing, state.users, #[])
      return (linkedUser, { state with users, externalIdentities := state.externalIdentities.push link }, events)

    -- 5. Provision a new passwordless account
    unless policy.allowSignup do
      throw (ApiError.forbidden "New account registration is disabled; contact an administrator")
    let role := if state.users.isEmpty then 100 else 400
    let fullName := sanitizeDisplayName claims.name? email
    let user : User := {
      id := state.nextUserId, email, fullName, apiKey, passwordHash := ""
      role, joinedAt := now, avatarUrl := picture?
    }
    let link : ExternalIdentity := {
      provider, issuer := claims.issuer, subject := claims.subject,
      email, userId := user.id, linkedAt := now
    }
    let state := { state with
      users := state.users.push user
      externalIdentities := state.externalIdentities.push link
      nextUserId := user.id + 1
    }
    let state := state.subscribeToDefaults user
    let event : PendingEvent := {
      data := Json.mkObj [("type", toJson "realm_user"), ("op", toJson "add"), ("person", person user)]
    }
    return (user, state, #[event])

/-- Upsert an AEAD-encrypted OAuth token grant for `userId` and `provider`. -/
def saveOAuthGrant (store : Store) (provider issuer subject : String) (userId : Nat)
    (scopes : Array String) (encryptedToken : String) (expiresAt : Option Nat) :
    IO (Except ApiError Unit) := do
  let now ← unixSeconds
  store.modify fun state => do
    unless (state.user? userId).any (·.active) do throw (ApiError.unauthorized)
    let others := state.oauthGrants.filter fun g => !(g.provider == provider && g.userId == userId)
    let grant : OAuthGrant := {
      provider, issuer, subject, userId, scopes, encryptedToken, expiresAt, updatedAt := now
    }
    return ((), { state with oauthGrants := others.push grant }, #[])

/-- Remove a stored OAuth token grant for `userId` and `provider`. -/
def deleteOAuthGrant (store : Store) (provider : String) (userId : Nat) :
    IO (Except ApiError Unit) := do
  store.modify fun state =>
    let remaining := state.oauthGrants.filter fun g => !(g.provider == provider && g.userId == userId)
    .ok ((), { state with oauthGrants := remaining }, #[])

end Lip.Auth
