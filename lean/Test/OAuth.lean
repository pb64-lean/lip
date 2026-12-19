import Lip.App
import Lip.OAuth
import Lip.Telemetry
import HaclStar.Hex
import HaclStar.Signature
import HttpLean.Transport
import Loggers
import Test.PgHelper

open Lip LeanAuth LeanAuth.OAuth
open Lean (Json toJson)

private def ensure (condition : Bool) (msg : String) : IO Unit := do
  unless condition do throw (IO.userError msg)

-- Send the exact Host header (or omit it) without an HTTP client's normalization.
private def checkUnauthenticatedMetrics (addr : Std.Net.SocketAddress) (host : String) : IO Unit := do
  let socket ← Std.Async.TCP.Socket.Client.mk
  (socket.connect addr).block
  try
    (socket.send s!"GET /metrics HTTP/1.1\r\n{host}Connection: close\r\n\r\n".toUTF8).block
    let mut response := ByteArray.empty
    while response.size < 128 do
      let some part ← (socket.recv? 1024).block | break
      response := response ++ part
      if response.data.contains 10 then break
    let status := (((String.fromUTF8? response).getD "").splitOn " ")[1]?
    -- A missing Host may be rejected by the HTTP parser before routing.
    ensure (status == some "401" || (host.isEmpty && status == some "400"))
      s!"unauthenticated /metrics with {repr host} returned {status}"
  finally
    try socket.shutdown.block catch _ => pure ()

private def expectError (result : Except ApiError α) (expected : ApiError) : IO Unit := do
  let .error err := result | throw (IO.userError s!"Expected rejection: {expected.msg}")
  ensure (err.status == expected.status && err.code == expected.code && err.msg == expected.msg)
    s!"Expected {reprStr expected}, got {reprStr err}"

private def seed : ByteArray :=
  HaclStar.Hex.decode! "9d61b19deffd5a60ba844af492ec2cc44449c5697b326919703bac031cae7f60"

private def pubKey : ByteArray :=
  HaclStar.Hex.decode! "d75a980182b10ab7d54bfed3c964073a0ee172f3daa62325af021a68f707511a"

private def testJwks : String :=
  let key := Json.mkObj [
    ("kty", .str "OKP"), ("crv", .str "Ed25519"), ("kid", .str "k1"),
    ("alg", .str "Ed25519"), ("use", .str "sig"), ("x", .str (Base64Url.encode pubKey))
  ]
  (Json.mkObj [("keys", .arr #[key])]).compress

private def signIdToken (issuer clientId sub nonce email : String)
    (emailVerified : Bool := true) (name : String := "Test User")
    (issuedAt : Nat := 1000) (expiresAt : Nat := 2000)
    (picture? : Option String := none) : String := Id.run do
  let header := Json.mkObj [("alg", .str "Ed25519"), ("kid", .str "k1"), ("typ", .str "JWT")]
  let baseClaims := [
    ("iss", .str issuer), ("sub", .str sub), ("aud", .str clientId),
    ("iat", toJson issuedAt), ("exp", toJson expiresAt), ("nonce", .str nonce),
    ("email", .str email), ("email_verified", .bool emailVerified), ("name", .str name)
  ]
  let claims := Json.mkObj (match picture? with
    | some pic => baseClaims ++ [("picture", .str pic)]
    | none => baseClaims)
  let input := Base64Url.encode header.compress.toUTF8 ++ "." ++ Base64Url.encode claims.compress.toUTF8
  return input ++ "." ++ Base64Url.encode (HaclStar.Signature.ed25519Sign seed input.toUTF8)

private def queryParamOfUrl (url key : String) : Option String := do
  let parts := url.splitOn "?"
  guard (parts.length ≥ 2)
  let query := String.intercalate "?" (parts.drop 1)
  (query.splitOn "&").findSome? fun pair =>
    let kv := pair.splitOn "="
    if kv.headD "" == key then some (String.intercalate "=" (kv.drop 1)) else none

private def mkConfig : ProviderConfig := {
  issuer := "https://accounts.google.com"
  authorizationEndpoint := "https://accounts.google.com/o/oauth2/v2/auth"
  tokenEndpoint := "https://oauth2.googleapis.com/token"
  jwksEndpoint := "https://www.googleapis.com/oauth2/v3/certs"
  revocationEndpoint? := some "https://oauth2.googleapis.com/revoke"
  clientId := "lip-test-client"
  clientSecret := "lip-test-secret"
  redirectUri := "https://lean.softshell.ai/auth/google/callback"
  algorithms := #[.ed25519]
  accessType? := some "offline"
  includeGrantedScopes := true
  clockSkewSeconds := 0
}

private structure LoginFixture where
  subject : String
  email : String
  name : String
  verified : Bool := true
  includeRefresh : Bool := true
  picture? : Option String := none
  nonce : String := ""

private def loginAs (store : Store) (next : Std.Mutex LoginFixture)
    (svc : OAuthService) (fixture : LoginFixture) (wrongState : Bool := false)
    (linkSession? : Option String := none) : IO (Except ApiError OAuthService.Completion) := do
  let .ok (tx, url) ← svc.start (linkSession? := linkSession?) | throw (IO.userError "start Google sign-in")
  let some state := queryParamOfUrl url "state" | throw (IO.userError "missing state")
  let some nonce := queryParamOfUrl url "nonce" | throw (IO.userError "missing nonce")
  next.atomically (set { fixture with nonce })
  svc.complete store tx {
    code? := some "test-code"
    state? := some (if wrongState then "wrong-state" else state)
  } linkSession?

private def checkLinkConstraints (databaseUrl : String) (alice carol : User) : IO Unit := do
  -- Both rows would be valid under just the (issuer, subject) primary key.
  -- Carol has no links yet, so the second row only conflicts by provider and subject.
  let results ← Lip.Test.queryRawSql databaseUrl
    s!"INSERT INTO lip.external_identities (issuer, subject, provider, email, user_id)
     VALUES ('https://accounts.google.com', 'other-alice', 'google', 'alice@example.com', {alice.id}),
            ('https://other.example.com', 'sub-alice', 'google', 'carol@softshell.ai', {carol.id})
     ON CONFLICT DO NOTHING RETURNING user_id"
  let some rs := results[0]? | throw (IO.userError "missing identity constraint result")
  ensure rs.rows.isEmpty "provider/user and provider/subject uniqueness enforced by PostgreSQL"

private def verifyLinkRoute (http : HttpLean.Client) (base : String) (store : Store)
    (session : Session) (next : Std.Mutex LoginFixture) (fixture : LoginFixture)
    (revokeStatus : Std.Mutex Nat) : IO Unit := do
  let linkUrl := base ++ "/json/oauth/google/link"
  let cookie := "sessionid=" ++ session.token
  let headers := #[("cookie", cookie), ("x-csrftoken", session.csrf)]
  let .ok anon ← http.send { method := "POST", url := linkUrl }
    | throw (IO.userError "anonymous link request")
  ensure (anon.status == 401) "link requires authentication"
  let .ok noCsrf ← http.send { method := "POST", url := linkUrl, headers := #[("cookie", cookie)] }
    | throw (IO.userError "link request without CSRF")
  ensure (noCsrf.status == 403) "link requires CSRF"
  let revoke : HttpLean.Request := { method := "POST", url := base ++ "/json/oauth/google/revoke", headers }
  revokeStatus.atomically (set 503)
  let .ok failed ← http.send revoke | throw (IO.userError "failed revoke request")
  ensure (failed.status == 502 && ((← store.read).oauthGrant? "google" session.userId).isSome)
    "revoke route returns provider failure and keeps grant"
  revokeStatus.atomically (set 200)
  let .ok revoked ← http.send revoke | throw (IO.userError "retry revoke request")
  ensure (revoked.status == 200 && ((← store.read).oauthGrant? "google" session.userId).isNone)
    "revoke route succeeds on retry"
  for includeSession in [false, true] do
    let .ok link ← http.send { method := "POST", url := linkUrl, headers }
      | throw (IO.userError "POST Google link")
    let .ok json := Json.parse ((String.fromUTF8? link.body).getD "") | throw (IO.userError "link JSON")
    let .ok url := json.getObjValAs? String "authorize_url" | throw (IO.userError "link URL")
    let some state := queryParamOfUrl url "state" | throw (IO.userError "link state")
    let some nonce := queryParamOfUrl url "nonce" | throw (IO.userError "link nonce")
    let some oauthCookie := link.headers.get? "set-cookie" | throw (IO.userError "link cookie")
    let cookies := (oauthCookie.splitOn ";").headD "" ++ (if includeSession then "; " ++ cookie else "")
    next.atomically (set { fixture with nonce })
    let .ok reply ← http.send {
      url := s!"{base}/auth/google/callback?code=replace&state={state}"
      headers := #[("cookie", cookies)]
    } | throw (IO.userError "link callback")
    let saved ← store.read
    let linked := saved.externalIdentitiesForUser session.userId
    if includeSession then
      ensure (reply.status == 303 && reply.headers.get? "location" == some "/#settings" &&
          linked.map (·.subject) == #[fixture.subject] &&
          (saved.oauthGrant? "google" session.userId).any (·.subject == fixture.subject))
        "authenticated link replaces only the signed-in user's Google identity"
    else
      ensure (reply.status == 403 && linked.map (·.subject) == #["sub-carol"])
        "link callback without the original session leaves the old identity intact"

private def verifyGrantLifecycle (databaseUrl : String) (store : Store) (svc : OAuthService)
    (alice : User) (nowRef revokeStatus : Std.Mutex Nat)
    (revocations : Std.Mutex (Array String)) (next : Std.Mutex LoginFixture) (fixture : LoginFixture) : IO Unit := do
  -- 2. Encrypted token vault: fresh access token, then auto-refresh after expiry, then revoke
  let .ok tok1 ← svc.getFreshAccessToken store alice.id | throw (IO.userError "getFreshAccessToken 1")
  ensure (tok1 == "at-sub-alice-1") "initial access token returned"
  -- Verify encrypted token persisted in PostgreSQL does NOT contain plaintext access/refresh tokens
  let grantResultSets ← Lip.Test.queryRawSql databaseUrl "SELECT encrypted_token FROM lip.oauth_grants"
  let some rs := grantResultSets[0]? | throw (IO.userError "missing oauth_grants result set")
  ensure (rs.rows.size == 1) "expected 1 oauth_grants row in PostgreSQL"
  let encryptedCell : String := match rs.get (α := String) 0 0 with
    | .ok s => s
    | .error _ => ""
  ensure (!encryptedCell.isEmpty && !encryptedCell.contains "at-sub-alice-1" && !encryptedCell.contains "rt-sub-alice")
    "tokens encrypted at rest in PostgreSQL"
  let .ok (.signedIn again _) ← loginAs store next svc { fixture with includeRefresh := false }
    | throw (IO.userError "repeat authorization failed")
  let some beforeRefresh := (← store.read).oauthGrant? "google" alice.id
    | throw (IO.userError "missing repeat authorization grant")
  let .ok renewed ← svc.getFreshAccessToken store again.id | throw (IO.userError "missing renewed access token")
  ensure (again.id == alice.id && renewed == "at-sub-alice-2") "new access token was not saved"
  -- Advance clock past expiry and verify automatic refresh
  nowRef.atomically (set 1500)
  let .ok tok2 ← svc.getFreshAccessToken store alice.id | throw (IO.userError "getFreshAccessToken refresh")
  ensure (tok2 == "at-refreshed-2") "expired access token refreshed"
  -- Status JSON exposes metadata without any tokens
  let statusStr := (OAuthService.statusJson (← store.read) alice.id true).compress
  ensure (statusStr.contains "alice@example.com" && !statusStr.contains "at-refreshed-2" && !statusStr.contains "rt-sub-alice")
    "statusJson hides tokens"
  let some refreshed := (← store.read).oauthGrant? "google" alice.id
    | throw (IO.userError "missing refreshed grant")
  expectError (← Auth.deleteRevokedOAuthGrant store beforeRefresh)
    { status := 409, code := "OAUTH_GRANT_CHANGED", msg := "Google grant changed. Retry revocation." }
  let .ok persisted ← svc.getFreshAccessToken store alice.id | throw (IO.userError "missing persisted token")
  ensure (persisted == tok2) "refresh did not persist the replacement token"
  let wrongKeySvc ← OAuthService.create svc.client {} (some seed)
  expectError (← wrongKeySvc.revokeUserGrant store alice.id)
    { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Stored OAuth grant could not be decrypted" }
  let noKeySvc ← OAuthService.create svc.client
  expectError (← noKeySvc.revokeUserGrant store alice.id)
    { status := 500, code := "OAUTH_VAULT_ERROR", msg := "OAuth token vault is not configured" }
  ensure (← revocations.atomically get).isEmpty "decryption errors skip the provider"
  expectError (← svc.revokeUserGrant store alice.id)
    { status := 502, code := "OAUTH_UPSTREAM_ERROR", msg := "Google did not confirm revocation. Please retry." }
  ensure ((← store.read).oauthGrant? "google" alice.id == some refreshed)
    "failed revocation retains the encrypted grant unchanged"
  revokeStatus.atomically (set 200)
  let .ok () ← svc.revokeUserGrant store alice.id | throw (IO.userError "retry revocation")
  let calls ← revocations.atomically get
  ensure (calls.size == 2 && calls.all (·.contains "token=rt-sub-alice")) "retry revokes the same refresh token"
  expectError (← Auth.saveRefreshedOAuthGrant store refreshed refreshed)
    (ApiError.forbidden "The Google grant changed during refresh")
  ensure ((← store.read).oauthGrant? "google" alice.id |>.isNone) "local grant deleted"

private def verifyReplacementRollback (databaseUrl : String) (store : Store) (svc : OAuthService)
    (next : Std.Mutex LoginFixture) (session : Session) : IO Unit := do
  let replacement : LoginFixture := {
    subject := "rejected-replacement", email := "alice@example.com", name := "Alice"
  }
  let before ← store.read
  let original := before.externalIdentitiesForUser session.userId
  ensure (original.map (·.subject) == #["sub-alice"] && (before.oauthGrant? "google" session.userId).isNone)
    "replacement requires the original identity with its grant revoked"
  let verifyUnchanged : IO Unit := do
    let saved ← store.read
    ensure (saved.externalIdentitiesForUser session.userId == original &&
        (saved.oauthGrant? "google" session.userId).isNone)
      "failed replacement must preserve the original identity without a new grant"
  let badKey ← OAuthService.create svc.client svc.policy (some ByteArray.empty)
  expectError (← loginAs store next badKey replacement (linkSession? := some session.token))
    { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Could not encrypt OAuth grant" }
  verifyUnchanged

  -- Force the grant insert to fail after the replacement identity was written.
  discard <| Lip.Test.queryRawSql databaseUrl
    "ALTER TABLE lip.oauth_grants ADD CONSTRAINT reject_replacement CHECK (subject <> 'rejected-replacement')"
  try
    let .error err ← (loginAs store next svc replacement (linkSession? := some session.token)).toBaseIO
      | throw (IO.userError "expected the grant insert to violate the check constraint")
    ensure (err.toString.contains "upsert_oauth_grant: server error 23514" && err.toString.contains "reject_replacement")
      s!"unexpected grant insert error: {err}"
    verifyUnchanged
  finally
    discard <| Lip.Test.queryRawSql databaseUrl
      "ALTER TABLE lip.oauth_grants DROP CONSTRAINT reject_replacement"

private def verifyStaleGrantTarget (store : Store) (alreadyAllocated : Nat) : IO Unit := do
  let before ← store.read
  let issuer := mkConfig.issuer
  let subject := "concurrent-signup"
  let claims : OidcClaims := {
    issuer, subject, nonce := "n", email? := some "signup@example.com", emailVerified := true
    identity := { issuer, subject, audience := #[mkConfig.clientId], issuedAt := 1000, expiresAt := 2000, claims := .null }
  }
  let stale : OAuthGrant := { provider := "google", issuer, subject, userId := alreadyAllocated, encryptedToken := "stale" }
  expectError (← Auth.findOrProvisionOAuthUser store "google" claims (makeGrant? := some fun _ _ => pure (.ok stale)))
    { status := 409, code := "OAUTH_ACCOUNT_CHANGED", msg := "Account changed. Retry sign-in." }
  let saved ← store.read
  ensure (saved.users == before.users && saved.nextUserId == before.nextUserId &&
      saved.externalIdentities == before.externalIdentities && saved.oauthGrants == before.oauthGrants)
    "stale grant target must roll back signup, identity, and grant"

private def verifyServiceFlows (databaseUrl : String) : IO Unit := do
  let nowRef ← Std.Mutex.new (1000 : Nat)
  let aliceFixture : LoginFixture := {
    subject := "sub-alice", email := "alice@example.com", name := "Alice"
    picture? := some "https://lh3.googleusercontent.com/a/alice-v1"
  }
  let next ← Std.Mutex.new aliceFixture
  let refreshVersion ← Std.Mutex.new (2 : Nat)
  let revokeStatus ← Std.Mutex.new (503 : Nat)
  let revocations ← Std.Mutex.new (#[] : Array String)
  let cfg := mkConfig

  let transport : OAuthTransport := {
    postForm := fun url body => do
      let now ← nowRef.atomically get
      if url == cfg.tokenEndpoint then
        if body.contains "grant_type=authorization_code" then
          let fixture ← next.atomically get
          let sub := fixture.subject
          let idt := signIdToken cfg.issuer cfg.clientId sub fixture.nonce fixture.email
            fixture.verified fixture.name now (now + 600) fixture.picture?
          let version := if fixture.includeRefresh then 1 else 2
          let resp := Json.mkObj <| [
            ("access_token", .str s!"at-{sub}-{version}"), ("token_type", .str "Bearer"),
            ("expires_in", toJson (300 : Nat)),
            ("scope", .str "openid email profile"), ("id_token", .str idt)
          ] ++ if fixture.includeRefresh then [("refresh_token", .str s!"rt-{sub}")] else []
          return .ok (200, resp.compress)
        else if body.contains "grant_type=refresh_token" then
          let version ← refreshVersion.atomically do
            let version ← get
            set (version + 1)
            return version
          let resp := Json.mkObj [
            ("access_token", .str s!"at-refreshed-{version}"), ("token_type", .str "Bearer"),
            ("expires_in", toJson (3600 : Nat))
          ]
          return .ok (200, resp.compress)
        else
          return .ok (400, "{}")
      else if some url == cfg.revocationEndpoint? then
        revocations.atomically (modify (·.push body))
        return .ok (← revokeStatus.atomically get, "")
      else
        return .error .transportError
  }

  let jwksProv ← Provider.create cfg.idTokenPolicy (pure (.ok testJwks))
    { lenientJwks := true } (nowRef.atomically get) (pure 0)
  let client : OAuthClient := {
    config := cfg, jwksProvider := jwksProv, transport, nowSeconds := nowRef.atomically get
  }
  let .ok tokenKey := TokenCipher.parseKey "000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f"
    | throw (IO.userError "parse token key")
  let svc ← OAuthService.create client { allowSignup := true, linkByVerifiedEmail := true } (some tokenKey)

  let store ← Store.open databaseUrl {
    realmName := "Lean Chat in Lean"
    channels := #[{ id := 1, name := "general", creatorId := 1 }]
    defaultChannelIds := #[1]
    nextChannelId := 2
  }
  try
    -- 1. First Google login provisions owner (role 100), subscribed to defaults, passwordless
    let .ok (tx1, url1) ← svc.start (some "/#narrow/channel/general") | throw (IO.userError "start 1")
    let some st1 := queryParamOfUrl url1 "state" | throw (IO.userError "state 1")
    let some n1 := queryParamOfUrl url1 "nonce" | throw (IO.userError "nonce 1")
    next.atomically (set { aliceFixture with nonce := n1 })
    let .ok (.signedIn alice ret1) ← svc.complete store tx1 { code? := some "c1", state? := some st1 }
      | throw (IO.userError "complete 1 failed")
    ensure (alice.role == 100 && alice.email == "alice@example.com" && alice.fullName == "Alice" && alice.passwordHash.isEmpty)
      "first Google user is passwordless owner"
    ensure (alice.avatarUrl == some "https://lh3.googleusercontent.com/a/alice-v1")
      "Google picture claim persisted on new OAuth user"
    ensure (alice.publicAvatarUrl.any (·.startsWith "/avatar/1?v="))
      "public avatar URL uses same-origin cache-busted path"
    -- Verify SSRF allowlist on avatar proxy host validation
    ensure (App.isAllowedAvatarUrl "https://lh3.googleusercontent.com/a/alice-v1") "Google CDN avatar URL allowed"
    ensure (App.isAllowedAvatarUrl "https://yt3.ggpht.com/avatar") "ggpht CDN avatar URL allowed"
    ensure (!App.isAllowedAvatarUrl "http://lh3.googleusercontent.com/a/alice-v1") "non-HTTPS avatar rejected"
    ensure (!App.isAllowedAvatarUrl "https://169.254.169.254/latest/meta-data/") "metadata IP avatar rejected"
    ensure (!App.isAllowedAvatarUrl "https://evil.example.com/pic.png") "arbitrary host avatar rejected"
    ensure (!App.isAllowedAvatarUrl "https://lh3.googleusercontent.com:8443/a/pic") "custom port avatar rejected"
    ensure (ret1 == "/#narrow/channel/general") "returnTo preserved"
    ensure ((← store.read).subscription? alice.id 1 |>.isSome) "default channel subscribed"
    -- Passwordless account must reject password login
    ensure ((← Auth.verify (some alice) "password1234").isNone) "passwordless user rejects password"
    -- Session creation works cleanly for passwordless user
    let .ok sess ← Auth.createSession store alice | throw (IO.userError "createSession for OAuth user")
    ensure (!sess.token.isEmpty) "session created"
    -- Single-use replay must fail
    expectError (← svc.complete store tx1 { code? := some "c1", state? := some st1 })
      (ApiError.badRequest "Sign-in session expired or already used; please try again")

    verifyGrantLifecycle databaseUrl store svc alice nowRef revokeStatus revocations next aliceFixture
    verifyReplacementRollback databaseUrl store svc next sess
    verifyStaleGrantTarget store alice.id

    -- 3. Each rejection gets a fresh transaction and independent identity claims.
    expectError (← loginAs store next svc {
      subject := "sub-unverified", email := "unv@example.com", name := "Unv", verified := false
    }) (ApiError.forbidden "A verified email address is required to sign in with Google")
    let bobFixture : LoginFixture := { subject := "sub-bob", email := "bob@example.com", name := "Bob" }
    expectError (← loginAs store next svc bobFixture (wrongState := true))
      (ApiError.forbidden "Invalid sign-in state; please try again")
    let _ ← store.register alice.id "signup"
    let .ok (.signedIn bob _) ← loginAs store next svc bobFixture | throw (IO.userError "valid state rejected")
    ensure (bob.role == 400 && bob.id != alice.id) "second Google user is member"
    let .ok notices ← store.poll alice.id "signup" (-1) | throw (IO.userError "signup poll failed")
    ensure (notices.any fun e => jget e "op" == some "peer_add" && jget e "user_ids" == some #[bob.id])
      "Google signup failed to publish default membership"

    -- 4. Existing local user auto-linked by verified Google email (plus OpenSSL PBKDF2 hash compatibility)
    let .ok localUser ← Auth.addUser store none "carol@softshell.ai" "Carol Local" "carol-secret-pw"
      | throw (IO.userError "addUser carol")
    checkLinkConstraints databaseUrl alice localUser
    ensure ((← Auth.verify (some localUser) "carol-secret-pw").isSome) "HACL* PBKDF2 verifies newly hashed password"
    ensure ((← Auth.verify (some localUser) "wrong-password-1").isNone) "HACL* PBKDF2 rejects wrong password"
    let legacyOpenSslUser : User := {
      localUser with
      passwordHash := "pbkdf2-sha256-600000$0123456789abcdef0123456789abcdef$411a6c56295b2dd411fd7f8f5497fec302ab094a7c58eaaad1723e726920bc35"
    }
    ensure ((← Auth.verify (some legacyOpenSslUser) "alice-password-123").isSome)
      "HACL* PBKDF2 verifies legacy OpenSSL-generated hash byte-for-byte"
    let badSaltUser : User := { localUser with passwordHash := "pbkdf2-sha256-600000$not-hex$abcd" }
    ensure ((← Auth.verify (some badSaltUser) "alice-password-123").isNone)
      "malformed stored salt fails closed without throwing"
    let carolFixture : LoginFixture := {
      subject := "sub-carol", email := "carol@softshell.ai", name := "Carol Google"
    }
    let .ok (.signedIn carol _) ← loginAs store next svc carolFixture | throw (IO.userError "link local account")
    ensure (carol.id == localUser.id) "existing local user auto-linked by verified email"
    let .ok (.signedIn carolAgain _) ← loginAs store next svc { carolFixture with email := "carol-new@softshell.ai" }
      | throw (IO.userError "re-login after email change")
    ensure (carolAgain.id == localUser.id) "immutable (iss, sub) survives email change"

    -- A new Google subject now controls Carol's original (still local) address.
    let reassigned := { carolFixture with subject := "sub-reassigned", name := "Other user" }
    let before ← store.read
    expectError (← loginAs store next svc reassigned)
      (ApiError.forbidden "Sign in to your existing account to replace its Google identity")
    let after ← store.read
    ensure (after.externalIdentities == before.externalIdentities && after.oauthGrants == before.oauthGrants &&
        (after.userByExternalIdentity? cfg.issuer reassigned.subject).isNone)
      "reassigned Google address cannot change any identity or grant"
    let .ok carolSession ← Auth.createSession store carol | throw (IO.userError "Carol session")
    expectError (← loginAs store next svc reassigned (linkSession? := some carolSession.token))
      (ApiError.forbidden "Revoke the existing Google grant before replacing its identity")
    expectError (← loginAs store next svc reassigned (linkSession? := some sess.token))
      (ApiError.forbidden "Use the Google email address for your signed-in account")
    expectError (← loginAs store next svc reassigned (linkSession? := some "revoked-session"))
      (ApiError.unauthorized "Sign in again to link Google")

    -- 5. Test domain and signup restrictions independently.
    let restrictedSvc ← OAuthService.create client { allowedDomains := #["softshell.ai"] }
    expectError (← loginAs store next restrictedSvc {
      subject := "sub-outsider", email := "outsider@gmail.com", name := "Outsider"
    }) (ApiError.forbidden "Email domain is not permitted for this organization")
    let existingOnly ← OAuthService.create client { allowSignup := false }
    expectError (← loginAs store next existingOnly {
      subject := "sub-new", email := "new@softshell.ai", name := "New user"
    }) (ApiError.forbidden "New account registration is disabled; contact an administrator")
    let .ok (.signedIn existingBob _) ← loginAs store next existingOnly bobFixture
      | throw (IO.userError "existing-only sign-in rejected an existing identity")
    ensure (existingBob.id == bob.id) "existing-only policy accepts a linked identity"

    -- 6. Real HTTP route test via Lip.App + Std.Http.Server (including same-origin avatar proxy,
    --    strict /login/ CSP without inline onerror, singleflight LRU avatar cache, and static ETag/304)
    let avatarCache ← AvatarCache.create
    let avatarFetches ← Std.Mutex.new (0 : Nat)
    let samplePng : ByteArray := ByteArray.mk #[0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a]
    let mockAvatarFetch : AvatarFetcher := fun url => do
      avatarFetches.atomically (modify (· + 1))
      if url.contains "dave-v1" then return .ok ("image/png", samplePng)
      else return .error "upstream error"
    -- Set up a temp static directory with a real file and an escaping symlink
    let tmpBase := System.FilePath.mk s!"/tmp/lip-step5-test-{← randomToken 6}"
    let staticRoot := tmpBase / "static"
    let outsideFile := tmpBase / "secret.txt"
    IO.FS.createDirAll staticRoot
    IO.FS.writeFile (staticRoot / "hello.txt") "hello-etag"
    IO.FS.writeFile outsideFile "top-secret"
    let link ← IO.Process.output { cmd := "ln", args := #["-s", outsideFile.toString, (staticRoot / "escape.txt").toString] }
    ensure (link.exitCode == 0) s!"failed to create escaping symlink: {link.stderr}"
    let logLines ← Std.Mutex.new (#[] : Array String)
    let logCapture := Loggers.Runtime.AppenderSpec.custom "capture" fun _ => pure {
      append := fun event => logLines.atomically (modify (·.push (Loggers.Format.json event)))
    }
    let telemetry ← Telemetry.createWithAppenders #[logCapture]
    let app : App := {
      store
      presence := ← Std.Mutex.new (0, {})
      passwordWorkers := ← Std.Semaphore.new 4
      oauthWorkers := ← Std.Semaphore.new 8
      avatarWorkers := ← Std.Semaphore.new 8
      oauth := some svc
      avatarCache := some avatarCache
      avatarFetcher := some mockAvatarFetch
      staticDir := some staticRoot
      uploads := BlobStore.localFs (tmpBase / "uploads")
      origin := some "https://lean.softshell.ai"
      telemetry := some telemetry
    }
    let server ← (Std.Http.Server.serve (.v4 { addr := .ofParts 127 0 0 1, port := 0 }) app Http.config).block
    let some addr := server.localAddr | throw (IO.userError "localAddr")
    let port := match addr with | .v4 v => v.port | .v6 v => v.port
    let http ← HttpLean.Transport.create { client := { timeoutMs := 5000, redirects := .disabled } }
    try
      verifyLinkRoute http s!"http://127.0.0.1:{port}" store carolSession next reassigned revokeStatus
      let .ok token ← svc.getFreshAccessToken store carol.id | throw (IO.userError "decrypt replacement grant")
      ensure (token == "at-sub-reassigned-1") "replacement grant belongs to the signed-in account"
      expectError (← loginAs store next svc carolFixture)
        (ApiError.forbidden "Sign in to your existing account to replace its Google identity")
      let .ok loginResp ← http.send { url := s!"http://127.0.0.1:{port}/login/" }
        | throw (IO.userError "GET /login/")
      let loginHtml := (String.fromUTF8? loginResp.body).getD ""
      let loginCsp := (loginResp.headers.get? "content-security-policy").getD ""
      let ctHeaders := loginResp.headers.filter (fun (k, _) => k.toLower == "content-type")
      ensure (loginResp.status == 200 && ctHeaders.size == 1 &&
          ctHeaders[0]!.2 == "text/html; charset=utf-8" &&
          loginHtml.contains "/auth/google/start" &&
          loginHtml.contains "Continue with Google" && !loginHtml.contains "onerror" &&
          loginCsp.contains "default-src 'none'")
        "/login/ rendered cleanly via lean-web with strict CSP and zero inline onerror"

      -- Static file ETag + 304 Not Modified + symlink escape rejection
      let .ok st1 ← http.send { url := s!"http://127.0.0.1:{port}/static/hello.txt" }
        | throw (IO.userError "GET /static/hello.txt")
      let some etag := st1.headers.get? "etag" | throw (IO.userError "missing ETag header")
      ensure (st1.status == 200 && (String.fromUTF8? st1.body) == some "hello-etag")
        "static file served with ETag"
      let .ok st304 ← http.send {
        url := s!"http://127.0.0.1:{port}/static/hello.txt"
        headers := #[("if-none-match", etag)]
      } | throw (IO.userError "GET /static/hello.txt If-None-Match")
      ensure (st304.status == 304 && st304.body.isEmpty) "matching If-None-Match returns 304"
      let .ok stEsc ← http.send { url := s!"http://127.0.0.1:{port}/static/escape.txt" }
        | throw (IO.userError "GET /static/escape.txt")
      ensure (stEsc.status == 404) "escaping symlink rejected with 404"

      let .ok startResp ← http.send { url := s!"http://127.0.0.1:{port}/auth/google/start" }
        | throw (IO.userError "GET /auth/google/start")
      ensure (startResp.status == 302) "/auth/google/start returns 302"
      let some loc := startResp.headers.get? "location" | throw (IO.userError "Location header")
      ensure (loc.startsWith "https://accounts.google.com/o/oauth2/v2/auth?" && loc.contains "code_challenge_method=S256")
        "redirect to Google with PKCE S256"
      let some setCookie := startResp.headers.get? "set-cookie" | throw (IO.userError "Set-Cookie lip_oauth")
      ensure (setCookie.startsWith "lip_oauth=" && setCookie.contains "HttpOnly" && setCookie.contains "Secure" && setCookie.contains "SameSite=Lax")
        "lip_oauth cookie attributes"
      let cookiePair := (setCookie.splitOn ";").headD ""
      let some stHttp := queryParamOfUrl loc "state" | throw (IO.userError "http state")
      let some nHttp := queryParamOfUrl loc "nonce" | throw (IO.userError "http nonce")
      let dave : LoginFixture := {
        subject := "sub-dave", email := "dave@softshell.ai", name := "Dave", nonce := nHttp
        picture? := some "https://lh3.googleusercontent.com/a/dave-v1"
      }
      next.atomically (set dave)

      let .ok cbResp ← http.send {
        url := s!"http://127.0.0.1:{port}/auth/google/callback?code=http-code&state={stHttp}"
        headers := #[("cookie", cookiePair)]
      } | throw (IO.userError "GET /auth/google/callback")
      ensure (cbResp.status == 303 && cbResp.headers.get? "location" == some "/")
        "/auth/google/callback redirects 303 to /"
      let sessionHeader := cbResp.headers.find? fun (k, v) => k.toLower == "set-cookie" && v.startsWith "sessionid="
      let some (_, sessCookie) := sessionHeader | throw (IO.userError "sessionid cookie set")
      ensure (sessCookie.contains "HttpOnly" && sessCookie.contains "Secure") "sessionid is HttpOnly + Secure"
      let sessPair := (sessCookie.splitOn ";").headD ""

      let .ok statusResp ← http.send {
        url := s!"http://127.0.0.1:{port}/json/oauth/status"
        headers := #[("cookie", sessPair)]
      } | throw (IO.userError "GET /json/oauth/status")
      let statusBody := (String.fromUTF8? statusResp.body).getD ""
      ensure (statusResp.status == 200 && statusBody.contains "dave@softshell.ai" && statusBody.contains "\"google_enabled\":true")
        "/json/oauth/status returns Dave's linked identity"

      -- Bootstrap exposes oauth_status, has_password=false, and same-origin avatar path (never raw external URL)
      let .ok bootResp ← http.send {
        url := s!"http://127.0.0.1:{port}/json/bootstrap"
        headers := #[("cookie", sessPair)]
      } | throw (IO.userError "GET /json/bootstrap")
      let bootBody := (String.fromUTF8? bootResp.body).getD ""
      ensure (bootResp.status == 200 && bootBody.contains "\"has_password\":false" &&
          bootBody.contains "\"oauth_status\"" && bootBody.contains "/avatar/4?v=" &&
          !bootBody.contains "lh3.googleusercontent.com")
        "/json/bootstrap includes oauth_status, has_password, and same-origin avatar URL"

      -- Unauthenticated avatar fetch rejected
      let .ok unauthAv ← http.send { url := s!"http://127.0.0.1:{port}/avatar/4" }
        | throw (IO.userError "unauth GET /avatar/4")
      ensure (unauthAv.status == 401) "unauthenticated /avatar/4 rejected"

      -- Authenticated avatar fetch proxies image bytes and caches across repeated requests
      let .ok av1 ← http.send {
        url := s!"http://127.0.0.1:{port}/avatar/4"
        headers := #[("cookie", sessPair)]
      } | throw (IO.userError "GET /avatar/4 (1)")
      ensure (av1.status == 200 && av1.headers.get? "content-type" == some "image/png" && av1.body == samplePng)
        "/avatar/4 proxied Google avatar PNG bytes"
      let .ok av2 ← http.send {
        url := s!"http://127.0.0.1:{port}/avatar/4"
        headers := #[("cookie", sessPair)]
      } | throw (IO.userError "GET /avatar/4 (2)")
      ensure (av2.status == 200 && av2.body == samplePng && (← avatarFetches.atomically get) == 1)
        "/avatar/4 served from cache on second request"

      -- Upstream fetch error gracefully falls back to lean-web SVG (no broken image)
      let .ok avFallback ← http.send {
        url := s!"http://127.0.0.1:{port}/avatar/1"
        headers := #[("cookie", sessPair)]
      } | throw (IO.userError "GET /avatar/1 fallback")
      let svgText := (String.fromUTF8? avFallback.body).getD ""
      ensure (avFallback.status == 200 && (avFallback.headers.get? "content-type" |>.getD "").startsWith "image/svg+xml" &&
          svgText.contains "http://www.w3.org/2000/svg" && svgText.contains ">AL</text>")
        "/avatar/1 falls back to lean-web rendered SVG when upstream fetch fails"

      -- Unit-verify bounded LRU eviction, singleflight coalescing, Horspool multipart parser, and BlobStore
      let smallLru ← AvatarCache.create 2 3600
      let sfCount ← Std.Mutex.new (0 : Nat)
      let gate ← IO.Promise.new
      let slowFetch : Std.Async.Async (Except String (String × ByteArray)) := do
        sfCount.atomically (modify (· + 1))
        let _ ← Std.Async.await gate.result?
        return .ok ("image/png", samplePng)
      let t1 ← IO.asTask (smallLru.getOrFetch "u1" 100 slowFetch).block .dedicated
      let t2 ← IO.asTask (smallLru.getOrFetch "u1" 100 slowFetch).block .dedicated
      IO.sleep 30
      gate.resolve ()
      let r1 ← IO.ofExcept t1.get
      let r2 ← IO.ofExcept t2.get
      ensure (r1.isOk && r2.isOk && (← sfCount.atomically get) == 1)
        "singleflight coalesced concurrent avatar fetches to 1 upstream call"
      let _ ← (smallLru.getOrFetch "u2" 100 (pure (.ok ("image/png", samplePng)))).block
      -- Touch u1 so u2 becomes LRU
      let _ ← (smallLru.getOrFetch "u1" 101 (pure (.error "should hit cache"))).block
      let _ ← (smallLru.getOrFetch "u3" 102 (pure (.ok ("image/png", samplePng)))).block
      ensure ((← smallLru.size) == 2) "bounded LRU kept size at maxEntries"
      let u1Hit ← (smallLru.getOrFetch "u1" 103 (pure (.error "evicted"))).block
      ensure u1Hit.isOk "LRU kept recently accessed entry u1 and evicted u2"

      -- Horspool multipart boundary extraction
      let mpBody := ("--bndry\r\nContent-Disposition: form-data; name=\"file\"; filename=\"note.txt\"\r\n\r\nhello-mp\r\n--bndry--\r\n").toUTF8
      let some parsedFile := Files.findFile mpBody "bndry" | throw (IO.userError "multipart parse failed")
      ensure (parsedFile.name == "note.txt" && parsedFile.bytes == "hello-mp".toUTF8)
        "Horspool multipart parser extracted file cleanly"

      -- BlobStore localFs atomic write + traversal rejection
      let localBlobs := BlobStore.localFs (tmpBase / "blobs")
      localBlobs.put "item1.txt" "text/plain" "blob-data".toUTF8
      ensure ((← localBlobs.get "item1.txt") == some "blob-data".toUTF8) "BlobStore.localFs roundtrip"
      ensure ((← localBlobs.get "../secret.txt").isNone) "BlobStore.localFs rejects traversal key"
      localBlobs.delete "item1.txt"
      ensure ((← localBlobs.get "item1.txt").isNone) "BlobStore.localFs delete"

      -- Observability: W3C traceparent correlation into structured JSONL logs (never logging query params)
      let testTraceId := "4bf92f3577b34da6a3ce929d0e0e4736"
      let .ok healthResp ← http.send {
        url := s!"http://127.0.0.1:{port}/healthz?token=super-secret-query"
        headers := #[("traceparent", s!"00-{testTraceId}-00f067aa0ba902b7-01")]
      } | throw (IO.userError "GET /healthz with traceparent")
      ensure (healthResp.status == 200) "GET /healthz returned 200"
      let capturedLogs ← logLines.atomically get
      ensure (capturedLogs.any fun line =>
        line.contains "\"logger\":\"lip.http\"" &&
        line.contains s!"\"trace_id\":\"{testTraceId}\"" &&
        line.contains "\"route\":\"/healthz\"" &&
        line.contains "\"status\":200")
        "structured JSONL log correlated W3C trace_id on /healthz"
      ensure (!(capturedLogs.any (·.contains "super-secret-query")))
        "structured JSONL logs never leak query string secrets"

      checkUnauthenticatedMetrics addr "Host: 127.0.0.1\r\n"
      checkUnauthenticatedMetrics addr ""
      let .ok memberMetrics ← http.send {
        url := s!"http://127.0.0.1:{port}/metrics"
        headers := #[("cookie", sessPair)]
      } | throw (IO.userError "member GET /metrics")
      ensure (memberMetrics.status == 403) "ordinary members cannot read metrics"
      let .ok metricsResp ← http.send {
        url := s!"http://127.0.0.1:{port}/metrics"
        headers := #[("cookie", s!"sessionid={sess.token}"), ("x-forwarded-for", "203.0.113.5")]
      } | throw (IO.userError "administrator GET /metrics")
      let metricsBody := (String.fromUTF8? metricsResp.body).getD ""
      ensure (metricsResp.status == 200 &&
          metricsResp.headers.get? "content-type" == some "text/plain; version=0.0.4; charset=utf-8" &&
          metricsBody.contains "lip_http_requests_total" &&
          metricsBody.contains "lip_http_request_duration_seconds_bucket" &&
          metricsBody.contains "db_pool_connections_used" &&
          metricsBody.contains "db_pool_connections_idle" &&
          metricsBody.contains "db_pool_pending_requests" &&
          metricsBody.contains "lip_avatar_cache_entries")
        "GET /metrics exposed Prometheus HTTP, DB pool, and avatar cache metrics"

      ensure (Telemetry.routeLabel ["json", "messages", "999", "reactions"] == "/json/messages/:id/reactions" &&
          Telemetry.routeLabel ["wp-admin", "secret"] == "/_other")
        "routeLabel normalizes dynamic IDs and collapses unknown paths"
    finally
      http.close
      server.shutdownAndWait.block
      telemetry.close
      let _ ← (IO.FS.removeDirAll tmpBase).toBaseIO
  finally
    store.close
    jwksProv.close

  -- 7. Reload from PostgreSQL and verify all users, identities, and revoked grant persisted
  let reloaded ← Store.open databaseUrl {}
  try
    let state ← reloaded.read
    ensure (state.users.size == 4) "all 4 OAuth/local users persisted in PostgreSQL"
    ensure (state.externalIdentities.size == 4) "all 4 external identities persisted in PostgreSQL"
    ensure ((state.userByExternalIdentity? cfg.issuer "sub-dave").any fun u =>
      u.email == "dave@softshell.ai" && u.avatarUrl == some "https://lh3.googleusercontent.com/a/dave-v1")
      "Dave's external identity and Google picture URL survived restart"
    ensure (state.oauthGrant? "google" 1 |>.isNone) "revoked grant remained deleted"
  finally
    reloaded.close

def main (args : List String) : IO Unit := do
  let databaseUrl ← Lip.Test.parseDatabaseUrl args
  verifyServiceFlows databaseUrl
  IO.println "Lip OAuth PostgreSQL integration tests passed"
