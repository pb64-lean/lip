import Lip.App
import Lip.OAuth
import HaclStar.Hex
import HaclStar.Signature
import HttpLean.Transport
import Test.PgHelper

open Lip LeanAuth LeanAuth.OAuth
open Lean (Json toJson)

private def ensure (condition : Bool) (msg : String) : IO Unit := do
  unless condition do throw (IO.userError msg)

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
    (issuedAt : Nat := 1000) (expiresAt : Nat := 2000) : String := Id.run do
  let header := Json.mkObj [("alg", .str "Ed25519"), ("kid", .str "k1"), ("typ", .str "JWT")]
  let claims := Json.mkObj [
    ("iss", .str issuer), ("sub", .str sub), ("aud", .str clientId),
    ("iat", toJson issuedAt), ("exp", toJson expiresAt), ("nonce", .str nonce),
    ("email", .str email), ("email_verified", .bool emailVerified), ("name", .str name)
  ]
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

private def verifyServiceFlows (databaseUrl : String) : IO Unit := do
  let nowRef ← Std.Mutex.new (1000 : Nat)
  let nextSub ← Std.Mutex.new ("sub-alice", "alice@example.com", "Alice", true)
  let nextNonce ← Std.Mutex.new ""
  let revoked ← Std.Mutex.new false
  let cfg := mkConfig

  let transport : OAuthTransport := {
    postForm := fun url body => do
      let now ← nowRef.atomically get
      if url == cfg.tokenEndpoint then
        if body.contains "grant_type=authorization_code" then
          let (sub, email, name, verified) ← nextSub.atomically get
          let nonce ← nextNonce.atomically get
          let idt := signIdToken cfg.issuer cfg.clientId sub nonce email verified name now (now + 600)
          let resp := Json.mkObj [
            ("access_token", .str s!"at-{sub}-1"), ("token_type", .str "Bearer"),
            ("expires_in", toJson (300 : Nat)), ("refresh_token", .str s!"rt-{sub}"),
            ("scope", .str "openid email profile"), ("id_token", .str idt)
          ]
          return .ok (200, resp.compress)
        else if body.contains "grant_type=refresh_token" then
          let resp := Json.mkObj [
            ("access_token", .str "at-refreshed-2"), ("token_type", .str "Bearer"),
            ("expires_in", toJson (3600 : Nat))
          ]
          return .ok (200, resp.compress)
        else
          return .ok (400, "{}")
      else if some url == cfg.revocationEndpoint? then
        revoked.atomically (set true)
        return .ok (200, "")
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
    realmName := "NYC Lean Chat"
    channels := #[{ id := 1, name := "general", creatorId := 1 }]
    defaultChannelIds := #[1]
    nextChannelId := 2
  }
  try
    -- 1. First Google login provisions owner (role 100), subscribed to defaults, passwordless
    let .ok (tx1, url1) ← svc.start (some "/#narrow/channel/general") | throw (IO.userError "start 1")
    let some st1 := queryParamOfUrl url1 "state" | throw (IO.userError "state 1")
    let some n1 := queryParamOfUrl url1 "nonce" | throw (IO.userError "nonce 1")
    nextNonce.atomically (set n1)
    let .ok (alice, ret1) ← svc.complete store tx1 { code? := some "c1", state? := some st1 }
      | throw (IO.userError "complete 1 failed")
    ensure (alice.role == 100 && alice.email == "alice@example.com" && alice.fullName == "Alice" && alice.passwordHash.isEmpty)
      "first Google user is passwordless owner"
    ensure (ret1 == "/#narrow/channel/general") "returnTo preserved"
    ensure ((← store.read).subscription? alice.id 1 |>.isSome) "default channel subscribed"
    -- Passwordless account must reject password login
    ensure ((← Auth.verify (some alice) "password1234").isNone) "passwordless user rejects password"
    -- Session creation works cleanly for passwordless user
    let .ok sess ← Auth.createSession store alice | throw (IO.userError "createSession for OAuth user")
    ensure (!sess.token.isEmpty) "session created"
    -- Single-use replay must fail
    ensure (!(← svc.complete store tx1 { code? := some "c1", state? := some st1 }).isOk) "transaction replay rejected"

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
    -- Advance clock past expiry and verify automatic refresh
    nowRef.atomically (set 1500)
    let .ok tok2 ← svc.getFreshAccessToken store alice.id | throw (IO.userError "getFreshAccessToken refresh")
    ensure (tok2 == "at-refreshed-2") "expired access token refreshed"
    -- Status JSON exposes metadata without any tokens
    let statusStr := (OAuthService.statusJson (← store.read) alice.id true).compress
    ensure (statusStr.contains "alice@example.com" && !statusStr.contains "at-refreshed-2" && !statusStr.contains "rt-sub-alice")
      "statusJson hides tokens"
    let .ok () ← svc.revokeUserGrant store alice.id | throw (IO.userError "revokeUserGrant")
    ensure (← revoked.atomically get) "upstream revocation called"
    ensure ((← store.read).oauthGrant? "google" alice.id |>.isNone) "local grant deleted"

    -- 3. Second user becomes regular member (role 400); unverified email rejected; CSRF state mismatch rejected
    let .ok (tx2, url2) ← svc.start | throw (IO.userError "start 2")
    let some st2 := queryParamOfUrl url2 "state" | throw (IO.userError "state 2")
    let some n2 := queryParamOfUrl url2 "nonce" | throw (IO.userError "nonce 2")
    nextNonce.atomically (set n2)
    nextSub.atomically (set ("sub-unverified", "unv@example.com", "Unv", false))
    ensure (!(← svc.complete store tx2 { code? := some "c2", state? := some st2 }).isOk) "unverified email rejected"

    let .ok (tx3, url3) ← svc.start | throw (IO.userError "start 3")
    let some n3 := queryParamOfUrl url3 "nonce" | throw (IO.userError "nonce 3")
    nextNonce.atomically (set n3)
    ensure (!(← svc.complete store tx3 { code? := some "c3", state? := some "wrong-state" }).isOk) "CSRF state mismatch rejected"

    let .ok (tx4, url4) ← svc.start | throw (IO.userError "start 4")
    let some st4 := queryParamOfUrl url4 "state" | throw (IO.userError "state 4")
    let some n4 := queryParamOfUrl url4 "nonce" | throw (IO.userError "nonce 4")
    nextNonce.atomically (set n4)
    nextSub.atomically (set ("sub-bob", "bob@example.com", "Bob", true))
    let .ok (bob, _) ← svc.complete store tx4 { code? := some "c4", state? := some st4 }
      | throw (IO.userError "complete 4 failed")
    ensure (bob.role == 400 && bob.id != alice.id) "second Google user is member"

    -- 4. Existing local user auto-linked by verified Google email
    let .ok localUser ← Auth.addUser store none "carol@softshell.ai" "Carol Local" "carol-secret-pw"
      | throw (IO.userError "addUser carol")
    let .ok (tx5, url5) ← svc.start | throw (IO.userError "start 5")
    let some st5 := queryParamOfUrl url5 "state" | throw (IO.userError "state 5")
    let some n5 := queryParamOfUrl url5 "nonce" | throw (IO.userError "nonce 5")
    nextNonce.atomically (set n5)
    nextSub.atomically (set ("sub-carol", "carol@softshell.ai", "Carol Google", true))
    let .ok (carol, _) ← svc.complete store tx5 { code? := some "c5", state? := some st5 }
      | throw (IO.userError "complete 5 failed")
    ensure (carol.id == localUser.id) "existing local user auto-linked by verified email"
    -- Re-login with same (iss, sub) even after email changes resolves to same account
    let .ok (tx6, url6) ← svc.start | throw (IO.userError "start 6")
    let some st6 := queryParamOfUrl url6 "state" | throw (IO.userError "state 6")
    let some n6 := queryParamOfUrl url6 "nonce" | throw (IO.userError "nonce 6")
    nextNonce.atomically (set n6)
    nextSub.atomically (set ("sub-carol", "carol-new@softshell.ai", "Carol Google", true))
    let .ok (carolAgain, _) ← svc.complete store tx6 { code? := some "c6", state? := some st6 }
      | throw (IO.userError "complete 6 failed")
    ensure (carolAgain.id == localUser.id) "immutable (iss, sub) survives email change"

    -- 5. Domain allowlist & signup=existing policy enforcement
    let restrictedSvc ← OAuthService.create client {
      allowSignup := true, linkByVerifiedEmail := true, allowedDomains := #["softshell.ai"]
    }
    let .ok (tx7, url7) ← restrictedSvc.start | throw (IO.userError "start 7")
    let some st7 := queryParamOfUrl url7 "state" | throw (IO.userError "state 7")
    let some n7 := queryParamOfUrl url7 "nonce" | throw (IO.userError "nonce 7")
    nextNonce.atomically (set n7)
    nextSub.atomically (set ("sub-outsider", "outsider@gmail.com", "Outsider", true))
    ensure (!(← restrictedSvc.complete store tx7 { code? := some "c7", state? := some st7 }).isOk)
      "disallowed domain rejected"

    -- 6. Real HTTP route test via Lip.App + Std.Http.Server
    let app : App := {
      store
      presence := ← Std.Mutex.new (0, {})
      passwordWorkers := ← Std.Semaphore.new 4
      oauth := some svc
      origin := some "https://lean.softshell.ai"
    }
    let server ← (Std.Http.Server.serve (.v4 { addr := .ofParts 127 0 0 1, port := 0 }) app Http.config).block
    let some addr := server.localAddr | throw (IO.userError "localAddr")
    let port := match addr with | .v4 v => v.port | .v6 v => v.port
    let http ← HttpLean.Transport.create { client := { timeoutMs := 5000, redirects := .disabled } }
    try
      let .ok loginResp ← http.send { url := s!"http://127.0.0.1:{port}/login/" }
        | throw (IO.userError "GET /login/")
      let loginHtml := (String.fromUTF8? loginResp.body).getD ""
      ensure (loginResp.status == 200 && loginHtml.contains "/auth/google/start" && loginHtml.contains "Continue with Google")
        "/login/ shows Google sign-in button"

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
      nextNonce.atomically (set nHttp)
      nextSub.atomically (set ("sub-dave", "dave@softshell.ai", "Dave", true))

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
    finally
      http.close
      server.shutdownAndWait.block
  finally
    store.close
    jwksProv.close

  -- 7. Reload from PostgreSQL and verify all users, identities, and revoked grant persisted
  let reloaded ← Store.open databaseUrl {}
  try
    let state ← reloaded.read
    ensure (state.users.size == 4) "all 4 OAuth/local users persisted in PostgreSQL"
    ensure (state.externalIdentities.size == 4) "all 4 external identities persisted in PostgreSQL"
    ensure ((state.userByExternalIdentity? cfg.issuer "sub-dave").any (·.email == "dave@softshell.ai"))
      "Dave's external identity survived restart"
    ensure (state.oauthGrant? "google" 1 |>.isNone) "revoked grant remained deleted"
  finally
    reloaded.close

def main (args : List String) : IO Unit := do
  let databaseUrl ← Lip.Test.parseDatabaseUrl args
  verifyServiceFlows databaseUrl
  IO.println "Lip OAuth PostgreSQL integration tests passed"
