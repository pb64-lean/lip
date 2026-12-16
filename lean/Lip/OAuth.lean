import Lip.Auth
import LipProto.Wire
import LeanAuth.OAuth.Http
import Std.Data.HashMap
import Std.Sync.Mutex

namespace Lip

open Lean System LeanAuth.OAuth

private structure StoredTokenPayload where
  accessToken : String
  tokenType : String := "Bearer"
  refreshToken? : Option String := none
  scope? : Option String := none
  deriving Inhabited, ToJson, FromJson

private def grantAad (provider issuer subject : String) (userId : Nat) : ByteArray :=
  s!"{provider}|{issuer}|{subject}|{userId}".toUTF8

private def parseScopeList (scope? : Option String) : Array String :=
  match scope? with
  | none => #[]
  | some s => ((s.splitOn " ").filter (!·.isEmpty)).toArray

private def mapOAuthError : OAuthError → ApiError
  | .accessDenied => ApiError.unauthorized "Google sign-in was cancelled"
  | .expiredTransaction => ApiError.badRequest "Sign-in request expired; please try again"
  | .invalidState => ApiError.forbidden "Invalid sign-in state; please try again"
  | .hostedDomainMismatch => ApiError.forbidden "Your Google Workspace domain is not permitted"
  | .invalidIdToken _ | .nonceMismatch | .azpMismatch =>
      ApiError.unauthorized "Could not verify Google identity token"
  | .providerError | .invalidResponse | .transportError | .unavailable =>
      { status := 502, code := "OAUTH_UPSTREAM_ERROR", msg := "Google sign-in failed; please try again" }
  | .invalidConfig | .cipherError =>
      { status := 500, code := "OAUTH_CONFIG_ERROR", msg := "OAuth sign-in is misconfigured" }

structure OAuthService where
  providerName : String := "google"
  client : OAuthClient
  refreshManager : RefreshManager
  policy : Auth.OAuthProvisionPolicy := {}
  tokenKey? : Option ByteArray := none
  private pending : Std.Mutex (Std.HashMap String (AuthTransaction × Option String))
  close : IO Unit := pure ()

namespace OAuthService

private def maxPendingTransactions : Nat := 4096

def create (client : OAuthClient) (policy : Auth.OAuthProvisionPolicy := {})
    (tokenKey? : Option ByteArray := none) (providerName : String := "google")
    (close : IO Unit := pure ()) : IO OAuthService := do
  return {
    providerName
    client
    refreshManager := ← RefreshManager.create
    policy
    tokenKey?
    pending := ← Std.Mutex.new {}
    close
  }

def createManaged (config : ProviderConfig) (policy : Auth.OAuthProvisionPolicy := {})
    (tokenKey? : Option ByteArray := none) (httpConfig : LeanAuth.OAuth.Http.HttpConfig := {})
    (providerName : String := "google") : IO OAuthService := do
  let managed ← LeanAuth.OAuth.Http.create config httpConfig
  create managed.client policy tokenKey? providerName managed.close

/-- Initiate an OAuth 2.0 Authorization Code + PKCE flow. Returns `(cookieTxId, authorizeUrl)`. -/
def start (svc : OAuthService) (returnTo? : Option String := none)
    (extraScopes : Array String := #[]) (loginHint? : Option String := none)
    (linkSession? : Option String := none) :
    IO (Except ApiError (String × String)) := do
  match ← svc.client.startAuthorization 600 extraScopes returnTo? loginHint? with
  | .error err => return .error (mapOAuthError err)
  | .ok (tx, url) =>
    let txId ← randomToken 32
    let now ← svc.client.nowSeconds
    let stored ← svc.pending.atomically do
      let map ← get
      let mut pruned := map
      for (k, v) in map.toArray do
        if now ≥ v.1.expiresAt then pruned := pruned.erase k
      if pruned.size ≥ maxPendingTransactions then
        set pruned
        return false
      set (pruned.insert txId (tx, linkSession?))
      return true
    unless stored do
      return .error { status := 429, code := "RATE_LIMIT_HIT", msg := "Too many pending sign-ins; please try again" }
    return .ok (txId, url)

private def encryptGrant (svc : OAuthService) (key : ByteArray) (userId : Nat)
    (issuer subject : String) (tokens : TokenSet) : IO (Except ApiError OAuthGrant) := do
  let payload : StoredTokenPayload := {
    accessToken := tokens.accessToken
    tokenType := tokens.tokenType
    refreshToken? := tokens.refreshToken?
    scope? := tokens.scope?
  }
  let aad := grantAad svc.providerName issuer subject userId
  match ← TokenCipher.encrypt key aad (toJson payload).compress with
  | .error _ => return .error { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Could not encrypt OAuth grant" }
  | .ok envelope =>
    return .ok {
      provider := svc.providerName, issuer, subject, userId, scopes := parseScopeList tokens.scope?
      encryptedToken := envelope, expiresAt := tokens.expiresAt?, updatedAt := ← unixSeconds
    }

-- The user ID is authenticated by the cipher. This lookup only prepares the
-- envelope. The write transaction resolves and authorizes the account again.
private def prepareGrant (svc : OAuthService) (store : Store) (claims : OidcClaims)
    (tokens : TokenSet) : IO (Except ApiError (Option OAuthGrant)) := do
  let some key := svc.tokenKey? | return .ok none
  let userId ← store.withReadIO fun db => do
    if let some identity ← Db.getExternalIdentity db claims.issuer claims.subject then
      return identity.userId
    if let some email := claims.email? then
      if let some user ← Db.getUserByEmail db email then return user.id
    return (← Db.getRealm db).nextUserId
  return (← svc.encryptGrant key userId claims.issuer claims.subject tokens).map some

inductive Completion where
  | signedIn (user : User) (returnTo : String)
  | linked

/-- Consume the single-use pending transaction `txId`, complete the OAuth code exchange
and OIDC ID-token verification, provision/link the Lip user, and optionally persist
encrypted OAuth tokens for in-app use. -/
def complete (svc : OAuthService) (store : Store) (txId : String) (params : CallbackParams)
    (sessionToken? : Option String := none) : IO (Except ApiError Completion) := do
  if txId.isEmpty then
    return .error (ApiError.badRequest "Missing sign-in session cookie; please try again")
  let tx? ← svc.pending.atomically do
    let map ← get
    match map[txId]? with
    | some tx =>
      set (map.erase txId)
      return some tx
    | none => return none
  let some (tx, linkSession?) := tx? | return .error (ApiError.badRequest "Sign-in session expired or already used; please try again")
  if let some token := linkSession? then
    unless sessionToken?.any (Auth.equal token) do
      return .error (ApiError.forbidden "Google linking requires the original signed-in session")
  match ← svc.client.completeAuthorization tx params with
  | .error err => return .error (mapOAuthError err)
  | .ok (tokens, claims) =>
    let grant? ← match ← svc.prepareGrant store claims tokens with
      | .error err => return .error err
      | .ok grant? => pure grant?
    match ← Auth.findOrProvisionOAuthUser store svc.providerName claims svc.policy linkSession? grant? with
    | .error err => return .error err
    | .ok user =>
      if linkSession?.isSome then return .ok .linked
      return .ok (.signedIn user tx.returnTo)

private def decryptGrant (svc : OAuthService) (grant : OAuthGrant) :
    Except ApiError StoredTokenPayload := do
  let some key := svc.tokenKey?
    | throw { status := 500, code := "OAUTH_VAULT_ERROR", msg := "OAuth token vault is not configured" }
  let aad := grantAad grant.provider grant.issuer grant.subject grant.userId
  let .ok raw := TokenCipher.decrypt key aad grant.encryptedToken
    | throw { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Stored OAuth grant could not be decrypted" }
  let .ok payload := Json.parse raw >>= fromJson? (α := StoredTokenPayload)
    | throw { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Stored OAuth grant is malformed" }
  return payload

/-- Retrieve a valid OAuth access token for `userId`, transparently refreshing (coalesced
per user) and re-encrypting the stored grant if it is expiring within 60 seconds. -/
def getFreshAccessToken (svc : OAuthService) (store : Store) (userId : Nat) :
    IO (Except ApiError String) := do
  let some grant ← store.withReadIO (Db.getOAuthGrant · svc.providerName userId)
    | return .error (ApiError.notFound "No connected OAuth grant for user")
  let payload ← match svc.decryptGrant grant with
    | .error err => return .error err
    | .ok p => pure p
  let now ← svc.client.nowSeconds
  let stillFresh := match grant.expiresAt with
    | some exp => now + 60 < exp
    | none => true
  if stillFresh && !payload.accessToken.isEmpty then
    return .ok payload.accessToken
  let some rt := payload.refreshToken?
    | return .error (ApiError.unauthorized "OAuth access token expired and no refresh token is stored")
  -- Coalesce the write as well as the exchange. Only callers holding this
  -- exact grant may share its refreshed token.
  let refresh : IO (Except OAuthError TokenSet) := do
    let refreshed ← match ← svc.client.refreshToken rt with
      | .error err => return .error err
      | .ok tokens => pure tokens
    let merged : TokenSet := {
      refreshed with
      scope? := refreshed.scope?.or payload.scope?
      refreshToken? := refreshed.refreshToken?.or (some rt)
    }
    let some key := svc.tokenKey? | return .error .unavailable
    let .ok next ← svc.encryptGrant key userId grant.issuer grant.subject merged | return .error .unavailable
    if let .error _ ← Auth.saveRefreshedOAuthGrant store grant next then
      return .error .unavailable
    return .ok merged
  match ← svc.refreshManager.coalesce grant.encryptedToken refresh with
  | .error err => return .error (mapOAuthError err)
  | .ok refreshed => return .ok refreshed.accessToken

/-- Revoke and remove any stored OAuth grant for `userId`. -/
def revokeUserGrant (svc : OAuthService) (store : Store) (userId : Nat) :
    IO (Except ApiError Unit) := do
  let some grant ← store.withReadIO (Db.getOAuthGrant · svc.providerName userId) | return .ok ()
  let payload ← match svc.decryptGrant grant with
    | .error err => return .error err
    | .ok p => pure p
  let (token, hint) := match payload.refreshToken? with
    | some rt => (rt, "refresh_token")
    | none => (payload.accessToken, "access_token")
  if token.isEmpty then
    return .error { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Stored OAuth grant is malformed" }
  match ← svc.client.revokeToken token (some hint) with
  | .error _ =>
    return .error { status := 502, code := "OAUTH_UPSTREAM_ERROR", msg := "Google did not confirm revocation. Please retry." }
  | .ok () => Auth.deleteRevokedOAuthGrant store grant

/-- Safe non-secret JSON summary of a user's linked external identities and granted OAuth scopes. -/
def statusJsonFrom (identities : Array ExternalIdentity) (grants : Array OAuthGrant)
    (oauthEnabled : Bool) : Json :=
  let wire : LipProto.Wire.OAuthStatusWire := {
    google_enabled := oauthEnabled
    identities := identities.map fun ext =>
      { provider := ext.provider, issuer := ext.issuer, email := ext.email, linked_at := ext.linkedAt }
    grants := grants.map fun g =>
      { provider := g.provider, scopes := g.scopes, expires_at := g.expiresAt, updated_at := g.updatedAt }
  }
  toJson wire

def statusJson (state : ChatState) (userId : Nat) (oauthEnabled : Bool) : Json :=
  statusJsonFrom (state.externalIdentitiesForUser userId) (state.oauthGrantsForUser userId) oauthEnabled

def statusJsonForUser (store : Store) (userId : Nat) (oauthEnabled : Bool) : IO Json :=
  store.withReadIO fun db => do
    let identities ← Db.listUserExternalIdentities db userId
    let grants ← Db.listUserOAuthGrants db userId
    return statusJsonFrom identities grants oauthEnabled

structure GoogleStartupOptions where
  clientId? : Option String := none
  oauthJsonPath? : Option FilePath := none
  redirectUri? : Option String := none
  signupOpen : Bool := true
  linkByVerifiedEmail : Bool := true
  allowedDomains : Array String := #[]
  hostedDomain? : Option String := none
  scopes : Array String := #["openid", "email", "profile"]
  offlineAccess : Bool := false

private def readOptionalSecretFile (filePath? : Option String) : IO (Option String) := do
  match filePath? with
  | none => return none
  | some path =>
    let trimmed := path.trimAscii.toString
    if trimmed.isEmpty then return none
    let contents ← IO.FS.readFile (FilePath.mk trimmed)
    let value := contents.trimAscii.toString
    return if value.isEmpty then none else some value

private def loadTokenKey : IO (Option ByteArray) := do
  let raw? ← match ← IO.getEnv "LIP_OAUTH_TOKEN_KEY_FILE" with
    | some path => readOptionalSecretFile (some path)
    | none =>
      match ← IO.getEnv "LIP_OAUTH_TOKEN_KEY" with
      | some v =>
        let trimmed := v.trimAscii.toString
        pure (if trimmed.isEmpty then none else some trimmed)
      | none => pure none
  match raw? with
  | none => return none
  | some raw =>
    match TokenCipher.parseKey raw with
    | .ok bytes => return some bytes
    | .error _ => throw (IO.userError "LIP_OAUTH_TOKEN_KEY must be a 32-byte hex (64 chars) or base64url (43 chars) key")

/-- Load Google OAuth configuration from CLI options and environment variables/secret files.
Returns `none` when no Google OAuth credentials are configured. -/
def loadGoogle? (opts : GoogleStartupOptions) (origin? : Option String) (port : Nat) :
    IO (Option OAuthService) := do
  let defaultOrigin := origin?.getD s!"http://localhost:{port}"
  let redirectUri := (opts.redirectUri?.or (← IO.getEnv "LIP_GOOGLE_REDIRECT_URI")).getD
    (defaultOrigin ++ "/auth/google/callback")
  let jsonPath? := opts.oauthJsonPath?.or ((← IO.getEnv "LIP_GOOGLE_OAUTH_JSON").map FilePath.mk)
  let clientId? := opts.clientId?.or (← IO.getEnv "LIP_GOOGLE_CLIENT_ID")
  let accessType? := if opts.offlineAccess then some "offline" else none
  let prompt? := some "select_account"
  let config? : Option ProviderConfig ← match jsonPath? with
    | some path =>
      let text ← IO.FS.readFile path
      match ProviderConfig.parseGoogleClientJson text redirectUri opts.scopes
          opts.hostedDomain? accessType? prompt? true with
      | .ok cfg => pure (some cfg)
      | .error err => throw (IO.userError s!"Invalid Google OAuth JSON ({path}): {err}")
    | none =>
      match clientId? with
      | none => pure none
      | some clientId =>
        let secret? ← match ← IO.getEnv "LIP_GOOGLE_CLIENT_SECRET_FILE" with
          | some filePath => readOptionalSecretFile (some filePath)
          | none =>
            match ← IO.getEnv "LIP_GOOGLE_CLIENT_SECRET" with
            | some v =>
              let trimmed := v.trimAscii.toString
              pure (if trimmed.isEmpty then none else some trimmed)
            | none => pure none
        let some clientSecret := secret?
          | throw (IO.userError "LIP_GOOGLE_CLIENT_SECRET or LIP_GOOGLE_CLIENT_SECRET_FILE must be set when Google OAuth is enabled")
        let cfg := ProviderConfig.google clientId.trimAscii.toString clientSecret redirectUri
          opts.scopes opts.hostedDomain? accessType? prompt? true
        match cfg.validate with
        | .ok () => pure (some cfg)
        | .error err => throw (IO.userError s!"Invalid Google OAuth configuration: {err}")
  let some config := config? | return none
  let tokenKey? ← loadTokenKey
  let policy : Auth.OAuthProvisionPolicy := {
    allowSignup := opts.signupOpen
    linkByVerifiedEmail := opts.linkByVerifiedEmail
    allowedDomains := opts.allowedDomains
  }
  let svc ← createManaged config policy tokenKey?
  return some svc

end OAuthService
end Lip
