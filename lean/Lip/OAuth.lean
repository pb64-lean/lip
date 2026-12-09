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
  private pending : Std.Mutex (Std.HashMap String AuthTransaction)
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
    (extraScopes : Array String := #[]) (loginHint? : Option String := none) :
    IO (Except ApiError (String × String)) := do
  match ← svc.client.startAuthorization 600 extraScopes returnTo? loginHint? with
  | .error err => return .error (mapOAuthError err)
  | .ok (tx, url) =>
    let txId ← randomToken 32
    let now ← svc.client.nowSeconds
    let stored ← svc.pending.atomically do
      let map ← get
      let mut pruned : Std.HashMap String AuthTransaction := {}
      for (k, v) in map.toArray do
        if now < v.expiresAt then pruned := pruned.insert k v
      if pruned.size ≥ maxPendingTransactions then
        set pruned
        return false
      set (pruned.insert txId tx)
      return true
    unless stored do
      return .error { status := 429, code := "RATE_LIMIT_HIT", msg := "Too many pending sign-ins; please try again" }
    return .ok (txId, url)

private def persistTokens (svc : OAuthService) (store : Store) (userId : Nat)
    (issuer subject : String) (tokens : TokenSet) : IO Unit := do
  let some key := svc.tokenKey? | return
  let payload : StoredTokenPayload := {
    accessToken := tokens.accessToken
    tokenType := tokens.tokenType
    refreshToken? := tokens.refreshToken?
    scope? := tokens.scope?
  }
  let aad := grantAad svc.providerName issuer subject userId
  match ← TokenCipher.encrypt key aad (toJson payload).compress with
  | .error _ => pure ()
  | .ok envelope =>
    let scopes := parseScopeList tokens.scope?
    let _ ← Auth.saveOAuthGrant store svc.providerName issuer subject userId scopes envelope tokens.expiresAt?
    pure ()

/-- Consume the single-use pending transaction `txId`, complete the OAuth code exchange
and OIDC ID-token verification, provision/link the Lip user, and optionally persist
encrypted OAuth tokens for in-app use. -/
def complete (svc : OAuthService) (store : Store) (txId : String) (params : CallbackParams) :
    IO (Except ApiError (User × String)) := do
  if txId.isEmpty then
    return .error (ApiError.badRequest "Missing sign-in session cookie; please try again")
  let tx? ← svc.pending.atomically do
    let map ← get
    match map[txId]? with
    | some tx =>
      set (map.erase txId)
      return some tx
    | none => return none
  let some tx := tx? | return .error (ApiError.badRequest "Sign-in session expired or already used; please try again")
  match ← svc.client.completeAuthorization tx params with
  | .error err => return .error (mapOAuthError err)
  | .ok (tokens, claims) =>
    match ← Auth.findOrProvisionOAuthUser store svc.providerName claims svc.policy with
    | .error err => return .error err
    | .ok user =>
      persistTokens svc store user.id claims.issuer claims.subject tokens
      return .ok (user, tx.returnTo)

/-- Retrieve a valid OAuth access token for `userId`, transparently refreshing (coalesced
per user) and re-encrypting the stored grant if it is expiring within 60 seconds. -/
def getFreshAccessToken (svc : OAuthService) (store : Store) (userId : Nat) :
    IO (Except ApiError String) := do
  let some key := svc.tokenKey? | return .error (ApiError.badRequest "OAuth token vault is not configured")
  let some grant ← store.withReadIO (Db.getOAuthGrant · svc.providerName userId)
    | return .error (ApiError.notFound "No connected OAuth grant for user")
  let aad := grantAad grant.provider grant.issuer grant.subject userId
  let raw ← match TokenCipher.decrypt key aad grant.encryptedToken with
    | .error _ => return .error { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Stored OAuth grant could not be decrypted" }
    | .ok text => pure text
  let payload ← match Json.parse raw >>= fromJson? (α := StoredTokenPayload) with
    | .error _ => return .error { status := 500, code := "OAUTH_VAULT_ERROR", msg := "Stored OAuth grant is malformed" }
    | .ok p => pure p
  let now ← svc.client.nowSeconds
  let stillFresh := match grant.expiresAt with
    | some exp => now + 60 < exp
    | none => true
  if stillFresh && !payload.accessToken.isEmpty then
    return .ok payload.accessToken
  let some rt := payload.refreshToken?
    | return .error (ApiError.unauthorized "OAuth access token expired and no refresh token is stored")
  let grantKey := s!"{svc.providerName}:{userId}"
  match ← svc.refreshManager.coalesce grantKey (svc.client.refreshToken rt) with
  | .error err => return .error (mapOAuthError err)
  | .ok refreshed =>
    let merged : TokenSet := {
      refreshed with
      scope? := refreshed.scope?.or payload.scope?
      refreshToken? := refreshed.refreshToken?.or (some rt)
    }
    persistTokens svc store userId grant.issuer grant.subject merged
    return .ok merged.accessToken

/-- Revoke and remove any stored OAuth grant for `userId`. -/
def revokeUserGrant (svc : OAuthService) (store : Store) (userId : Nat) :
    IO (Except ApiError Unit) := do
  let grant? ← store.withReadIO (Db.getOAuthGrant · svc.providerName userId)
  if let (some key, some grant) := (svc.tokenKey?, grant?) then
    let aad := grantAad grant.provider grant.issuer grant.subject userId
    if let .ok raw := TokenCipher.decrypt key aad grant.encryptedToken then
      if let .ok (payload : StoredTokenPayload) := Json.parse raw >>= fromJson? then
        if let some rt := payload.refreshToken? then
          let _ ← svc.client.revokeToken rt (some "refresh_token")
        else if !payload.accessToken.isEmpty then
          let _ ← svc.client.revokeToken payload.accessToken (some "access_token")
  Auth.deleteOAuthGrant store svc.providerName userId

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
