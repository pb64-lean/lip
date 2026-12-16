import Lip.BlobStore
import Lip.Files
import Lip.Markdown
import Lip.OAuth
import Lip.Realm
import Lip.Telemetry
import Lip.WebDefaults
import LipProto.Avatar
import HttpLean.Transport
import LeanAuth.WebAuth
import Html.Model
import Render.Page
import Render.Serialize
import Std.Sync.Semaphore

namespace Lip
open Lean Std.Async System

private structure AvatarEntry where
  fetchedAt : Nat
  lastAccess : Nat
  contentType : String
  bytes : ByteArray

private structure AvatarCacheState where
  entries : Std.HashMap String AvatarEntry := {}
  inFlight : Std.HashMap String (IO.Promise (Except String (String × ByteArray))) := {}
  tick : Nat := 0

/-- Bounded LRU avatar cache with TTL expiration and singleflight in-flight request coalescing. -/
structure AvatarCache where
  maxEntries : Nat := 256
  ttlSeconds : Nat := 3600
  private state : Std.Mutex AvatarCacheState

namespace AvatarCache

def create (maxEntries : Nat := 256) (ttlSeconds : Nat := 3600) : IO AvatarCache :=
  return { maxEntries := max 1 maxEntries, ttlSeconds, state := ← Std.Mutex.new {} }

private inductive LookupDecision
  | hit (ct : String) (bytes : ByteArray)
  | join (promise : IO.Promise (Except String (String × ByteArray)))
  | lead (promise : IO.Promise (Except String (String × ByteArray)))

private def evictOne (entries : Std.HashMap String AvatarEntry) (now ttl : Nat) :
    Std.HashMap String AvatarEntry := Id.run do
  let mut victim : Option (String × Nat × Bool) := none
  for (k, v) in entries.toArray do
    let expired := now >= v.fetchedAt + ttl
    match victim with
    | none => victim := some (k, v.lastAccess, expired)
    | some (_, bestTick, bestExp) =>
      if (expired && !bestExp) || (expired == bestExp && v.lastAccess < bestTick) then
        victim := some (k, v.lastAccess, expired)
  match victim with
  | some (k, _, _) => entries.erase k
  | none => entries

def getOrFetch (cache : AvatarCache) (url : String) (now : Nat)
    (fetch : Async (Except String (String × ByteArray))) :
    Async (Except String (String × ByteArray)) := do
  let decision ← cache.state.atomically do
    let st ← get
    let tick := st.tick + 1
    if let some entry := st.entries[url]? then
      if now < entry.fetchedAt + cache.ttlSeconds then
        let touched := { entry with lastAccess := tick }
        set { st with entries := st.entries.insert url touched, tick }
        return LookupDecision.hit entry.contentType entry.bytes
    if let some pending := st.inFlight[url]? then
      return LookupDecision.join pending
    let p ← IO.Promise.new
    set { st with inFlight := st.inFlight.insert url p, tick }
    return LookupDecision.lead p
  match decision with
  | .hit ct bytes => return .ok (ct, bytes)
  | .join p =>
    match ← await p.result? with
    | some res => return res
    | none => return .error "avatar fetch cancelled"
  | .lead p =>
    let outcome : Except String (String × ByteArray) ←
      try fetch catch _ => pure (.error "avatar fetch exception")
    cache.state.atomically do
      let st ← get
      let tick := st.tick + 1
      let inFlight := st.inFlight.erase url
      let entries := match outcome with
        | .ok (ct, bytes) =>
          let base := if !st.entries.contains url && st.entries.size >= cache.maxEntries then
              evictOne st.entries now cache.ttlSeconds
            else st.entries
          base.insert url { fetchedAt := now, lastAccess := tick, contentType := ct, bytes }
        | .error _ => st.entries
      set { st with entries, inFlight, tick }
    p.resolve outcome
    return outcome

def size (cache : AvatarCache) : IO Nat :=
  cache.state.atomically do return (← get).entries.size

end AvatarCache

abbrev AvatarFetcher := String → IO (Except String (String × ByteArray))

structure App where
  store : Store
  presence : Users.Presence
  passwordWorkers : Std.Semaphore
  oauthWorkers : Std.Semaphore
  avatarWorkers : Std.Semaphore
  oauth : Option OAuthService := none
  avatarCache : Option AvatarCache := none
  avatarFetcher : Option AvatarFetcher := none
  origin : Option String := none
  staticDir : Option FilePath := none
  assetsDir : Option FilePath := none
  wasmIndexHtml : Option String := none
  uploads : BlobStore := BlobStore.localFs "lip-uploads"
  telemetry : Option Telemetry := none

namespace App

private def baseUrl (app : App) (req : Http.Incoming) : String :=
  let host := (req.header "host").filter (fun host =>
    !host.isEmpty && host.toList.all (fun c => c.toNat < 128 && (c.isAlphanum || ".:-[]".contains c)))
  app.origin.getD ("http://" ++ host.getD "localhost")

private def browserSession (store : Store) (req : Http.Incoming) : IO (Option (User × Session)) := do
  let some token := req.cookie "sessionid" | return none
  let now ← unixSeconds
  store.withReadIO fun db => do
    let some session ← Db.getSessionByToken db token now | return none
    let some user := (← Db.getUserById db session.userId).filter (·.active) | return none
    return some (user, session)

private def credentials (store : Store) (req : Http.Incoming) :
    IO (Option (User × Option Session)) := do
  if let some authorization := req.header "authorization" then
    return (← Auth.basic store authorization).map (·, none)
  let some (user, session) ← browserSession store req | return none
  return some (user, some session)

private def cookie (secure : Bool) (key value : String) (age : Nat) (httpOnly : Bool)
    (path : String := "/") : String :=
  LeanAuth.Cookie.formatSetCookie key value {
    path, maxAge := some age, httpOnly, secure, sameSite := .lax
  }

-- Helpers for server-side typed HTML & SVG via `lean-web` (`Web.Html` + `Web.Render`).

private def hAttr (name value : String) : Web.Html.Attribute :=
  .text ⟨none, name⟩ (some value)

private def hBool (name : String) : Web.Html.Attribute :=
  .boolean ⟨none, name⟩ true

private def hEl (tag : String) (attrs : List Web.Html.Attribute := [])
    (children : List (Web.Html Empty) := []) : Web.Html Empty :=
  .element ⟨.html, tag⟩ attrs [] [] children

private def sEl (tag : String) (attrs : List Web.Html.Attribute := [])
    (children : List (Web.Html Empty) := []) : Web.Html Empty :=
  .element ⟨.svg, tag⟩ attrs [] [] children

private def loginCsp : String :=
  "default-src 'none'; style-src 'unsafe-inline'; img-src 'self'; " ++
  "form-action 'self'; base-uri 'self'; frame-ancestors 'none'"

private def loginCss : String := String.join [
  ":root{color-scheme:light dark}",
  "body{margin:0;min-height:100vh;display:grid;place-items:center;padding:1.5rem;box-sizing:border-box;",
  "background:light-dark(hsl(203deg 82% 17%),hsl(205deg 60% 12%));",
  "font:15px/1.45 Lato,system-ui,-apple-system,sans-serif;color:light-dark(#1d1c1d,#d1d2d3)}",
  "main{width:100%;max-width:24rem;background:light-dark(#fff,hsl(214deg 12% 14%));",
  "border-radius:12px;padding:2rem;box-sizing:border-box;box-shadow:0 16px 40px rgb(0 0 0 / 28%)}",
  ".brand{display:flex;flex-direction:column;align-items:flex-start;gap:.65rem;margin-bottom:1.35rem}",
  ".brand img{height:30px;width:auto;display:block}",
  "h1{margin:0;font-size:1.35rem;font-weight:800;letter-spacing:-.01em}",
  ".err{margin:0 0 1rem;padding:.65rem .8rem;border-radius:8px;background:hsl(4deg 70% 50% / 14%);color:hsl(4deg 68% 48%);font-size:.92rem}",
  ".google{display:flex;align-items:center;justify-content:center;gap:.65rem;padding:.72rem 1rem;",
  "border:1px solid light-dark(rgb(0 0 0 / 18%),rgb(255 255 255 / 22%));border-radius:8px;",
  "text-decoration:none;font-weight:700;color:inherit;background:light-dark(#fff,hsl(214deg 12% 18%))}",
  ".google:hover{background:light-dark(hsl(210deg 20% 96%),hsl(214deg 12% 22%))}",
  ".divider{display:flex;align-items:center;gap:.75rem;margin:1.15rem 0;font-size:.82rem;opacity:.7}",
  ".divider::before,.divider::after{content:\"\";flex:1;height:1px;background:currentColor;opacity:.25}",
  "form{display:grid;gap:1rem}",
  "label{display:grid;gap:.35rem;font-size:.88rem;font-weight:700}",
  "input{font:inherit;padding:.65rem .75rem;border:1px solid light-dark(rgb(0 0 0 / 20%),rgb(255 255 255 / 20%));",
  "border-radius:8px;background:transparent;color:inherit}",
  "input:focus{outline:2px solid hsl(15deg 76% 53%);outline-offset:1px}",
  "button{font:inherit;font-weight:700;padding:.72rem 1rem;border:0;border-radius:8px;cursor:pointer;",
  "background:hsl(15deg 76% 46%);color:#fff}",
  "button:hover{background:hsl(15deg 76% 40%)}"
]

private def googleButtonNodes : List (Web.Html Empty) :=
  let googleSvg := sEl "svg" [hAttr "viewBox" "0 0 18 18", hAttr "width" "18", hAttr "height" "18", hAttr "aria-hidden" "true"] [
    sEl "path" [hAttr "fill" "#4285F4", hAttr "d" "M17.64 9.2c0-.64-.06-1.25-.16-1.84H9v3.48h4.84a4.14 4.14 0 0 1-1.8 2.72v2.26h2.92c1.7-1.57 2.68-3.88 2.68-6.62z"],
    sEl "path" [hAttr "fill" "#34A853", hAttr "d" "M9 18c2.43 0 4.47-.8 5.96-2.18l-2.92-2.26c-.8.54-1.84.86-3.04.86-2.34 0-4.33-1.58-5.04-3.71H.96v2.33A9 9 0 0 0 9 18z"],
    sEl "path" [hAttr "fill" "#FBBC05", hAttr "d" "M3.96 10.71a5.41 5.41 0 0 1 0-3.42V4.96H.96a9 9 0 0 0 0 8.08l3-2.33z"],
    sEl "path" [hAttr "fill" "#EA4335", hAttr "d" "M9 3.58c1.32 0 2.51.45 3.44 1.35l2.58-2.59C13.46.89 11.43 0 9 0A9 9 0 0 0 .96 4.96l3 2.33C4.67 5.16 6.66 3.58 9 3.58z"]
  ]
  [
    hEl "a" [hAttr "class" "google", hAttr "href" "/auth/google/start"] [
      googleSvg,
      hEl "span" [] [.text "Continue with Google"]
    ],
    hEl "div" [hAttr "class" "divider"] [hEl "span" [] [.text "or sign in with email"]]
  ]

private def signInPage (realmName : String) (csrf : String) (message : String := "")
    (status : Nat := 200) (googleEnabled : Bool := false) : Http.Reply :=
  let errorNodes := if message.isEmpty then [] else
    [hEl "p" [hAttr "role" "alert", hAttr "class" "err"] [.text message]]
  let googleNodes := if googleEnabled then googleButtonNodes else []
  let mainNode := hEl "main" [] (
    [hEl "div" [hAttr "class" "brand"] [
      hEl "img" [hAttr "src" "/static/images/nyc-lean/logo.svg", hAttr "alt" ""],
      hEl "h1" [] [.text s!"Sign in to {realmName}"]
    ]] ++ errorNodes ++ googleNodes ++ [
      hEl "form" [hAttr "action" "/login/", hAttr "method" "post"] [
        hEl "input" [hAttr "type" "hidden", hAttr "name" "csrfmiddlewaretoken", hAttr "value" csrf],
        hEl "label" [] [
          .text "Email",
          hEl "input" [hAttr "name" "username", hAttr "type" "email", hAttr "autocomplete" "username", hBool "required"]
        ],
        hEl "label" [] [
          .text "Password",
          hEl "input" [hAttr "name" "password", hAttr "type" "password", hAttr "autocomplete" "current-password", hBool "required"]
        ],
        hEl "button" [hAttr "type" "submit"] [.text "Sign in"]
      ]
    ])
  let doc : Web.Render.Document := {
    title := s!"Sign in · {realmName}"
    metadata := [.viewport, .colorScheme .lightDark]
    head := [
      .link (.icon "/static/favicon.svg" (some "image/svg+xml")),
      .html (hEl "style" [] [.text loginCss])
    ]
    body := [.html mainNode]
  }
  let htmlStr := match Web.Render.Document.render doc with
    | .ok rendered => rendered
    | .error _ => "<!doctype html><meta charset=utf-8><title>Sign in</title><p>Sign in unavailable</p>"
  let reply := Http.html htmlStr status
  { reply with headers := #[("content-security-policy", loginCsp)] }

private def withBoundedWorker (sem : Std.Semaphore) (busyMsg : String)
    (action : IO (Except ApiError α)) : Async (Except ApiError α) := do
  unless ← sem.tryAcquire do
    return .error { status := 429, code := "RATE_LIMIT_HIT", msg := busyMsg }
  try
    let task ← IO.asTask action .dedicated
    Async.ofAsyncTask task
  finally
    sem.release

private def withPasswordWorker (app : App) (action : IO (Except ApiError α)) :
    Async (Except ApiError α) :=
  withBoundedWorker app.passwordWorkers "Too many concurrent sign-ins" action

private def withOAuthWorker (app : App) (action : IO (Except ApiError α)) :
    Async (Except ApiError α) :=
  withBoundedWorker app.oauthWorkers "Too many concurrent OAuth requests" action

private def passwordLogin (app : App) (req : Request) : Async (Except ApiError User) := do
  let email := (req.param "username").or (req.param "email") |>.getD ""
  let candidate ← app.store.withReadIO (Db.getUserByEmail · email)
  withPasswordWorker app do
    let some user ← Auth.verify candidate (req.string "password")
      | return .error (ApiError.unauthorized "Invalid email or password")
    return .ok user

private def login (app : App) (incoming : Http.Incoming) : ContextAsync Http.Reply := do
  let realm ← app.store.withReadIO Db.getRealm
  let secure := (app.baseUrl incoming).startsWith "https://"
  let googleEnabled := app.oauth.isSome
  if incoming.method == "GET" then
    let csrf ← randomToken 16
    let reply := signInPage realm.realmName csrf "" 200 googleEnabled
    return { reply with headers := reply.headers.push ("set-cookie", cookie secure "lip_login" csrf 600 true) }
  unless incoming.method == "POST" do return Http.failure { status := 405, msg := "Method not allowed" }
  let params ← Http.formParams incoming
  let .ok params := params | return Http.failure (match params with
    | .error error => error
    | .ok _ => ApiError.badRequest "Invalid form")
  let req : Request := { method := incoming.method, path := incoming.path, params, browser := true }
  let csrf := (incoming.cookie "lip_login").getD ""
  unless LeanAuth.Csrf.validateHexToken csrf (req.string "csrfmiddlewaretoken") 32 do
    return Http.failure { status := 403, code := "CSRF_FAILED", msg := "Invalid login form" }
  let auth ← passwordLogin app req
  let .ok user := auth | return match auth with
    | .error error => signInPage realm.realmName csrf error.msg error.status googleEnabled
    | .ok _ => signInPage realm.realmName csrf "Invalid email or password" 401 googleEnabled
  match ← Auth.createSession app.store user with
  | .error error => return Http.failure error
  | .ok session =>
    let reply := Http.redirect "/" 303
    return { reply with headers := reply.headers ++ #[
      ("set-cookie", cookie secure "sessionid" session.token (14 * 86400) true),
      ("set-cookie", cookie secure "lip_login" "" 0 true)
    ] }

private def queryParam (incoming : Http.Incoming) (key : String) : Option String :=
  (incoming.query.find? (·.1 == key)).map Prod.snd

private def oauthStart (app : App) (incoming : Http.Incoming) : ContextAsync Http.Reply := do
  let some svc := app.oauth | return Http.failure (ApiError.notFound "Google sign-in is not configured")
  let secure := (app.baseUrl incoming).startsWith "https://"
  let returnTo? := queryParam incoming "next"
  let extraScopes := match queryParam incoming "scope" with
    | some s => ((s.splitOn " ").filter (!·.isEmpty)).toArray
    | none => #[]
  let loginHint? := queryParam incoming "login_hint"
  match ← svc.start returnTo? extraScopes loginHint? with
  | .error error =>
    let realm ← app.store.withReadIO Db.getRealm
    let csrf ← randomToken 16
    let reply := signInPage realm.realmName csrf error.msg error.status true
    return { reply with headers := reply.headers.push ("set-cookie", cookie secure "lip_login" csrf 600 true) }
  | .ok (txId, url) =>
    let reply := Http.redirect url 302
    let oauthCookie := cookie secure "lip_oauth" txId 600 true "/auth/google"
    return { reply with headers := reply.headers.push ("set-cookie", oauthCookie) }

private def oauthCallback (app : App) (incoming : Http.Incoming) : ContextAsync Http.Reply := do
  let some svc := app.oauth | return Http.failure (ApiError.notFound "Google sign-in is not configured")
  let secure := (app.baseUrl incoming).startsWith "https://"
  let clearOAuth := ("set-cookie", cookie secure "lip_oauth" "" 0 true "/auth/google")
  let txId := (incoming.cookie "lip_oauth").getD ""
  let params : LeanAuth.OAuth.CallbackParams := {
    code? := queryParam incoming "code"
    state? := queryParam incoming "state"
    error? := queryParam incoming "error"
  }
  -- Run outbound TLS 1.3 code exchange / JWKS fetch on a bounded dedicated worker pool.
  let result ← withOAuthWorker app (svc.complete app.store txId params (incoming.cookie "sessionid"))
  match result with
  | .error error =>
    let realm ← app.store.withReadIO Db.getRealm
    let csrf ← randomToken 16
    let reply := signInPage realm.realmName csrf error.msg error.status true
    return { reply with headers := reply.headers ++ #[
      clearOAuth,
      ("set-cookie", cookie secure "lip_login" csrf 600 true)
    ] }
  | .ok .linked =>
    let reply := Http.redirect "/#settings" 303
    return { reply with headers := reply.headers.push clearOAuth }
  | .ok (.signedIn user returnTo) =>
    match ← Auth.createSession app.store user with
    | .error error =>
      let realm ← app.store.withReadIO Db.getRealm
      let csrf ← randomToken 16
      let reply := signInPage realm.realmName csrf error.msg error.status true
      return { reply with headers := reply.headers ++ #[
        clearOAuth,
        ("set-cookie", cookie secure "lip_login" csrf 600 true)
      ] }
    | .ok session =>
      let reply := Http.redirect returnTo 303
      return { reply with headers := reply.headers ++ #[
        clearOAuth,
        ("set-cookie", cookie secure "sessionid" session.token (14 * 86400) true),
        ("set-cookie", cookie secure "lip_login" "" 0 true)
      ] }

private def logout (app : App) (request : Http.Incoming) : ContextAsync Http.Reply := do
  unless request.method == "POST" do return Http.failure { status := 405, msg := "Method not allowed" }
  let wantsJson := request.header "accept" == some "application/json"
  let some (_, session) ← browserSession app.store request |
    return if wantsJson then Http.failure ApiError.unauthorized else Http.redirect "/login/" 303
  let params ← Http.formParams request
  let .ok params := params | return Http.failure (ApiError.badRequest "Invalid form")
  let supplied := (request.header "x-csrftoken").or ((params.find? (·.1 == "csrfmiddlewaretoken")).map Prod.snd)
  unless LeanAuth.Csrf.validateToken session.csrf supplied do
    return Http.failure { status := 403, code := "CSRF_FAILED", msg := "Invalid CSRF token" }
  let result ← app.store.withTx fun db => do
    Db.deleteSession db session.token
    return .ok ()
  if let .error error := result then return Http.failure error
  let reply := if wantsJson then Http.json (ok []) else Http.redirect "/login/" 303
  let cleared := cookie ((app.baseUrl request).startsWith "https://") "sessionid" "" 0 true
  return { reply with headers := reply.headers.push ("set-cookie", cleared) }

private def wasmCsp : String :=
  "default-src 'self'; script-src 'self' blob: 'wasm-unsafe-eval'; worker-src 'self' blob:; " ++
  "style-src 'self' 'unsafe-inline'; img-src 'self' blob: data:; media-src 'self' blob:; " ++
  "font-src 'self'; connect-src 'self' blob:; base-uri 'self'; frame-ancestors 'none'"

private def home (app : App) (incoming : Http.Incoming) : ContextAsync Http.Reply := do
  let some _ ← browserSession app.store incoming | return Http.redirect "/login/"
  let some indexHtml := app.wasmIndexHtml
    | return Http.html "<!doctype html><meta charset=utf-8><title>Lip</title><p>Lip is running. The web client has not been configured.</p>" 503
  let reply := Http.html indexHtml
  return { reply with headers := #[("content-security-policy", wasmCsp), ("cache-control", "no-store")] }

private def apiRoutes (app : App) (incoming : Http.Incoming) (path : List String) (browser : Bool) :
    ContextAsync Http.Reply := do
  if incoming.method == "GET" && path == ["server_settings"] then
    let realm ← app.store.withReadIO Db.getRealm
    return Http.json (Realm.serverSettings realm (app.baseUrl incoming))
  if !browser && incoming.method == "POST" && path == ["fetch_api_key"] then
    let params ← Http.formParams incoming
    let .ok params := params | return Http.failure (ApiError.badRequest "Invalid credentials form")
    let auth ← passwordLogin app { method := "POST", path, params }
    return Http.api (auth.map fun user =>
      ok [("api_key", toJson user.apiKey), ("email", toJson user.email), ("user_id", toJson user.id)])
  let some (user, session) ← credentials app.store incoming |
    return Http.failure (ApiError.unauthorized "Authentication required")
  unless browser || session.isNone do return Http.failure (ApiError.unauthorized "HTTP Basic API credentials required")
  let safe := ["GET", "HEAD", "OPTIONS"].contains incoming.method
  if let some session := session then
    unless safe || LeanAuth.Csrf.validateToken session.csrf (incoming.header "x-csrftoken") do
      return Http.failure { status := 403, code := "CSRF_FAILED", msg := "Invalid CSRF token" }
  if browser && incoming.method == "GET" && path == ["oauth", "status"] then
    return Http.json (← OAuthService.statusJsonForUser app.store user.id app.oauth.isSome)
  if browser && incoming.method == "POST" && path == ["oauth", "google", "link"] then
    let some session := session | return Http.failure (ApiError.unauthorized "Browser session required")
    let some svc := app.oauth | return Http.failure (ApiError.notFound "Google OAuth is not configured")
    match ← svc.start (loginHint? := some user.email) (linkSession? := some session.token) with
    | .error err => return Http.failure err
    | .ok (txId, url) =>
      let reply := Http.json (ok [("authorize_url", toJson url)])
      let secure := (app.baseUrl incoming).startsWith "https://"
      let oauthCookie := cookie secure "lip_oauth" txId 600 true "/auth/google"
      return { reply with headers := reply.headers.push ("set-cookie", oauthCookie) }
  if browser && incoming.method == "POST" && path == ["oauth", "google", "revoke"] then
    let some svc := app.oauth | return Http.failure (ApiError.notFound "Google OAuth is not configured")
    let result ← withOAuthWorker app (svc.revokeUserGrant app.store user.id)
    return Http.api (result.map fun _ => ok [])
  if browser && incoming.method == "GET" && path == ["bootstrap"] then
    let regReq : Request := { path := ["register"], method := "POST", client := "website", browser := true }
    let data ← Realm.register app.store app.presence (app.baseUrl incoming) regReq user
    let oauthStatus ← OAuthService.statusJsonForUser app.store user.id app.oauth.isSome
    let csrf := (session.map (·.csrf)).getD ""
    return Http.api (data.map fun stateData =>
      let realmName := (jget stateData "realm_name" : Option String).getD "Lip"
      ok [
        ("csrf_token", toJson csrf),
        ("realm_name", toJson realmName),
        ("state_data", stateData),
        ("oauth_status", oauthStatus),
        ("has_password", toJson (!user.passwordHash.isEmpty))
      ])
  if incoming.method == "POST" && (path == ["user_uploads"] || path == ["upload_file"]) then
    return ← Files.upload incoming app.store app.uploads user
  if incoming.method == "GET" && path == ["attachments"] then
    return Http.json (← Files.attachmentList app.store user)
  if incoming.method == "DELETE" then
    if let ["attachments", rawId] := path then
      let some id := rawId.toNat? | return Http.failure (ApiError.notFound "Attachment not found")
      return Http.api (← Files.removeAttachment app.store app.uploads user id)
  let params ← Http.formParams incoming
  let .ok params := params | return Http.failure (match params with
    | .error error => error
    | .ok _ => ApiError.badRequest "Invalid request")
  let client := (incoming.header "x-zulip-client").getD (if browser then "website" else "API")
  let origin := app.baseUrl incoming
  let req : Request := { method := incoming.method, path, params, client, browser, origin := some origin }
  if browser && incoming.method == "POST" && path == ["fetch_api_key"] then
    let result ← withPasswordWorker app do
      let some current ← Auth.verify (some user) (req.string "password")
        | return .error (ApiError.badRequest "Password is incorrect")
      return .ok (ok [("api_key", toJson current.apiKey), ("email", toJson current.email)])
    return Http.api result
  if incoming.method == "PATCH" && path == ["settings"] &&
      ((req.param "new_password").isSome || (req.param "old_password").isSome) then
    return Http.api (← withPasswordWorker app (Auth.changePassword app.store user session
      (req.string "old_password") (req.string "new_password")))
  if path == ["users", "me", "api_key", "regenerate"] && session.isSome then
    return Http.failure (ApiError.unauthorized "HTTP Basic API credentials required")
  if let some reply ← Realm.dispatch req app.store app.presence origin user then
    return Http.api reply
  if let some reply ← Channels.dispatch req app.store user then return Http.api reply
  if let some reply ← Messages.dispatch req app.store user then return Http.api reply
  if let some reply ← Scheduled.dispatch req app.store user then return Http.api reply
  if let some reply ← Preferences.dispatch req app.store user then return Http.api reply
  if let some reply ← Users.dispatch req app.store app.presence WebDefaults.userSettings user then
    return Http.api reply
  return Http.failure (ApiError.notFound "Unknown endpoint")

private def avatarSvg (user : User) (cacheControl : String := "private, max-age=3600") : Http.Reply :=
  let bg := LipProto.Avatar.colorForUser user.id
  let initials := LipProto.Avatar.initials user.fullName
  let xmlnsAttr : Web.Html.Attribute :=
    .text ⟨some "http://www.w3.org/2000/xmlns/", "xmlns"⟩ (some "http://www.w3.org/2000/svg")
  let svgNode := sEl "svg" [xmlnsAttr, hAttr "viewBox" "0 0 64 64"] [
    sEl "rect" [hAttr "width" "64", hAttr "height" "64", hAttr "fill" bg],
    sEl "text" [
      hAttr "x" "50%", hAttr "y" "52%",
      hAttr "dominant-baseline" "middle", hAttr "text-anchor" "middle",
      hAttr "fill" "#f7eee0", hAttr "font-family" "Lato,system-ui,sans-serif",
      hAttr "font-weight" "700", hAttr "font-size" "26"
    ] [.text initials]
  ]
  let svg := match Web.Render.staticHtml svgNode with
    | .ok rendered => rendered
    | .error _ =>
      s!"<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 64 64\"><rect width=\"64\" height=\"64\" fill=\"{bg}\"/></svg>"
  {
    contentType := "image/svg+xml; charset=utf-8"
    body := svg.toUTF8
    headers := #[("cache-control", cacheControl)]
  }

/-- Restrict server-side avatar proxying strictly to HTTPS Google avatar CDN hosts on port 443. -/
def isAllowedAvatarUrl (url : String) : Bool :=
  if url.utf8ByteSize > 1024 then false
  else match HttpLean.Url.parseInitial url with
    | .error _ => false
    | .ok uri =>
      uri.scheme == .https && uri.explicitPort.isNone &&
      match uri.host with
      | .name name =>
        let host := (toString name).toLower
        host == "lh3.googleusercontent.com" ||
        host.endsWith ".googleusercontent.com" ||
        host.endsWith ".ggpht.com"
      | _ => false

def allowedAvatarContentType (raw : String) : Option String :=
  let media := ((raw.splitOn ";").headD "").trimAscii.toString.toLower
  if ["image/jpeg", "image/png", "image/webp", "image/gif", "image/avif"].contains media then
    some media
  else none

/-- Fetch an allowlisted HTTPS avatar image over TLS 1.3 without sending a Referer header. -/
def defaultAvatarFetcher (http : HttpLean.Client) : AvatarFetcher := fun url => do
  unless isAllowedAvatarUrl url do return .error "avatar host not allowed"
  try
    match ← http.send {
      url
      headers := #[("accept", "image/webp,image/png,image/jpeg,image/*;q=0.8")]
    } with
    | .error _ => return .error "avatar fetch failed"
    | .ok resp =>
      if resp.status != 200 || resp.body.isEmpty || resp.body.size > 524288 then
        return .error "invalid avatar response"
      let some ct := (resp.headers.get? "content-type").bind allowedAvatarContentType
        | return .error "unsupported avatar content-type"
      return .ok (ct, resp.body)
  catch _ => return .error "avatar fetch exception"

private def fetchAvatarBounded (app : App) (fetch : AvatarFetcher) (url : String) :
    Async (Except String (String × ByteArray)) := do
  unless ← app.avatarWorkers.tryAcquire do
    return .error "avatar worker pool saturated"
  try
    let task ← IO.asTask (fetch url) .dedicated
    match ← Async.ofAsyncTask task with
    | .ok (ct, bytes) =>
      match allowedAvatarContentType ct with
      | some validCt =>
        if !bytes.isEmpty && bytes.size ≤ 524288 then
          return .ok (validCt, bytes)
        else
          return .error "avatar size invalid"
      | none => return .error "unsupported avatar content-type"
    | .error err => return .error err
  finally
    app.avatarWorkers.release

private def serveAvatar (app : App) (user : User) : ContextAsync Http.Reply := do
  if let some url := user.avatarUrl then
    if isAllowedAvatarUrl url then
      if let some fetch := app.avatarFetcher then
        let now ← unixSeconds
        let fetched ← match app.avatarCache with
          | some cache => cache.getOrFetch url now (fetchAvatarBounded app fetch url)
          | none => fetchAvatarBounded app fetch url
        if let .ok (ct, bytes) := fetched then
          return {
            contentType := ct
            body := bytes
            headers := #[("cache-control", "private, max-age=3600")]
          }
      return avatarSvg user "private, max-age=60"
  return avatarSvg user

private def dispatch (app : App) (req : Http.Incoming) : ContextAsync Http.Reply := do
  match req.method, req.path with
  | "GET", ["healthz"] => return Http.json (Json.mkObj [("status", toJson "ok")])
  | "GET", ["metrics"] =>
    let some (user, _) ← credentials app.store req | return Http.failure ApiError.unauthorized
    unless user.isAdministrator do
      return Http.failure (ApiError.forbidden "Organization administrator access required")
    let some tel := app.telemetry
      | return Http.failure (ApiError.notFound "Metrics unavailable")
    let stats ← app.store.poolStats
    let cacheSize ← match app.avatarCache with
      | some cache => cache.size
      | none => pure 0
    let body ← tel.prometheusMetrics stats cacheSize
    return {
      status := 200
      contentType := "text/plain; version=0.0.4; charset=utf-8"
      body := body.toUTF8
      headers := #[("cache-control", "no-store")]
    }
  | "GET", ["favicon.ico"] => return Http.redirect "/static/favicon.svg" 302
  | "GET", [] | "GET", ["desktop_home"] => home app req
  | _, ["login"] | _, ["accounts", "login"] => login app req
  | "GET", ["auth", "google", "start"] => oauthStart app req
  | "GET", ["auth", "google", "callback"] => oauthCallback app req
  | _, ["logout"] | _, ["accounts", "logout"] => logout app req
  | "GET", "assets" :: pieces | "HEAD", "assets" :: pieces =>
    let some dir := app.assetsDir | return Http.failure (ApiError.notFound "Asset not found")
    let name := pieces.getLast?.getD ""
    let isManifest := name.endsWith ".manifest.json"
    let isHashed := !isManifest && !name.endsWith ".d.mts" && (name.splitOn ".").length >= 3
    let cache :=
      if isManifest then "no-store"
      else if isHashed then "public, max-age=31536000, immutable"
      else "no-cache"
    let reply ← Files.staticFile dir pieces cache (req.header "if-none-match")
    return if req.method == "HEAD" then { reply with body := ByteArray.empty } else reply
  | "GET", "static" :: pieces | "HEAD", "static" :: pieces =>
    let some dir := app.staticDir | return Http.failure (ApiError.notFound "Asset not found")
    let reply ← Files.staticFile dir pieces "public, max-age=3600" (req.header "if-none-match")
    return if req.method == "HEAD" then { reply with body := ByteArray.empty } else reply
  | "GET", ["avatar", id] =>
    let some (_, _) ← credentials app.store req | return Http.failure ApiError.unauthorized
    let some uid := id.toNat? | return Http.failure (ApiError.notFound "User not found")
    let some user ← app.store.withReadIO (Db.getUserById · uid)
      | return Http.failure (ApiError.notFound "User not found")
    return ← serveAvatar app user
  | "GET", ["user_uploads", "1", key] =>
    let some (user, _) ← credentials app.store req | return Http.failure ApiError.unauthorized
    return ← Files.download app.store app.uploads user key
  | _, "api" :: "v1" :: path => apiRoutes app req path false
  | _, "json" :: path => apiRoutes app req path true
  | _, _ => return Http.failure (ApiError.notFound "Unknown endpoint")

instance : Std.Http.Server.Handler App where
  ResponseBody := Std.Http.Body.Full
  onRequest app raw := do
    let startMs ← IO.monoMsNow
    let rawHeaders := raw.line.headers.toArray.map fun h => (toString h.1, toString h.2)
    let method := toString raw.line.method
    let parsed := Http.incoming raw
    let route := match parsed with
      | .ok req => Telemetry.routeLabel req.path
      | .error _ => "/_invalid"
    let (traceId, spanId) ← match app.telemetry with
      | some tel => tel.startTrace rawHeaders method route
      | none => pure ("", "")
    let reply ← try
      match parsed with
      | .ok req => dispatch app req
      | .error error => pure (Http.failure error)
    catch err =>
      match app.telemetry with
      | some tel => tel.logError "lip.http" s!"Unhandled request error on {method} {route}: {err}" traceId
      | none => IO.eprintln s!"Lip internal error: {err}"
      pure (Http.failure { status := 500, code := "INTERNAL_ERROR", msg := "Internal server error" })
    if let some tel := app.telemetry then
      let elapsedMs := (← IO.monoMsNow) - startMs
      tel.recordHttp method route reply.status elapsedMs traceId spanId
    Http.respond reply

end App
end Lip
