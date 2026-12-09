import Lip.Files
import Lip.OAuth
import Lip.Realm
import Lip.Web
import HttpLean.Transport
import Std.Sync.Semaphore

namespace Lip
open Lean Std.Async System

abbrev AvatarCache := Std.Mutex (Std.HashMap String (Nat × String × ByteArray))

abbrev AvatarFetcher := String → IO (Except String (String × ByteArray))

structure App where
  store : Store
  presence : Users.Presence
  passwordWorkers : Std.Semaphore
  oauth : Option OAuthService := none
  avatarCache : Option AvatarCache := none
  avatarFetcher : Option AvatarFetcher := none
  origin : Option String := none
  staticDir : Option FilePath := none
  assetsDir : Option FilePath := none
  homeTemplate : Option String := none
  wasmIndexHtml : Option String := none
  uploads : FilePath := "lip-uploads"

namespace App

private def baseUrl (app : App) (req : Http.Incoming) : String :=
  let host := (req.header "host").filter (fun host =>
    !host.isEmpty && host.toList.all (fun c => c.toNat < 128 && (c.isAlphanum || ".:-[]".contains c)))
  app.origin.getD ("http://" ++ host.getD "localhost")

private def browserSession (state : ChatState) (req : Http.Incoming) : IO (Option Session) := do
  let now ← unixSeconds
  return (req.cookie "sessionid").bind (state.session? · now)

private def credentials (state : ChatState) (req : Http.Incoming) :
    IO (Option (User × Option Session)) := do
  if let some authorization := req.header "authorization" then
    return (Auth.basic state authorization).map (·, none)
  let some session ← browserSession state req | return none
  return (state.user? session.userId).map (·, some session)

private def cookie (secure : Bool) (key value : String) (age : Nat) (httpOnly : Bool)
    (path : String := "/") : String :=
  s!"{key}={value}; Path={path}; Max-Age={age}; SameSite=Lax" ++
    (if httpOnly then "; HttpOnly" else "") ++ (if secure then "; Secure" else "")

private def googleButtonHtml : String :=
  "<a class=google href=\"/auth/google/start\">" ++
  "<svg viewBox=\"0 0 18 18\" width=\"18\" height=\"18\" aria-hidden=\"true\">" ++
  "<path fill=\"#4285F4\" d=\"M17.64 9.2c0-.64-.06-1.25-.16-1.84H9v3.48h4.84a4.14 4.14 0 0 1-1.8 2.72v2.26h2.92c1.7-1.57 2.68-3.88 2.68-6.62z\"/>" ++
  "<path fill=\"#34A853\" d=\"M9 18c2.43 0 4.47-.8 5.96-2.18l-2.92-2.26c-.8.54-1.84.86-3.04.86-2.34 0-4.33-1.58-5.04-3.71H.96v2.33A9 9 0 0 0 9 18z\"/>" ++
  "<path fill=\"#FBBC05\" d=\"M3.96 10.71a5.41 5.41 0 0 1 0-3.42V4.96H.96a9 9 0 0 0 0 8.08l3-2.33z\"/>" ++
  "<path fill=\"#EA4335\" d=\"M9 3.58c1.32 0 2.51.45 3.44 1.35l2.58-2.59C13.46.89 11.43 0 9 0A9 9 0 0 0 .96 4.96l3 2.33C4.67 5.16 6.66 3.58 9 3.58z\"/>" ++
  "</svg><span>Continue with Google</span></a>" ++
  "<div class=divider><span>or sign in with email</span></div>"

private def signInPage (state : ChatState) (csrf : String) (message : String := "")
    (status : Nat := 200) (googleEnabled : Bool := false) : Http.Reply :=
  let realm := Web.htmlEscape state.realmName
  let error := if message.isEmpty then "" else "<p role=alert class=err>" ++ Web.htmlEscape message ++ "</p>"
  let googleSection := if googleEnabled then googleButtonHtml else ""
  Http.html (String.join [
    "<!doctype html><html lang=en><meta charset=utf-8><meta name=viewport content=\"width=device-width, initial-scale=1\">",
    "<link rel=icon type=\"image/svg+xml\" href=\"/static/favicon.svg\">",
    "<title>Sign in · ", realm, "</title>",
    "<style>",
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
    "button:hover{background:hsl(15deg 76% 40%)}",
    "</style>",
    "<main><div class=brand><img src=\"/static/images/nyc-lean/logo.svg\" alt=\"\" onerror=\"this.style.display='none'\">",
    "<h1>Sign in to ", realm, "</h1></div>", error, googleSection, "<form action=/login/ method=post>",
    "<input type=hidden name=csrfmiddlewaretoken value=\"", csrf, "\">",
    "<label>Email<input name=username type=email autocomplete=username required></label>",
    "<label>Password<input name=password type=password autocomplete=current-password required></label>",
    "<button type=submit>Sign in</button></form></main></html>"
  ]) status

private def withPasswordWorker (app : App) (action : IO (Except ApiError α)) :
    Async (Except ApiError α) := do
  unless ← app.passwordWorkers.tryAcquire do
    return .error { status := 429, code := "RATE_LIMIT_HIT", msg := "Too many concurrent sign-ins" }
  try
    let task ← IO.asTask action .dedicated
    Async.ofAsyncTask task
  finally
    app.passwordWorkers.release

private def passwordLogin (app : App) (state : ChatState) (req : Request) :
    Async (Except ApiError User) := do
  let email := (req.param "username").or (req.param "email") |>.getD ""
  withPasswordWorker app do
    let some user ← Auth.verify (state.userByEmail? email) (req.string "password")
      | return .error (ApiError.unauthorized "Invalid email or password")
    return .ok user

private def login (app : App) (incoming : Http.Incoming) : ContextAsync Http.Reply := do
  let state ← app.store.read
  let secure := (app.baseUrl incoming).startsWith "https://"
  let googleEnabled := app.oauth.isSome
  if incoming.method == "GET" then
    let csrf ← randomToken 16
    let reply := signInPage state csrf "" 200 googleEnabled
    return { reply with headers := #[("set-cookie", cookie secure "lip_login" csrf 600 true)] }
  unless incoming.method == "POST" do return Http.failure { status := 405, msg := "Method not allowed" }
  let params ← Http.formParams incoming
  let .ok params := params | return Http.failure (match params with
    | .error error => error
    | .ok _ => ApiError.badRequest "Invalid form")
  let req : Request := { method := incoming.method, path := incoming.path, params, browser := true }
  let csrf := (incoming.cookie "lip_login").getD ""
  unless csrf.length == 32 && csrf.toList.all Char.isHexDigit && Auth.equal csrf (req.string "csrfmiddlewaretoken") do
    return Http.failure { status := 403, code := "CSRF_FAILED", msg := "Invalid login form" }
  let auth ← passwordLogin app state req
  let .ok user := auth | return match auth with
    | .error error => signInPage state csrf error.msg error.status googleEnabled
    | .ok _ => signInPage state csrf "Invalid email or password" 401 googleEnabled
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
    let state ← app.store.read
    let csrf ← randomToken 16
    let reply := signInPage state csrf error.msg error.status true
    return { reply with headers := #[("set-cookie", cookie secure "lip_login" csrf 600 true)] }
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
  -- Run outbound TLS 1.3 code exchange / JWKS fetch off the HTTP event loop thread.
  let task ← IO.asTask (svc.complete app.store txId params) .dedicated
  let result ← Async.ofAsyncTask task
  match result with
  | .error error =>
    let state ← app.store.read
    let csrf ← randomToken 16
    let reply := signInPage state csrf error.msg error.status true
    return { reply with headers := #[
      clearOAuth,
      ("set-cookie", cookie secure "lip_login" csrf 600 true)
    ] }
  | .ok (user, returnTo) =>
    match ← Auth.createSession app.store user with
    | .error error =>
      let state ← app.store.read
      let csrf ← randomToken 16
      let reply := signInPage state csrf error.msg error.status true
      return { reply with headers := #[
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
  let state ← app.store.read
  let some session ← browserSession state request | return Http.redirect "/login/" 303
  let params ← Http.formParams request
  let .ok params := params | return Http.failure (ApiError.badRequest "Invalid form")
  let supplied := (request.header "x-csrftoken").or ((params.find? (·.1 == "csrfmiddlewaretoken")).map Prod.snd)
  unless supplied.any (Auth.equal session.csrf) do
    return Http.failure { status := 403, code := "CSRF_FAILED", msg := "Invalid CSRF token" }
  let result ← app.store.modify fun state =>
    .ok ((), { state with sessions := state.sessions.filter (·.token != session.token) }, #[])
  if let .error error := result then return Http.failure error
  let reply := Http.redirect "/login/" 303
  let cleared := cookie ((app.baseUrl request).startsWith "https://") "sessionid" "" 0 true
  return { reply with headers := reply.headers.push ("set-cookie", cleared) }

private def wasmCsp : String :=
  "default-src 'self'; script-src 'self' blob: 'wasm-unsafe-eval'; worker-src 'self' blob:; " ++
  "style-src 'self' 'unsafe-inline'; img-src 'self' blob: data:; media-src 'self' blob:; " ++
  "font-src 'self'; connect-src 'self' blob:; base-uri 'self'; frame-ancestors 'none'"

private def home (app : App) (incoming : Http.Incoming) : ContextAsync Http.Reply := do
  let state ← app.store.read
  let some session ← browserSession state incoming | return Http.redirect "/login/"
  let some user := state.user? session.userId | return Http.redirect "/login/"
  if let some indexHtml := app.wasmIndexHtml then
    let reply := Http.html indexHtml
    return { reply with headers := #[("content-security-policy", wasmCsp), ("cache-control", "no-store")] }
  let some template := app.homeTemplate
    | return Http.html "<!doctype html><meta charset=utf-8><title>Lip</title><p>Lip is running. The web client has not been configured.</p>" 503
  let deferred := incoming.query.any (· == ("state_data", "deferred"))
  let registration : Request := { path := ["register"], method := "POST", client := "website", browser := true }
  let data ← if deferred then pure (Except.ok Json.null)
    else Realm.register app.store app.presence (app.baseUrl incoming) registration user
  match data with
  | .error error => return Http.failure error
  | .ok data =>
    match Web.home template data state.realmName (app.baseUrl incoming) session.csrf with
    | .ok page => return Http.html page
    | .error error => return Http.failure { status := 500, code := "INTERNAL_ERROR", msg := error }

private def apiRoutes (app : App) (incoming : Http.Incoming) (path : List String) (browser : Bool) :
    ContextAsync Http.Reply := do
  let state ← app.store.read
  if incoming.method == "GET" && path == ["server_settings"] then
    return Http.json (Realm.serverSettings state (app.baseUrl incoming))
  if !browser && incoming.method == "POST" && path == ["fetch_api_key"] then
    let params ← Http.formParams incoming
    let .ok params := params | return Http.failure (ApiError.badRequest "Invalid credentials form")
    let auth ← passwordLogin app state { method := "POST", path, params }
    return Http.api (auth.map fun user =>
      ok [("api_key", toJson user.apiKey), ("email", toJson user.email), ("user_id", toJson user.id)])
  let some (user, session) ← credentials state incoming |
    return Http.failure (ApiError.unauthorized "Authentication required")
  unless browser || session.isNone do return Http.failure (ApiError.unauthorized "HTTP Basic API credentials required")
  let safe := ["GET", "HEAD", "OPTIONS"].contains incoming.method
  if let some session := session then
    unless safe || (incoming.header "x-csrftoken").any (Auth.equal session.csrf) do
      return Http.failure { status := 403, code := "CSRF_FAILED", msg := "Invalid CSRF token" }
  if browser && incoming.method == "GET" && path == ["oauth", "status"] then
    return Http.json (OAuthService.statusJson state user.id app.oauth.isSome)
  if browser && incoming.method == "POST" && path == ["oauth", "google", "revoke"] then
    let some svc := app.oauth | return Http.failure (ApiError.notFound "Google OAuth is not configured")
    let task ← IO.asTask (svc.revokeUserGrant app.store user.id) .dedicated
    return Http.api ((← Async.ofAsyncTask task).map fun _ => ok [])
  if browser && incoming.method == "GET" && path == ["bootstrap"] then
    let regReq : Request := { path := ["register"], method := "POST", client := "website", browser := true }
    let data ← Realm.register app.store app.presence (app.baseUrl incoming) regReq user
    let csrf := (session.map (·.csrf)).getD ""
    return Http.api (data.map fun stateData => ok [
      ("csrf_token", toJson csrf),
      ("realm_name", toJson state.realmName),
      ("state_data", stateData),
      ("oauth_status", OAuthService.statusJson state user.id app.oauth.isSome),
      ("has_password", toJson (!user.passwordHash.isEmpty))
    ])
  if incoming.method == "POST" && (path == ["user_uploads"] || path == ["upload_file"]) then
    return ← Files.upload incoming app.store app.uploads user
  if incoming.method == "GET" && path == ["attachments"] then
    return Http.json (Files.attachmentList state user)
  if incoming.method == "DELETE" then
    if let ["attachments", rawId] := path then
      let some id := rawId.toNat? | return Http.failure (ApiError.notFound "Attachment not found")
      return Http.api (← Files.removeAttachment app.store app.uploads user id)
  let params ← Http.formParams incoming
  let .ok params := params | return Http.failure (match params with
    | .error error => error
    | .ok _ => ApiError.badRequest "Invalid request")
  let client := (incoming.header "x-zulip-client").getD (if browser then "website" else "API")
  let req : Request := { method := incoming.method, path, params, client, browser }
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
  if let some reply ← Realm.dispatch req app.store app.presence (app.baseUrl incoming) user then
    return Http.api reply
  if let some reply ← Channels.dispatch req app.store user then return Http.api reply
  if let some reply ← Messages.dispatch req app.store user then return Http.api reply
  if let some reply ← Scheduled.dispatch req app.store user then return Http.api reply
  if let some reply ← Preferences.dispatch req app.store user then return Http.api reply
  if let some reply ← Users.dispatch req app.store app.presence WebDefaults.userSettings user then
    return Http.api reply
  return Http.failure (ApiError.notFound "Unknown endpoint")

private def avatarPalette : Array String := #[
  "#0c5988", "#c74b1a", "#2b7a5b", "#6b4fa3", "#a65f1b", "#2a6f97", "#9b3b5a", "#3f7d20"
]

private def avatarInitials (name : String) : String :=
  let parts := (name.trimAscii.toString.splitOn " ").filter (!·.isEmpty)
  let chars := match parts with
    | a :: b :: _ => (a.toList.take 1) ++ (b.toList.take 1)
    | a :: _ => a.toList.take 2
    | [] => ['?']
  (String.ofList chars).toUpper

private def avatarSvg (user : User) (cacheControl : String := "private, max-age=3600") : Http.Reply :=
  let bg := avatarPalette[user.id % avatarPalette.size]!
  let initials := Web.htmlEscape (avatarInitials user.fullName)
  let svg :=
    s!"<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 64 64\">" ++
    s!"<rect width=\"64\" height=\"64\" fill=\"{bg}\"/>" ++
    s!"<text x=\"50%\" y=\"52%\" dominant-baseline=\"middle\" text-anchor=\"middle\" " ++
    s!"fill=\"#f7eee0\" font-family=\"Lato,system-ui,sans-serif\" font-weight=\"700\" font-size=\"26\">{initials}</text></svg>"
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

private def avatarCacheTtlSeconds : Nat := 3600

private def serveAvatar (app : App) (user : User) : ContextAsync Http.Reply := do
  if let some url := user.avatarUrl then
    if isAllowedAvatarUrl url then
      let now ← unixSeconds
      if let some cache := app.avatarCache then
        let hit? ← cache.atomically do
          let map ← get
          match map[url]? with
          | some (fetchedAt, ct, bytes) =>
            if now < fetchedAt + avatarCacheTtlSeconds then return some (ct, bytes)
            else return none
          | none => return none
        if let some (ct, bytes) := hit? then
          return {
            contentType := ct
            body := bytes
            headers := #[("cache-control", "private, max-age=3600")]
          }
      if let some fetch := app.avatarFetcher then
        let task ← IO.asTask (fetch url) .dedicated
        match ← Async.ofAsyncTask task with
        | .ok (ct, bytes) =>
          if let some validCt := allowedAvatarContentType ct then
            if !bytes.isEmpty && bytes.size ≤ 524288 then
              if let some cache := app.avatarCache then
                cache.atomically do
                  let map ← get
                  let pruned := if map.size ≥ 256 then ({} : Std.HashMap String (Nat × String × ByteArray)) else map
                  set (pruned.insert url (now, validCt, bytes))
              return {
                contentType := validCt
                body := bytes
                headers := #[("cache-control", "private, max-age=3600")]
              }
        | .error _ => pure ()
      return avatarSvg user "private, max-age=60"
  return avatarSvg user

private def dispatch (app : App) (req : Http.Incoming) : ContextAsync Http.Reply := do
  match req.method, req.path with
  | "GET", ["healthz"] => return Http.json (Json.mkObj [("status", toJson "ok")])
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
    let reply ← Files.staticFile dir pieces cache
    return if req.method == "HEAD" then { reply with body := ByteArray.empty } else reply
  | "GET", "static" :: pieces | "HEAD", "static" :: pieces =>
    let some dir := app.staticDir | return Http.failure (ApiError.notFound "Asset not found")
    let reply ← Files.staticFile dir pieces
    return if req.method == "HEAD" then { reply with body := ByteArray.empty } else reply
  | "GET", ["avatar", id] =>
    let state ← app.store.read
    let some (_, _) ← credentials state req | return Http.failure (ApiError.unauthorized)
    let some user := id.toNat?.bind state.user? | return Http.failure (ApiError.notFound "User not found")
    return ← serveAvatar app user
  | "GET", ["user_uploads", "1", key] =>
    let state ← app.store.read
    let some (user, _) ← credentials state req | return Http.failure (ApiError.unauthorized)
    return ← Files.download app.store app.uploads user key
  | _, "api" :: "v1" :: path => apiRoutes app req path false
  | _, "json" :: path => apiRoutes app req path true
  | _, _ => return Http.failure (ApiError.notFound "Unknown endpoint")

instance : Std.Http.Server.Handler App where
  ResponseBody := Std.Http.Body.Full
  onRequest app raw := do
    let reply ← try
      match Http.incoming raw with
      | .ok req => dispatch app req
      | .error error => pure (Http.failure error)
    catch err =>
      IO.eprintln s!"Lip internal error: {err}"
      pure (Http.failure { status := 500, code := "INTERNAL_ERROR", msg := "Internal server error" })
    Http.respond reply

end App
end Lip
