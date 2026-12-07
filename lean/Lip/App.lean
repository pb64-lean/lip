import Lip.Files
import Lip.Realm
import Lip.Web
import Std.Sync.Semaphore

namespace Lip
open Lean Std.Async System

structure App where
  store : Store
  presence : Users.Presence
  passwordWorkers : Std.Semaphore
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

private def cookie (secure : Bool) (key value : String) (age : Nat) (httpOnly : Bool) : String :=
  s!"{key}={value}; Path=/; Max-Age={age}; SameSite=Lax" ++
    (if httpOnly then "; HttpOnly" else "") ++ (if secure then "; Secure" else "")

private def signInPage (state : ChatState) (csrf : String) (message : String := "") (status : Nat := 200) :
    Http.Reply :=
  let realm := Web.htmlEscape state.realmName
  let error := if message.isEmpty then "" else "<p role=alert class=err>" ++ Web.htmlEscape message ++ "</p>"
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
    ".brand{display:flex;align-items:center;gap:.75rem;margin-bottom:1.25rem}",
    ".brand img{width:36px;height:36px;border-radius:8px}",
    "h1{margin:0;font-size:1.35rem;font-weight:800;letter-spacing:-.01em}",
    ".err{margin:0 0 1rem;padding:.65rem .8rem;border-radius:8px;background:hsl(4deg 70% 50% / 14%);color:hsl(4deg 68% 48%);font-size:.92rem}",
    "form{display:grid;gap:1rem}",
    "label{display:grid;gap:.35rem;font-size:.88rem;font-weight:700}",
    "input{font:inherit;padding:.65rem .75rem;border:1px solid light-dark(rgb(0 0 0 / 20%),rgb(255 255 255 / 20%));",
    "border-radius:8px;background:transparent;color:inherit}",
    "input:focus{outline:2px solid hsl(15deg 76% 53%);outline-offset:1px}",
    "button{font:inherit;font-weight:700;padding:.72rem 1rem;border:0;border-radius:8px;cursor:pointer;",
    "background:hsl(15deg 76% 46%);color:#fff}",
    "button:hover{background:hsl(15deg 76% 40%)}",
    "</style>",
    "<main><div class=brand><img src=\"/static/images/nyc-lean/apple.png\" alt=\"\" onerror=\"this.style.display='none'\">",
    "<h1>Sign in to ", realm, "</h1></div>", error, "<form action=/login/ method=post>",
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
  if incoming.method == "GET" then
    let csrf ← randomToken 16
    let reply := signInPage state csrf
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
    | .error error => signInPage state csrf error.msg error.status
    | .ok _ => signInPage state csrf "Invalid email or password" 401
  match ← Auth.createSession app.store user with
  | .error error => return Http.failure error
  | .ok session =>
    let reply := Http.redirect "/" 303
    return { reply with headers := reply.headers ++ #[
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
  if browser && incoming.method == "GET" && path == ["bootstrap"] then
    let regReq : Request := { path := ["register"], method := "POST", client := "website", browser := true }
    let data ← Realm.register app.store app.presence (app.baseUrl incoming) regReq user
    let csrf := (session.map (·.csrf)).getD ""
    return Http.api (data.map fun stateData => ok [
      ("csrf_token", toJson csrf),
      ("realm_name", toJson state.realmName),
      ("state_data", stateData)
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

private def avatarSvg (user : User) : Http.Reply :=
  let bg := avatarPalette[user.id % avatarPalette.size]!
  let initials := Web.htmlEscape (avatarInitials user.fullName)
  let svg :=
    s!"<svg xmlns=\"http://www.w3.org/2000/svg\" viewBox=\"0 0 64 64\">" ++
    s!"<rect width=\"64\" height=\"64\" rx=\"14\" fill=\"{bg}\"/>" ++
    s!"<text x=\"50%\" y=\"52%\" dominant-baseline=\"middle\" text-anchor=\"middle\" " ++
    s!"fill=\"#f7eee0\" font-family=\"Lato,system-ui,sans-serif\" font-weight=\"700\" font-size=\"26\">{initials}</text></svg>"
  {
    contentType := "image/svg+xml; charset=utf-8"
    body := svg.toUTF8
    headers := #[("cache-control", "private, max-age=3600")]
  }

private def dispatch (app : App) (req : Http.Incoming) : ContextAsync Http.Reply := do
  match req.method, req.path with
  | "GET", ["healthz"] => return Http.json (Json.mkObj [("status", toJson "ok")])
  | "GET", ["favicon.ico"] => return Http.redirect "/static/favicon.svg" 302
  | "GET", [] | "GET", ["desktop_home"] => home app req
  | _, ["login"] | _, ["accounts", "login"] => login app req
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
    if let some dir := app.staticDir then
      if ← (dir / "images" / "default-avatar.png").pathExists then
        let reply := Http.redirect "/static/images/default-avatar.png"
        return { reply with headers := reply.headers.push ("cache-control", "private, max-age=3600") }
    return avatarSvg user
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
    catch _ =>
      pure (Http.failure { status := 500, code := "INTERNAL_ERROR", msg := "Internal server error" })
    Http.respond reply

end App
end Lip
