import Lip.App
import HttpLean.Transport

namespace Lip.Server
open Lean Std.Async System

structure Options where
  command : String := "serve"
  host : String := "127.0.0.1"
  port : Nat := 8080
  databaseUrl : Option String := none
  uploads : FilePath := "lip-uploads"
  origin : Option String := none
  webRoot : Option FilePath := none
  realmName : String := "Lip"
  admin : Bool := false
  help : Bool := false
  positional : List String := []
  google : OAuthService.GoogleStartupOptions := {}

private def usage : String :=
  "Usage: lip serve [--host IPV4] [--port PORT] [--database-url URL]\n" ++
  "                 [--realm NAME] [--origin URL] [--web-root DIR] [--uploads DIR]\n" ++
  "                 [--google-client-id ID] [--google-oauth-json FILE]\n" ++
  "                 [--google-redirect-uri URL] [--google-signup open|existing]\n" ++
  "                 [--google-allowed-domain DOMAIN] [--google-hd DOMAIN]\n" ++
  "                 [--google-no-email-link] [--google-offline]\n" ++
  "       lip add-user [--database-url URL] [--realm NAME] [--admin] EMAIL FULL_NAME\n" ++
  "       lip api-key [--database-url URL] EMAIL\n" ++
  "Database connection reads --database-url, LIP_DATABASE_URL, or LIP_DATABASE_URL_FILE.\n" ++
  "Set LIP_PASSWORD for add-user. The first user is the organization owner.\n" ++
  "Google OAuth also reads LIP_GOOGLE_CLIENT_ID, LIP_GOOGLE_CLIENT_SECRET(_FILE),\n" ++
  "LIP_GOOGLE_OAUTH_JSON, and optional LIP_OAUTH_TOKEN_KEY(_FILE).\n"

def parseOptions (args : List String) : Except String Options :=
  match args with
  | head :: tail =>
    if ["serve", "add-user", "api-key"].contains head then go tail { command := head }
    else go args {}
  | [] => .ok {}
where
  go : List String → Options → Except String Options
    | [], opts => .ok opts
    | "--help" :: rest, opts => go rest { opts with help := true }
    | "--host" :: value :: rest, opts => go rest { opts with host := value }
    | "--port" :: value :: rest, opts => do
      let some port := value.toNat? | throw "Port must be an integer in 0..65535"
      unless port <= 65535 do throw "Port must be an integer in 0..65535"
      go rest { opts with port }
    | "--database-url" :: value :: rest, opts => go rest { opts with databaseUrl := some value }
    | "--uploads" :: value :: rest, opts => go rest { opts with uploads := FilePath.mk value }
    | "--origin" :: value :: rest, opts => go rest { opts with origin := some value }
    | "--web-root" :: value :: rest, opts => go rest { opts with webRoot := some (FilePath.mk value) }
    | "--realm" :: value :: rest, opts => go rest { opts with realmName := value }
    | "--google-client-id" :: value :: rest, opts =>
      go rest { opts with google := { opts.google with clientId? := some value } }
    | "--google-oauth-json" :: value :: rest, opts =>
      go rest { opts with google := { opts.google with oauthJsonPath? := some (FilePath.mk value) } }
    | "--google-redirect-uri" :: value :: rest, opts =>
      go rest { opts with google := { opts.google with redirectUri? := some value } }
    | "--google-signup" :: value :: rest, opts =>
      match value.toLower with
      | "open" => go rest { opts with google := { opts.google with signupOpen := true } }
      | "existing" => go rest { opts with google := { opts.google with signupOpen := false } }
      | _ => .error "--google-signup must be 'open' or 'existing'"
    | "--google-allowed-domain" :: value :: rest, opts =>
      go rest { opts with google := { opts.google with allowedDomains := opts.google.allowedDomains.push value } }
    | "--google-hd" :: value :: rest, opts =>
      go rest { opts with google := { opts.google with hostedDomain? := some value } }
    | "--google-no-email-link" :: rest, opts =>
      go rest { opts with google := { opts.google with linkByVerifiedEmail := false } }
    | "--google-offline" :: rest, opts =>
      go rest { opts with google := { opts.google with offlineAccess := true } }
    | "--admin" :: rest, opts => go rest { opts with admin := true }
    | value :: rest, opts =>
      if value.startsWith "-" then .error s!"Unknown option or missing argument: {value}"
      else go rest { opts with positional := opts.positional ++ [value] }

private def resolveDatabaseUrl (config : Options) : IO String := do
  if let some url := config.databaseUrl then
    let trimmed := url.trimAscii.toString
    if !trimmed.isEmpty then return trimmed
  if let some url ← IO.getEnv "LIP_DATABASE_URL" then
    let trimmed := url.trimAscii.toString
    if !trimmed.isEmpty then return trimmed
  if let some path ← IO.getEnv "LIP_DATABASE_URL_FILE" then
    let raw ← IO.FS.readFile (FilePath.mk path)
    let trimmed := raw.trimAscii.toString
    if !trimmed.isEmpty then return trimmed
  throw (IO.userError "PostgreSQL URL is required: pass --database-url or set LIP_DATABASE_URL / LIP_DATABASE_URL_FILE")

private def validateOrigin (source : String) : Bool :=
  let host := if source.startsWith "https://" then (source.drop 8).toString
    else if source.startsWith "http://" then (source.drop 7).toString else ""
  !host.isEmpty && host.toList.all (fun c => c.toNat < 128 && (c.isAlphanum || ".:-[]".contains c))

private structure WebConfig where
  staticDir : Option FilePath := none
  assetsDir : Option FilePath := none
  homeTemplate : Option String := none
  wasmIndexHtml : Option String := none

private def webFiles (config : Options) : IO WebConfig := do
  let some dir := config.webRoot | return {}
  let wasmRoot ← if ← (dir / "public" / "index.html").pathExists then pure (some (dir / "public"))
    else if ← (dir / "index.html").pathExists then pure (some dir)
    else pure none
  if let some root := wasmRoot then
    let assetsDir := root / "assets"
    unless (← assetsDir.isDir) do throw (IO.userError "The Wasm web root must contain an assets directory")
    let indexHtml ← IO.FS.readFile (root / "index.html")
    let staticDir ← if ← (root / "static").isDir then pure (some (root / "static"))
      else if ← (dir / "static").isDir then pure (some (dir / "static"))
      else pure none
    return { staticDir, assetsDir := some assetsDir, wasmIndexHtml := some indexHtml }
  let staticDir := dir / "static"
  unless (← staticDir.isDir) do throw (IO.userError "The web root must contain a static directory")
  let template ← IO.FS.readFile (dir / "home.html")
  match Web.home template Json.null config.realmName "http://localhost" "" with
  | .error error => throw (IO.userError error)
  | .ok _ => return { staticDir := some staticDir, homeTemplate := some template }

private def serve (config : Options) (store : Store) (host : Std.Net.IPv4Addr)
    (web : WebConfig) (oauth : Option OAuthService) : Async Unit := do
  let avatarCache ← Std.Mutex.new ({} : Std.HashMap String (Nat × String × ByteArray))
  let avatarHttp ← HttpLean.Transport.create {
    client := {
      maximumRequestBytes := 16384
      maximumResponseBytes := 524288
      maximumHeaderBytes := 16384
      maximumConnections := 4
      maximumIdleConnections := 2
      timeoutMs := 5000
      redirects := .disabled
    }
  }
  let app : App := {
    store
    staticDir := web.staticDir
    assetsDir := web.assetsDir
    homeTemplate := web.homeTemplate
    wasmIndexHtml := web.wasmIndexHtml
    oauth
    avatarCache := some avatarCache
    avatarFetcher := some (App.defaultAvatarFetcher avatarHttp)
    origin := config.origin
    uploads := config.uploads
    presence := ← Std.Mutex.new (0, {})
    passwordWorkers := ← Std.Semaphore.new 4
  }
  let server ← Std.Http.Server.serve (.v4 { addr := host, port := config.port.toUInt16 }) app Http.config
  try
    if let some address := server.localAddr then
      IO.println s!"Lip listening on http://{address}"
      if oauth.isSome then
        IO.println "Google OAuth sign-in enabled"
      (← IO.getStdout).flush
    repeat
      try Scheduled.runDue store catch error => IO.eprintln s!"Scheduled delivery failed: {error}"
      let sleep ← Selector.sleep (Std.Time.Millisecond.Offset.ofInt 1000)
      let stopped ← Selectable.one #[⟨server.waitShutdownSelector, fun _ => pure true⟩,
        ⟨sleep, fun _ => pure false⟩]
      if stopped then break
  catch error =>
    server.shutdownAndWait
    avatarHttp.close
    if let some svc := oauth then svc.close
    throw error
  avatarHttp.close
  if let some svc := oauth then svc.close

private def run (config : Options) : IO UInt32 := do
  if config.help then IO.print usage; return 0
  if config.origin.any (!validateOrigin ·) then
    throw (IO.userError "--origin must be an HTTP or HTTPS origin without a path")
  let realmName := config.realmName.trimAscii.toString
  if realmName.isEmpty || realmName.length > 100 then throw (IO.userError "Invalid organization name")
  match config.command, config.positional with
  | "serve", [] =>
    let some host := Std.Net.IPv4Addr.ofString config.host | throw (IO.userError "Invalid IPv4 listener address")
    let databaseUrl ← resolveDatabaseUrl config
    let web ← webFiles config
    let store ← Store.open databaseUrl { realmName }
    try
      let oauth ← OAuthService.loadGoogle? config.google config.origin config.port
      (serve config store host web oauth).block
      return 0
    finally
      store.close
  | "add-user", [email, fullName] =>
    let some password ← IO.getEnv "LIP_PASSWORD" | throw (IO.userError "Set LIP_PASSWORD to create a user")
    let databaseUrl ← resolveDatabaseUrl config
    let store ← Store.open databaseUrl { realmName }
    try
      let state ← store.read
      let role := if state.users.isEmpty then 100 else if config.admin then 200 else 400
      match ← Auth.addUser store none email fullName password role with
      | .error error => throw (IO.userError error.msg)
      | .ok user => IO.println s!"Created user {user.id} ({user.email})"; return 0
    finally
      store.close
  | "api-key", [email] =>
    let databaseUrl ← resolveDatabaseUrl config
    let store ← Store.open databaseUrl { realmName } (exclusiveLock := false) (seedIfEmpty := false)
    try
      let some user := (← store.read).userByEmail? email | throw (IO.userError "No such user")
      IO.println user.apiKey
      return 0
    finally
      store.close
  | _, _ => IO.eprint usage; return 2

def main (args : List String) : IO UInt32 := do
  match parseOptions args with
  | .error error => IO.eprintln error; return 2
  | .ok options =>
    try run options catch error => IO.eprintln error; return (1 : UInt32)

end Lip.Server
