import Lip.App
import HttpLean.Transport

namespace Lip.Server
open Lean Std.Async System

structure S3Options where
  endpoint? : Option String := none
  bucket? : Option String := none
  region : String := "us-east-1"
  prefixStr : String := ""
  pathStyle : Bool := true

structure Options where
  command : String := "serve"
  host : String := "127.0.0.1"
  port : Nat := 8080
  databaseUrl : Option String := none
  uploads : FilePath := "lip-uploads"
  s3 : S3Options := {}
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
  "                 [--s3-endpoint HTTPS_ORIGIN --s3-bucket BUCKET [--s3-region REGION] [--s3-prefix PREFIX] [--s3-virtual-host]]\n" ++
  "                 [--google-client-id ID] [--google-oauth-json FILE]\n" ++
  "                 [--google-redirect-uri URL] [--google-signup open|existing]\n" ++
  "                 [--google-allowed-domain DOMAIN] [--google-hd DOMAIN]\n" ++
  "                 [--google-no-email-link] [--google-offline]\n" ++
  "       lip add-user [--database-url URL] [--realm NAME] [--admin] EMAIL FULL_NAME\n" ++
  "       lip api-key [--database-url URL] EMAIL\n" ++
  "Database connection reads --database-url, LIP_DATABASE_URL, or LIP_DATABASE_URL_FILE.\n" ++
  "Set LIP_PASSWORD for add-user. The first user is the organization owner.\n" ++
  "Optional S3 storage reads LIP_S3_ACCESS_KEY_ID and LIP_S3_SECRET_ACCESS_KEY(_FILE).\n" ++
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
    | "--s3-endpoint" :: value :: rest, opts =>
      go rest { opts with s3 := { opts.s3 with endpoint? := some value } }
    | "--s3-bucket" :: value :: rest, opts =>
      go rest { opts with s3 := { opts.s3 with bucket? := some value } }
    | "--s3-region" :: value :: rest, opts =>
      go rest { opts with s3 := { opts.s3 with region := value } }
    | "--s3-prefix" :: value :: rest, opts =>
      go rest { opts with s3 := { opts.s3 with prefixStr := value } }
    | "--s3-virtual-host" :: rest, opts =>
      go rest { opts with s3 := { opts.s3 with pathStyle := false } }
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

private def loadBlobStore (config : Options) : IO (BlobStore × IO Unit) := do
  let endpoint? := config.s3.endpoint?.or (← IO.getEnv "LIP_S3_ENDPOINT")
  let bucket? := config.s3.bucket?.or (← IO.getEnv "LIP_S3_BUCKET")
  match endpoint?, bucket? with
  | some endpoint, some bucket =>
    let region := (← IO.getEnv "LIP_S3_REGION").getD config.s3.region
    let some accessKeyId ← IO.getEnv "LIP_S3_ACCESS_KEY_ID"
      | throw (IO.userError "LIP_S3_ACCESS_KEY_ID is required when S3 storage is configured")
    let secretKey ← match ← IO.getEnv "LIP_S3_SECRET_ACCESS_KEY_FILE" with
      | some path => pure ((← IO.FS.readFile (FilePath.mk path)).trimAscii.toString)
      | none =>
        match ← IO.getEnv "LIP_S3_SECRET_ACCESS_KEY" with
        | some s => pure s.trimAscii.toString
        | none => throw (IO.userError "LIP_S3_SECRET_ACCESS_KEY or LIP_S3_SECRET_ACCESS_KEY_FILE is required for S3 storage")
    let cfg : BlobStore.S3Config := {
      endpoint := endpoint.trimAscii.toString
      bucket := bucket.trimAscii.toString
      region := region.trimAscii.toString
      accessKeyId := accessKeyId.trimAscii.toString
      secretAccessKey := secretKey
      keyPrefix := config.s3.prefixStr
      pathStyle := config.s3.pathStyle
    }
    let _ ← IO.ofExcept (cfg.authority.mapError IO.userError)
    let s3Http ← HttpLean.Transport.create {
      client := {
        maximumRequestBytes := Http.maximumBodyBytes + 65536
        maximumResponseBytes := Http.maximumBodyBytes + 65536
        maximumConnections := 8
        maximumIdleConnections := 4
        timeoutMs := 15000
        redirects := .disabled
      }
    }
    return (BlobStore.s3 s3Http cfg, s3Http.close)
  | none, none =>
    return (BlobStore.localFs config.uploads, pure ())
  | _, _ =>
    throw (IO.userError "Both --s3-endpoint/LIP_S3_ENDPOINT and --s3-bucket/LIP_S3_BUCKET must be set")

private def validateOrigin (source : String) : Bool :=
  let host := if source.startsWith "https://" then (source.drop 8).toString
    else if source.startsWith "http://" then (source.drop 7).toString else ""
  !host.isEmpty && host.toList.all (fun c => c.toNat < 128 && (c.isAlphanum || ".:-[]".contains c))

private structure WebConfig where
  staticDir : Option FilePath := none
  assetsDir : Option FilePath := none
  wasmIndexHtml : Option String := none

private def webFiles (config : Options) : IO WebConfig := do
  let some dir := config.webRoot | return {}
  let wasmRoot ← if ← (dir / "public" / "index.html").pathExists then pure (some (dir / "public"))
    else if ← (dir / "index.html").pathExists then pure (some dir)
    else pure none
  let some root := wasmRoot | throw (IO.userError "The Wasm web root must contain index.html")
  let indexPath := root / "index.html"
  let indexHtml ← IO.FS.readFile indexPath
  -- Resolve through build/runfiles symlink trees (e.g. Bazel sandboxes) so `realPath`
  -- containment checks in `Files.staticFile` match the canonical asset directory root.
  let canonicalRoot ← match (← IO.FS.realPath indexPath).parent with
    | some p => if ← (p / "assets").isDir then pure p else pure root
    | none => pure root
  let assetsDir := canonicalRoot / "assets"
  unless (← assetsDir.isDir) do throw (IO.userError "The Wasm web root must contain an assets directory")
  let staticDir ← if ← (canonicalRoot / "static").isDir then pure (some (canonicalRoot / "static"))
    else if ← (dir / "static").isDir then pure (some (dir / "static"))
    else pure none
  return { staticDir, assetsDir := some assetsDir, wasmIndexHtml := some indexHtml }

private def serve (config : Options) (store : Store) (host : Std.Net.IPv4Addr)
    (web : WebConfig) (oauth : Option OAuthService) : Async Unit := do
  let telemetry ← Telemetry.create (stderrJson := true)
  try
    let avatarCache ← AvatarCache.create
    let (blobs, closeBlobs) ← loadBlobStore config
    try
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
      try
        let app : App := {
          store
          staticDir := web.staticDir
          assetsDir := web.assetsDir
          wasmIndexHtml := web.wasmIndexHtml
          oauth
          avatarCache := some avatarCache
          avatarFetcher := some (App.defaultAvatarFetcher avatarHttp)
          origin := config.origin
          uploads := blobs
          presence := ← Std.Mutex.new (0, {})
          passwordWorkers := ← Std.Semaphore.new 4
          oauthWorkers := ← Std.Semaphore.new 8
          avatarWorkers := ← Std.Semaphore.new 8
          telemetry := some telemetry
        }
        let server ← Std.Http.Server.serve (.v4 { addr := host, port := config.port.toUInt16 }) app Http.config
        try
          if let some address := server.localAddr then
            IO.println s!"Lip listening on http://{address}"
            if oauth.isSome then
              IO.println "Google OAuth sign-in enabled"
            (← IO.getStdout).flush
            telemetry.logInfo "lip.server" s!"Lip listening on http://{address}"
          repeat
            try Scheduled.runDue store config.origin
            catch error => telemetry.logError "lip.scheduled" s!"Scheduled delivery failed: {error}"
            let sleep ← Selector.sleep (Std.Time.Millisecond.Offset.ofInt 1000)
            let stopped ← Selectable.one #[⟨server.waitShutdownSelector, fun _ => pure true⟩,
              ⟨sleep, fun _ => pure false⟩]
            if stopped then break
        finally
          server.shutdownAndWait
      finally
        avatarHttp.close
    finally
      closeBlobs
  finally
    telemetry.close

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
    let store ← Store.open databaseUrl { realmName } (origin := config.origin)
    try
      let oauth ← OAuthService.loadGoogle? config.google config.origin config.port
      try
        (serve config store host web oauth).block
        return 0
      finally
        if let some svc := oauth then svc.close
    finally
      store.close
  | "add-user", [email, fullName] =>
    let some password ← IO.getEnv "LIP_PASSWORD" | throw (IO.userError "Set LIP_PASSWORD to create a user")
    let databaseUrl ← resolveDatabaseUrl config
    let store ← Store.open databaseUrl { realmName } (origin := config.origin)
    try
      let existingCount ← store.withReadIO Db.countUsers
      let role := if existingCount == 0 then 100 else if config.admin then 200 else 400
      match ← Auth.addUser store none email fullName password role with
      | .error error => throw (IO.userError error.msg)
      | .ok user => IO.println s!"Created user {user.id} ({user.email})"; return 0
    finally
      store.close
  | "api-key", [email] =>
    let databaseUrl ← resolveDatabaseUrl config
    let store ← Store.open databaseUrl { realmName } (exclusiveLock := false) (seedIfEmpty := false)
    try
      let some user ← store.withReadIO (Db.getUserByEmail · email) | throw (IO.userError "No such user")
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
