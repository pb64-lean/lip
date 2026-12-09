import Lip.Store
import Loggers
import OpenTelemetry
import OpenTelemetry.Export.Prometheus

namespace Lip

open Loggers
open OpenTelemetry

/-- Structured logging (`lean-logger`) and OpenTelemetry W3C trace context +
metrics + Prometheus exposition (`otel-lean`) for Lip. -/
structure Telemetry where
  logRuntime : Loggers.Runtime.StartedRuntime
  tracing : OpenTelemetry.SDK.Trace.Provider
  metrics : OpenTelemetry.SDK.Metrics.Provider
  tracer : OpenTelemetry.Trace.Tracer
  httpRequests : OpenTelemetry.Metrics.Instrument
  httpDuration : OpenTelemetry.Metrics.Instrument
  poolMetrics : OpenTelemetry.Instrumentation.PoolMetrics
  avatarCacheEntries : OpenTelemetry.Metrics.Instrument

namespace Telemetry

private def resource : OpenTelemetry.Resource :=
  { attributes := #[.string "service.name" "lip"] }

private def noopTraceExporter : OpenTelemetry.SDK.Trace.Exporter :=
  { exportBatch := fun _ _ => pure .success }

def createWithAppenders (appenders : Array Loggers.Runtime.AppenderSpec)
    (rootLevel : Loggers.Level := .info) : IO Telemetry := do
  let logRuntime ← Loggers.Runtime.LogConfig.start { root := rootLevel, appenders }
  let tracing ← OpenTelemetry.SDK.Trace.Provider.create
    { resource, sampler := .alwaysOff }
    OpenTelemetry.SDK.Trace.Runtime.system
    noopTraceExporter
  let metrics ← OpenTelemetry.SDK.Metrics.Provider.create
    { resource }
    OpenTelemetry.SDK.Trace.Runtime.system.nowUnixNano
  let tracer := tracing.tracer { name := "lip.http" }
  let httpMeter := metrics.meter { name := "lip.http" }
  let dbMeter := metrics.meter { name := "lip.db" }
  let httpRequests ← httpMeter.counter "lip_http_requests_total" "{request}"
  let httpDuration ← httpMeter.histogram "lip_http_request_duration_seconds"
    #[0.001, 0.005, 0.01, 0.025, 0.05, 0.1, 0.25, 0.5, 1, 2.5, 5, 10] "s"
  let avatarCacheEntries ← httpMeter.gauge "lip_avatar_cache_entries" "{entry}"
  let poolMetrics ← OpenTelemetry.Instrumentation.PoolMetrics.create dbMeter
  return {
    logRuntime, tracing, metrics, tracer,
    httpRequests, httpDuration, poolMetrics, avatarCacheEntries
  }

def create (stderrJson : Bool := true) (rootLevel : Loggers.Level := .info) : IO Telemetry :=
  let appenders :=
    if stderrJson then
      #[Loggers.Runtime.AppenderSpec.console "stderr" .stderr Loggers.Format.jsonLine]
    else #[]
  createWithAppenders appenders rootLevel

private def normalizeApiRoute (pfx : String) : List String → String
  | ["bootstrap"] => pfx ++ "/bootstrap"
  | ["register"] => pfx ++ "/register"
  | ["events"] => pfx ++ "/events"
  | ["server_settings"] => pfx ++ "/server_settings"
  | ["fetch_api_key"] => pfx ++ "/fetch_api_key"
  | ["messages"] => pfx ++ "/messages"
  | ["messages", "render"] => pfx ++ "/messages/render"
  | ["messages", "flags"] => pfx ++ "/messages/flags"
  | ["messages", "flags", "narrow"] => pfx ++ "/messages/flags/narrow"
  | ["messages", _] => pfx ++ "/messages/:id"
  | ["messages", _, "reactions"] => pfx ++ "/messages/:id/reactions"
  | ["messages", _, "read_receipts"] => pfx ++ "/messages/:id/read_receipts"
  | ["messages", _, "history"] => pfx ++ "/messages/:id/history"
  | ["mark_all_as_read"] => pfx ++ "/mark_all_as_read"
  | ["mark_stream_as_read"] => pfx ++ "/mark_stream_as_read"
  | ["mark_topic_as_read"] => pfx ++ "/mark_topic_as_read"
  | ["streams"] => pfx ++ "/streams"
  | ["streams", _] => pfx ++ "/streams/:id"
  | ["streams", _, "members"] => pfx ++ "/streams/:id/members"
  | ["streams", _, "delete_topic"] => pfx ++ "/streams/:id/delete_topic"
  | ["get_stream_id"] => pfx ++ "/get_stream_id"
  | ["users"] => pfx ++ "/users"
  | ["users", "me"] => pfx ++ "/users/me"
  | ["users", "me", "subscriptions"] => pfx ++ "/users/me/subscriptions"
  | ["users", "me", "subscriptions", "properties"] => pfx ++ "/users/me/subscriptions/properties"
  | ["users", "me", "subscriptions", "muted_topics"] => pfx ++ "/users/me/subscriptions/muted_topics"
  | ["users", "me", "presence"] => pfx ++ "/users/me/presence"
  | ["users", "me", "status"] => pfx ++ "/users/me/status"
  | ["users", "me", "api_key", "regenerate"] => pfx ++ "/users/me/api_key/regenerate"
  | ["users", "me", _, "topics"] => pfx ++ "/users/me/:id/topics"
  | ["users", _, "presence"] => pfx ++ "/users/:id/presence"
  | ["users", _] => pfx ++ "/users/:id"
  | ["realm", "presence"] => pfx ++ "/realm/presence"
  | ["typing"] => pfx ++ "/typing"
  | ["settings"] => pfx ++ "/settings"
  | ["user_uploads"] => pfx ++ "/user_uploads"
  | ["attachments"] => pfx ++ "/attachments"
  | ["attachments", _] => pfx ++ "/attachments/:id"
  | ["drafts"] => pfx ++ "/drafts"
  | ["drafts", _] => pfx ++ "/drafts/:id"
  | ["scheduled_messages"] => pfx ++ "/scheduled_messages"
  | ["scheduled_messages", _] => pfx ++ "/scheduled_messages/:id"
  | ["reminders"] => pfx ++ "/reminders"
  | ["reminders", _] => pfx ++ "/reminders/:id"
  | ["oauth", "status"] => pfx ++ "/oauth/status"
  | ["oauth", "google", "revoke"] => pfx ++ "/oauth/google/revoke"
  | ["navigation_views"] | ["navigation_views", _] => pfx ++ "/navigation_views"
  | _ => pfx ++ "/_other"

/-- Normalize a parsed HTTP request path to a strictly bounded Prometheus route template. -/
def routeLabel : List String → String
  | [] | ["desktop_home"] => "/"
  | ["healthz"] => "/healthz"
  | ["metrics"] => "/metrics"
  | ["favicon.ico"] => "/favicon.ico"
  | ["login"] | ["accounts", "login"] => "/login"
  | ["logout"] | ["accounts", "logout"] => "/logout"
  | ["auth", "google", "start"] => "/auth/google/start"
  | ["auth", "google", "callback"] => "/auth/google/callback"
  | "assets" :: _ => "/assets/*"
  | "static" :: _ => "/static/*"
  | ["avatar", _] => "/avatar/:id"
  | ["user_uploads", "1", _] => "/user_uploads/1/:key"
  | "json" :: rest => normalizeApiRoute "/json" rest
  | "api" :: "v1" :: rest => normalizeApiRoute "/api/v1" rest
  | _ => "/_other"

/-- Extract W3C `traceparent`/`tracestate` and create a correlated server span context.
Returns `(traceIdHex, spanIdHex)` and never fails the request on telemetry error. -/
def startTrace (t : Telemetry) (headers : Array (String × String)) (method route : String) :
    IO (String × String) := do
  try
    let parent := OpenTelemetry.Context.extract headers
    let span ← t.tracer.start (method ++ " " ++ route) { parent, kind := .server }
    span.finish
    match span.context.span with
    | some sc =>
      return (OpenTelemetry.Propagation.hex sc.traceId, OpenTelemetry.Propagation.hex sc.spanId)
    | none => return ("", "")
  catch _ =>
    return ("", "")

/-- Record HTTP request metrics and emit a structured JSONL log line without logging
secrets, cookies, tokens, or query strings. -/
def recordHttp (t : Telemetry) (method route : String) (status durationMs : Nat)
    (traceId spanId : String) : IO Unit := do
  try
    let _ ← t.httpRequests.record 1.0
      #[("method", method), ("route", route), ("status", toString status)]
    let _ ← t.httpDuration.record (durationMs.toFloat / 1000.0)
      #[("method", method), ("route", route)]
  catch _ => pure ()
  try
    let level : Loggers.Level :=
      if status >= 500 then .error
      else if status >= 400 then .warn
      else if route == "/assets/*" || route == "/static/*" then .debug
      else .info
    Loggers.runWith t.logRuntime.core <| Loggers.withLogger "lip.http" do
      log! level "{method} {route} -> {status}"
        (fields := fields! [
          "method" := method,
          "route" := route,
          "status" := status,
          "duration_ms" := durationMs,
          "trace_id" := traceId,
          "span_id" := spanId
        ])
  catch _ => pure ()

def logInfo (t : Telemetry) (loggerName message : String) : IO Unit := do
  try
    Loggers.runWith t.logRuntime.core <| Loggers.withLogger loggerName do
      log! .info "{message}"
  catch _ => pure ()

def logError (t : Telemetry) (loggerName message : String) (traceId : String := "") : IO Unit := do
  try
    Loggers.runWith t.logRuntime.core <| Loggers.withLogger loggerName do
      log! .error "{message}" (fields := fields! ["trace_id" := traceId])
  catch _ => pure ()

/-- Guard `GET /metrics` so proxied or non-loopback `Host` requests are rejected. -/
def isLoopbackMetricsRequest (headers : Array (String × String)) : Bool :=
  let hasProxyHeader := headers.any fun (k, _) =>
    let lower := k.toLower
    lower == "x-forwarded-for" || lower == "x-real-ip" ||
      lower == "forwarded" || lower == "cf-connecting-ip"
  if hasProxyHeader then false
  else
    match headers.find? (fun (k, _) => k.toLower == "host") with
    | none => true
    | some (_, rawHost) =>
      let trimmed := rawHost.trimAscii.toString.toLower
      if trimmed.startsWith "[::1]" then
        let rest := (trimmed.drop 5).toString
        rest.isEmpty || rest.startsWith ":"
      else
        let hostOnly := (trimmed.splitOn ":").headD ""
        hostOnly == "127.0.0.1" || hostOnly == "localhost"

/-- Refresh DB pool & cache gauges and render Prometheus text exposition 0.0.4. -/
def prometheusMetrics (t : Telemetry) (stats : PoolStats) (avatarCacheSize : Nat) : IO String := do
  t.poolMetrics.observe "lip" (stats.active + stats.opening) stats.idle stats.queuedWaiters
  let _ ← t.avatarCacheEntries.record avatarCacheSize.toFloat #[]
  let snapshot ← t.metrics.collect
  return OpenTelemetry.Export.Prometheus.encode snapshot

def close (t : Telemetry) : IO Unit := do
  try t.logRuntime.close catch _ => pure ()
  try let _ ← t.tracing.shutdown catch _ => pure ()
  try let _ ← t.metrics.shutdown catch _ => pure ()

end Telemetry
end Lip
