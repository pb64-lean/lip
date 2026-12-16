import Lip.Api
import HttpLean.Body
import HttpLean.Encoding
import HttpLean.Server
import LeanAuth.WebAuth
import Std.Http

namespace Lip.Http
open Lean Std.Async

structure Reply where
  status : Nat := 200
  contentType : String := "application/json; charset=utf-8"
  body : ByteArray := ByteArray.empty
  headers : Array (String × String) := #[]

def json (data : Json) (status : Nat := 200) : Reply :=
  { status, body := data.compress.toUTF8 }

def failure (error : ApiError) : Reply :=
  json (Json.mkObj [("result", toJson "error"), ("msg", toJson error.msg),
    ("code", toJson error.code)]) error.status

def api : ApiResult → Reply
  | .ok body => json body
  | .error error => failure error

def html (source : String) (status : Nat := 200) : Reply :=
  { status, contentType := "text/html; charset=utf-8", body := source.toUTF8 }

def redirect (path : String) (status : Nat := 302) : Reply :=
  { status, headers := #[("location", path)] }

def toHttpResponse (reply : Reply) : HttpLean.Response := Id.run do
  let hasContentType := reply.headers.any (fun (k, _) => k.toLower == "content-type")
  let hasNoSniff := reply.headers.any (fun (k, _) => k.toLower == "x-content-type-options")
  let hasCacheControl := reply.headers.any (fun (k, _) => k.toLower == "cache-control")
  let mut headers : HttpLean.Headers := #[]
  if reply.status != 204 && reply.status != 304 && !hasContentType then
    headers := headers.push ("content-type", reply.contentType)
  if !hasNoSniff then
    headers := headers.push ("x-content-type-options", "nosniff")
  if !hasCacheControl then
    headers := headers.push ("cache-control", "no-store")
  headers := headers ++ reply.headers
  let body := if reply.status == 204 || reply.status == 304 then ByteArray.empty else reply.body
  { status := reply.status, headers, body }

def respond (reply : Reply) : Async (Std.Http.Response Std.Http.Body.Full) := do
  let response := toHttpResponse reply
  let .ok head := HttpLean.responseHead response.status response.headers.toList
    | throw (IO.userError "invalid application response head")
  let .ok () := HttpLean.Validation.validateResponseBody response.status response.body.size
    | throw (IO.userError "invalid application response body")
  head.fromBytes response.body

structure Incoming where
  method : String
  path : List String
  query : Array (String × String)
  headers : Std.Http.Headers
  body : Std.Http.Body.Stream

def Incoming.header (request : Incoming) (key : String) : Option String :=
  (request.headers.toArray.find? (fun item => (toString item.1).toLower == key)).map (toString ·.2)

def Incoming.cookie (request : Incoming) (key : String) : Option String := do
  let raw ← request.header "cookie"
  LeanAuth.Cookie.parseHeader raw key

/-- Decode percent-encoded UTF-8 using `HttpLean.Encoding`, with `+` as space when `form := true`. -/
def decode (value : String) (form : Bool) : Option String :=
  let res := if form then HttpLean.Encoding.decodeQueryComponent value
    else HttpLean.Encoding.decodeComponent value
  res.toOption

def parseForm (body : String) : Except ApiError (Array (String × String)) := do
  if body.isEmpty then return #[]
  let mut fields := #[]
  for field in body.splitOn "&" do
    if field.isEmpty then continue
    let parts := field.splitOn "="
    let some key := decode (parts.headD "") true | throw (ApiError.badRequest "Invalid parameter name encoding")
    let some value := decode (String.intercalate "=" (parts.drop 1)) true
      | throw (ApiError.badRequest "Invalid parameter value encoding")
    fields := fields.push (key, value)
  return fields

/-- Decode and validate path segments identically for incoming requests and local links. -/
def routePath (target : Std.Http.RequestTarget) : Except ApiError (List String) := do
  match target with
  | .originForm .. | .absoluteForm .. => pure ()
  | _ => throw (ApiError.badRequest "Unsupported request target")
  let segments := target.path.segments.toList.map (·.decode) |>.filter (· != some "")
  let navigation := match segments with
    | some "json" :: some "navigation_views" :: _
    | some "api" :: some "v1" :: some "navigation_views" :: _ => true
    | _ => false
  segments.mapM fun segment => do
    let some segment := segment | throw (ApiError.badRequest "Invalid URL path encoding")
    if (!navigation && segment.contains '/') || segment.contains '\\' || segment.contains '\x00' ||
        segment == "." || segment == ".." then
      throw (ApiError.badRequest "Invalid path segment")
    return segment

def incoming (request : Std.Http.Request Std.Http.Body.Stream) : Except ApiError Incoming := do
  let target := request.line.uri
  let path ← routePath target
  let out := toString target
  let query ← parseForm (String.intercalate "?" ((out.splitOn "?").drop 1))
  return {
    method := toString request.line.method, path, query
    headers := request.line.headers, body := request.body
  }

def maximumBodyBytes : Nat := 20 * 1024 * 1024

/-- Read request body bounded to `limit` bytes using `HttpLean.Body.readBounded`
with cancellation detection so truncated streams never pass as valid payloads. -/
def readBody (request : Incoming) (limit : Nat := maximumBodyBytes) :
    ContextAsync (Except ApiError ByteArray) := do
  let receive : ContextAsync (Except Unit (Option ByteArray)) := do
    let chunk? ← Std.Http.Body.Stream.NextChunk.nextChunk request.body
    if ← ContextAsync.isCancelled then return .error ()
    return .ok (chunk?.map (·.data))
  match ← HttpLean.Body.readBounded receive limit with
  | .ok bytes => return .ok bytes
  | .error .limit =>
    return .error { status := 413, code := "REQUEST_TOO_LARGE", msg := "Request body too large" }
  | .error (.receive _) =>
    return .error { status := 408, code := "REQUEST_CANCELLED", msg := "Request cancelled" }

def mediaType (request : Incoming) : String :=
  ((request.header "content-type" |>.getD "" |>.splitOn ";").headD "").trimAscii.toString.toLower

def formParams (request : Incoming) : ContextAsync (Except ApiError (Array (String × String))) := do
  if ["GET", "HEAD", "OPTIONS"].contains request.method then return .ok request.query
  let result ← readBody request (1024 * 1024)
  let .ok bytes := result | return result.map (fun _ => #[])
  if bytes.isEmpty then return .ok request.query
  let some body := String.fromUTF8? bytes | return .error (ApiError.badRequest "Invalid UTF-8 body")
  let params : Except ApiError (Array (String × String)) := match mediaType request with
    | "application/x-www-form-urlencoded" | "" => parseForm body
    | "application/json" => do
      let object ← (Json.parse body >>= Json.getObj?).mapError (fun _ => ApiError.badRequest "Expected a JSON object")
      return object.toArray.map (fun (key, value) => (key, value.getStr?.toOption.getD value.compress))
    | _ => .error { status := 415, code := "UNSUPPORTED_MEDIA_TYPE", msg := "Expected an HTML form or JSON object" }
  return params.map (request.query ++ ·)

def config : Std.Http.Config := {
  maxConnections := 512
  maxRequests := 1000
  maxHeaders := 100
  maxHeaderBytes := 32768
  maxUriLength := 32768
  maxBodySize := maximumBodyBytes
  maxChunkSize := maximumBodyBytes
  headerTimeout := 5000
  lingeringTimeout := 15000
  keepAliveTimeout := ⟨5000, by decide⟩
  serverName := none
}

end Lip.Http
