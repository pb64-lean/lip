import Lip.Api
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

def respond (reply : Reply) : Async (Std.Http.Response Std.Http.Body.Full) := do
  let status := (Std.Http.Status.ofCode none reply.status.toUInt16).getD .internalServerError
  let builder := Std.Http.Response.new.status status
    |>.header! "content-type" reply.contentType
    |>.header! "x-content-type-options" "nosniff"
  let builder := if reply.headers.any (·.1 == "cache-control") then builder
    else builder.header! "cache-control" "no-store"
  let builder := reply.headers.foldl (fun builder (key, value) => builder.header! key value) builder
  builder.fromBytes reply.body

structure Incoming where
  method : String
  path : List String
  query : Array (String × String)
  headers : Std.Http.Headers
  body : Std.Http.Body.Stream

def Incoming.header (request : Incoming) (key : String) : Option String :=
  (request.headers.toArray.find? (fun item => (toString item.1).toLower == key)).map (toString ·.2)

def Incoming.cookie (request : Incoming) (key : String) : Option String := do
  let cookie ← request.header "cookie"
  let pattern := key ++ "="
  let matchValue ← (cookie.splitOn ";").findSome? fun entry =>
    let entry := entry.trimAscii.toString
    if entry.startsWith pattern then some (entry.drop pattern.length).toString else none
  return matchValue

private def hexDigit (byte : UInt8) : Option Nat :=
  let n := byte.toNat
  if 48 <= n && n <= 57 then some (n - 48)
  else if 65 <= n && n <= 70 then some (n - 55)
  else if 97 <= n && n <= 102 then some (n - 87)
  else none

/-- Decode percent-encoded UTF-8, using form encoding (space as +) when requested. -/
def decode (value : String) (form : Bool) : Option String := do
  let source := value.toUTF8
  let mut bytes := ByteArray.empty
  let mut index := 0
  for _ in [:source.size] do
    if let some byte := source[index]? then
      if byte == 37 then
        let a ← source[index + 1]?
        let b ← source[index + 2]?
        let a ← hexDigit a
        let b ← hexDigit b
        bytes := bytes.push (UInt8.ofNat (16 * a + b))
        index := index + 3
      else
        bytes := bytes.push (if form && byte == 43 then 32 else byte)
        index := index + 1
  String.fromUTF8? bytes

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

def incoming (request : Std.Http.Request Std.Http.Body.Stream) : Except ApiError Incoming := do
  let target := request.line.uri
  match target with
  | .originForm .. | .absoluteForm .. => pure ()
  | _ => throw (ApiError.badRequest "Unsupported request target")
  let segments := target.path.segments.toList
  let navigation := match segments.map (·.decode) |>.filter (· != some "") with
    | some "json" :: some "navigation_views" :: _
    | some "api" :: some "v1" :: some "navigation_views" :: _ => true
    | _ => false
  let path ← segments.mapM fun segment => do
    let some segment := segment.decode | throw (ApiError.badRequest "Invalid URL path encoding")
    if (!navigation && segment.contains '/') || segment.contains '\\' || segment.contains '\x00' ||
        segment == "." || segment == ".." then
      throw (ApiError.badRequest "Invalid path segment")
    return segment
  let out := toString target
  let query ← parseForm (String.intercalate "?" ((out.splitOn "?").drop 1))
  return {
    method := toString request.line.method, path := path.filter (!·.isEmpty), query
    headers := request.line.headers, body := request.body
  }

def maximumBodyBytes : Nat := 20 * 1024 * 1024

private def read (body : Std.Http.Body.Stream) (limit : Nat) :
    Nat → Array ByteArray → Nat → ContextAsync (Except ApiError ByteArray)
  | 0, _, _ => pure (.error { status := 413, code := "REQUEST_TOO_LARGE", msg := "Too many request body chunks" })
  | fuel + 1, chunks, size => do
    match ← Std.Http.Body.Stream.NextChunk.nextChunk body with
    | none => return .ok (chunks.foldl (· ++ ·) (ByteArray.emptyWithCapacity size))
    | some chunk =>
      let size := size + chunk.data.size
      if size > limit then
        return .error { status := 413, code := "REQUEST_TOO_LARGE", msg := "Request body too large" }
      read body limit fuel (chunks.push chunk.data) size

def readBody (request : Incoming) (limit : Nat := maximumBodyBytes) :
    ContextAsync (Except ApiError ByteArray) :=
  read request.body limit 65536 #[] 0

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
