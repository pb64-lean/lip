import Lip.BlobStore
import Lip.Http
import Lip.Store

namespace Lip.Files

open Lean System Std.Async

/-- Zero-allocation Boyer-Moore-Horspool byte-subarray search. -/
def findBytes (source needle : ByteArray) (start : Nat) : Option Nat := Id.run do
  let m := needle.size
  let n := source.size
  if m == 0 || n < m || start + m > n then return none
  if m == 1 then
    let target := needle.get! 0
    for i in [start:n] do
      if source.get! i == target then return some i
    return none
  let mut shift : Array Nat := Array.replicate 256 m
  for i in [:m - 1] do
    shift := shift.set! (needle.get! i).toNat (m - 1 - i)
  let last := m - 1
  let lastByte := needle.get! last
  let mut idx := start
  while idx + m <= n do
    let tail := source.get! (idx + last)
    if tail == lastByte then
      let mut matched := true
      for j in [:last] do
        if source.get! (idx + j) != needle.get! j then
          matched := false
          break
      if matched then return some idx
    idx := idx + shift.getD tail.toNat m
  return none

private def partParameter (value name : String) : Option String := do
  let keyPrefix := name ++ "="
  let entry ← (value.splitOn ";").findSome? fun part =>
    let part := part.trimAscii.toString
    if part.startsWith keyPrefix then some (part.drop keyPrefix.length).toString else none
  if entry.startsWith "\"" && entry.endsWith "\"" then
    return (entry.drop 1 |>.take (entry.length - 2)).toString
  return entry

structure FormFile where
  name : String
  bytes : ByteArray

def findFile (bytes : ByteArray) (boundary : String) : Option FormFile := do
  let opening := ("--" ++ boundary ++ "\r\n").toUTF8
  guard (bytes.size >= opening.size && findBytes bytes opening 0 == some 0)
  let divider := ("\r\n--" ++ boundary).toUTF8
  let mut start := opening.size
  for _ in [:64] do
    let endHeader ← findBytes bytes "\r\n\r\n".toUTF8 start
    guard (endHeader - start <= 8192)
    let headers ← String.fromUTF8? (bytes.extract start endHeader)
    let payload := endHeader + 4
    let endPayload ← findBytes bytes divider payload
    let disposition ← (headers.splitOn "\r\n").find? (fun row => row.toLower.startsWith "content-disposition:")
    if partParameter disposition "name" == some "file" then
      let name ← partParameter disposition "filename"
      return ⟨name, bytes.extract payload endPayload⟩
    start := endPayload + divider.size
    guard (start + 2 <= bytes.size && bytes.get! start == 13 && bytes.get! (start + 1) == 10)
    start := start + 2
  none

def mimeType (filename : String) : String :=
  match (filename.toLower.splitOn ".").getLast? with
  | some "wasm" => "application/wasm"
  | some "html" => "text/html; charset=utf-8"
  | some "css" => "text/css; charset=utf-8"
  | some "js" | some "mjs" => "text/javascript; charset=utf-8"
  | some "json" | some "map" => "application/json"
  | some "svg" => "image/svg+xml"
  | some "png" => "image/png"
  | some "avif" => "image/avif"
  | some "ico" => "image/x-icon"
  | some "gif" => "image/gif"
  | some "webp" => "image/webp"
  | some "jpg" | some "jpeg" => "image/jpeg"
  | some "woff" => "font/woff"
  | some "woff2" => "font/woff2"
  | some "ttf" => "font/ttf"
  | some "mp3" => "audio/mpeg"
  | some "wav" => "audio/wav"
  | some "ogg" => "audio/ogg"
  | some "mp4" => "video/mp4"
  | some "webm" => "video/webm"
  | some "txt" => "text/plain; charset=utf-8"
  | some "pdf" => "application/pdf"
  | _ => "application/octet-stream"

private def matchesIfNoneMatch (ifNoneMatch? : Option String) (etag : String) : Bool :=
  match ifNoneMatch? with
  | none => false
  | some header =>
    let stripWeak (s : String) :=
      let t := s.trimAscii.toString
      if t.startsWith "W/" then (t.drop 2).toString else t
    let target := stripWeak etag
    (header.splitOn ",").any fun entry =>
      let token := entry.trimAscii.toString
      token == "*" || stripWeak token == target

/-- Serve a static asset under `root`, enforcing `realPath` prefix containment against
symlink escape and supporting `ETag` / `If-None-Match` (`304 Not Modified`). -/
def staticFile (root : FilePath) (segments : List String)
    (cacheControl : String := "public, max-age=3600")
    (ifNoneMatch : Option String := none) : IO Http.Reply := do
  let missing := Http.failure (ApiError.notFound "Asset not found")
  if segments.isEmpty || segments.any (fun s => s.isEmpty || s == "." || s == ".." ||
      s.contains '/' || s.contains '\\' || s.contains '\x00') then
    return missing
  if !(← root.pathExists) then return missing
  let realRoot ← IO.FS.realPath root
  let path := segments.foldl (· / ·) realRoot
  if !(← path.pathExists) then return missing
  let real ← IO.FS.realPath path
  unless BlobStore.isWithinRoot realRoot real do return missing
  let fileMeta ← real.metadata
  unless fileMeta.type == .file do return missing
  let etag := s!"W/\"{fileMeta.byteSize}-{fileMeta.modified.sec}-{fileMeta.modified.nsec}\""
  if matchesIfNoneMatch ifNoneMatch etag then
    return {
      status := 304
      body := ByteArray.empty
      headers := #[("etag", etag), ("cache-control", cacheControl)]
    }
  return {
    contentType := mimeType real.toString
    body := ← IO.FS.readBinFile real
    headers := #[("etag", etag), ("cache-control", cacheControl)]
  }

private def pathId (file : Upload) : String :=
  (file.path.drop "/user_uploads/".length).toString

private def referencesInDb (db : DbConn) (userId : Nat) (path : String) : Async (Array Nat) := do
  let msgs ← Db.listMessagesForAttachment db path
  if msgs.isEmpty then return #[]
  let ctx ← Db.loadCoreContext db userId
  return (msgs.filter (ctx.canReadMessage userId)).map (·.id)

private def metadata (file : Upload) (messageIds : Array Nat) (deletionPending : Bool := false) : Json := Json.mkObj [
  ("id", toJson file.id), ("name", toJson file.fileName),
  if deletionPending then ("deletion_pending", toJson true) else ("path_id", toJson (pathId file)),
  ("size", toJson file.size), ("create_time", toJson (file.timestamp * 1000)),
  ("message_ids", toJson messageIds)
]

private def attachmentEvent (file : Upload) (messageIds : Array Nat) (usedBytes : Nat)
    (op : String) : PendingEvent :=
  let data := if op == "remove" then Json.mkObj [("id", toJson file.id)] else metadata file messageIds
  {
    audience := some #[file.ownerId]
    data := Json.mkObj [("type", toJson "attachment"), ("op", toJson op),
      ("attachment", data), ("upload_space_used", toJson usedBytes)]
  }

private def save (store : Store) (blobs : BlobStore) (user : User) (file : FormFile) :
    IO ApiResult := do
  let filename := file.name.replace "\\" "/"
  let filename := (filename.splitOn "/").getLast!
  if filename.isEmpty || filename.length > 255 || filename.toList.any (·.toNat < 32) then
    return .error (ApiError.badRequest "Invalid attachment filename")
  let token ← randomToken 18
  let suffix := (filename.splitOn ".").getLast!
  let extension := if suffix.length <= 12 && suffix.toList.all Char.isAlphanum then "." ++ suffix else ""
  let key := token ++ extension
  let path := "/user_uploads/1/" ++ key
  let contentType := mimeType filename
  blobs.put key contentType file.bytes
  let timestamp ← unixSeconds
  let result ← try
    store.withEventTx fun db => do
      unless (← Db.getUserById db user.id).any (·.active) do return .error ApiError.unauthorized
      let id ← Db.allocUploadId db
      let upload : Upload := {
        id, ownerId := user.id, path, fileName := filename
        contentType, size := file.bytes.size, timestamp
      }
      Db.upsertUpload db upload
      let used ← Db.totalUploadBytes db
      return .ok (ok [("uri", toJson path), ("url", toJson path), ("filename", toJson filename)],
        #[attachmentEvent upload #[] used "add"])
  catch error =>
    blobs.delete key
    throw error
  if let .error _ := result then
    blobs.delete key
  return result

def upload (request : Http.Incoming) (store : Store) (blobs : BlobStore) (user : User) :
    ContextAsync Http.Reply := do
  let some boundary := (request.header "content-type").bind (partParameter · "boundary")
    | return Http.failure (ApiError.badRequest "Expected a multipart file")
  unless Http.mediaType request == "multipart/form-data" && !boundary.isEmpty && boundary.length <= 70 do
    return Http.failure (ApiError.badRequest "Invalid multipart content type")
  let result ← Http.readBody request
  match result with
  | .error error => return Http.failure error
  | .ok bytes =>
    let some file := findFile bytes boundary | return Http.failure (ApiError.badRequest "Missing file")
    return Http.api (← save store blobs user file)

def download (store : Store) (blobs : BlobStore) (user : User) (key : String) : IO Http.Reply := do
  let path := "/user_uploads/1/" ++ key
  let missing := Http.failure (ApiError.notFound "Attachment not found")
  let allowedUpload? ← store.withReadIO fun db => do
    let some upload ← Db.getUploadByPath db path | return none
    if upload.ownerId == user.id then return some upload
    let refs ← referencesInDb db user.id path
    return if refs.isEmpty then none else some upload
  let some upload := allowedUpload? | return missing
  let some bytes ← blobs.get key | return missing
  let inline := ["image/png", "image/jpeg", "image/gif", "image/webp", "image/avif",
    "audio/mpeg", "audio/ogg", "audio/wav", "video/mp4", "video/webm"].contains upload.contentType
  return {
    contentType := if inline then upload.contentType else "application/octet-stream"
    body := bytes
    headers := if inline then #[] else #[("content-disposition", "attachment")]
  }

def attachmentList (store : Store) (user : User) : IO Json :=
  store.withReadIO fun db => do
    let uploads ← Db.listUserUploads db user.id
    let used ← Db.totalUploadBytes db
    let items ← uploads.mapM fun (file, deletionPending) => do
      -- The owner can retry by ID without exposing a pending file or linking new messages.
      let refs ← if deletionPending then pure #[] else referencesInDb db user.id file.path
      return metadata file refs deletionPending
    return ok [("attachments", toJson items), ("upload_space_used", toJson used)]

def removeAttachment (store : Store) (blobs : BlobStore) (user : User) (id : Nat) :
    IO ApiResult := do
  let pending ← store.withTx fun db => do
    unless (← Db.getUserById db user.id).any (·.active) do return .error ApiError.unauthorized
    let some file ← Db.getUploadById db id | return .error (ApiError.notFound "Attachment not found")
    unless file.ownerId == user.id do return .error (ApiError.notFound "Attachment not found")
    Db.markUploadForDeletion db id
    return .ok file
  let file ← match pending with
    | .error err => return .error err
    | .ok file => pure file
  try blobs.delete (file.path.splitOn "/").getLast! catch _ =>
    return .error {
      status := 503, code := "ATTACHMENT_DELETE_FAILED"
      msg := "Could not delete attachment from storage. Please retry."
    }
  store.withEventTx fun db => do
    -- A concurrent retry may already have removed this row and published its event.
    unless ← Db.deleteUpload db file do return .ok (ok [], #[])
    let used ← Db.totalUploadBytes db
    return .ok (ok [], #[attachmentEvent file #[] used "remove"])

end Lip.Files
