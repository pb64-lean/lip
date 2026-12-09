import Lip.Http
import Lip.Store

namespace Lip.Files

open Lean System Std.Async

private def findBytes (source needle : ByteArray) (start : Nat) : Option Nat := Id.run do
  if needle.isEmpty || source.size < needle.size then return none
  for index in [start:source.size - needle.size + 1] do
    if source[index]! == needle[0]! && source.extract index (index + needle.size) == needle then
      return some index
  return none

private def partParameter (value name : String) : Option String := do
  let keyPrefix := name ++ "="
  let entry ← (value.splitOn ";").findSome? fun part =>
    let part := part.trimAscii.toString
    if part.startsWith keyPrefix then some (part.drop keyPrefix.length).toString else none
  if entry.startsWith "\"" && entry.endsWith "\"" then
    return (entry.drop 1 |>.take (entry.length - 2)).toString
  return entry

private structure FormFile where
  name : String
  bytes : ByteArray

private def findFile (bytes : ByteArray) (boundary : String) : Option FormFile := do
  let opening := ("--" ++ boundary ++ "\r\n").toUTF8
  guard (bytes.extract 0 opening.size == opening)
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
    guard (bytes.extract start (start + 2) == "\r\n".toUTF8)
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

def staticFile (root : FilePath) (segments : List String)
    (cacheControl : String := "public, max-age=3600") : IO Http.Reply := do
  let missing := Http.failure (ApiError.notFound "Asset not found")
  if segments.isEmpty || segments.any (fun s => s.isEmpty || s == "." || s == ".." ||
      s.contains '/' || s.contains '\\' || s.contains '\x00') then
    return missing
  let path := segments.foldl (· / ·) root
  if !(← path.pathExists) then return missing
  let real ← IO.FS.realPath path
  unless (← real.metadata).type == .file do return missing
  return {
    contentType := mimeType real.toString
    body := ← IO.FS.readBinFile real
    headers := #[("cache-control", cacheControl)]
  }

private def pathId (file : Upload) : String :=
  (file.path.drop "/user_uploads/".length).toString

private def referencesInDb (db : DbConn) (userId : Nat) (path : String) : Async (Array Nat) := do
  let msgs ← Db.listMessagesForAttachment db path
  if msgs.isEmpty then return #[]
  let ctx ← Db.loadCoreContext db userId
  return (msgs.filter (ctx.canReadMessage userId)).map (·.id)

private def metadata (file : Upload) (messageIds : Array Nat) : Json := Json.mkObj [
  ("id", toJson file.id), ("name", toJson file.fileName), ("path_id", toJson (pathId file)),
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

private def save (store : Store) (root : FilePath) (user : User) (file : FormFile) :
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
  IO.FS.createDirAll root
  IO.setAccessRights root { user := { read := true, write := true, execution := true } }
  let localPath := root / key
  IO.FS.writeBinFile localPath file.bytes
  let timestamp ← unixSeconds
  let result ← try
    store.withEventTx fun db => do
      unless (← Db.getUserById db user.id).any (·.active) do return .error ApiError.unauthorized
      let id ← Db.allocUploadId db
      let upload : Upload := {
        id, ownerId := user.id, path, fileName := filename
        contentType := mimeType filename, size := file.bytes.size, timestamp
      }
      Db.upsertUpload db upload
      let used ← Db.totalUploadBytes db
      return .ok (ok [("uri", toJson path), ("url", toJson path), ("filename", toJson filename)],
        #[attachmentEvent upload #[] used "add"])
  catch error =>
    let _ ← (IO.FS.removeFile localPath).toBaseIO
    throw error
  if let .error _ := result then
    let _ ← (IO.FS.removeFile localPath).toBaseIO
  return result

def upload (request : Http.Incoming) (store : Store) (root : FilePath) (user : User) :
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
    return Http.api (← save store root user file)

def download (store : Store) (root : FilePath) (user : User) (key : String) : IO Http.Reply := do
  let path := "/user_uploads/1/" ++ key
  let missing := Http.failure (ApiError.notFound "Attachment not found")
  let allowedUpload? ← store.withReadIO fun db => do
    let some upload ← Db.getUploadByPath db path | return none
    if upload.ownerId == user.id then return some upload
    let refs ← referencesInDb db user.id path
    return if refs.isEmpty then none else some upload
  let some upload := allowedUpload? | return missing
  let file := root / key
  if !(← file.pathExists) then return missing
  let inline := ["image/png", "image/jpeg", "image/gif", "image/webp", "image/avif",
    "audio/mpeg", "audio/ogg", "audio/wav", "video/mp4", "video/webm"].contains upload.contentType
  return {
    contentType := if inline then upload.contentType else "application/octet-stream"
    body := ← IO.FS.readBinFile file
    headers := if inline then #[] else #[("content-disposition", "attachment")]
  }

def attachmentList (store : Store) (user : User) : IO Json :=
  store.withReadIO fun db => do
    let uploads ← Db.listUserUploads db user.id
    let used ← Db.totalUploadBytes db
    let items ← uploads.mapM fun file => do
      let refs ← referencesInDb db user.id file.path
      return metadata file refs
    return ok [("attachments", toJson items), ("upload_space_used", toJson used)]

def removeAttachment (store : Store) (root : FilePath) (user : User) (id : Nat) :
    IO ApiResult := do
  let result ← store.withEventTx fun db => do
    unless (← Db.getUserById db user.id).any (·.active) do return .error ApiError.unauthorized
    let some file ← Db.getUploadById db id | return .error (ApiError.notFound "Attachment not found")
    unless file.ownerId == user.id do return .error (ApiError.notFound "Attachment not found")
    Db.deleteUpload db id
    let used ← Db.totalUploadBytes db
    return .ok (file, #[attachmentEvent file #[] used "remove"])
  match result with
  | .error error => return .error error
  | .ok file =>
    let key := (file.path.splitOn "/").getLast!
    let _ ← (IO.FS.removeFile (root / key)).toBaseIO
    return .ok (ok [])

end Lip.Files
