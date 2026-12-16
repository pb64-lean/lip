import Lip.Files
import Lip.Messages
import Lip.Scheduled
import Test.PgHelper

open Lip

private def check (condition : Bool) (label : String) : IO Unit :=
  unless condition do throw (IO.userError label)

private def config : BlobStore.S3Config := {
  endpoint := "https://s3.us-east-1.amazonaws.com"
  bucket := "lip-test"
  accessKeyId := "AKIAIOSFODNN7EXAMPLE"
  secretAccessKey := "wJalrXUtnFEMI/K7MDENG/bPxRfiCYEXAMPLEKEY"
}

private def signatures : IO Unit := do
  -- Known answers generated independently by botocore 1.45.1 S3SigV4Auth
  -- at 2026-12-09 00:00:00 UTC. The PUT wire path ends in a%20b/%C3%A4%2B.txt.
  let host := "s3.us-east-1.amazonaws.com"
  let get := BlobStore.signV4 config "GET" host "/lip-test/test.txt" ByteArray.empty "20261209" "20261209T000000Z"
  let put := BlobStore.signV4 config "PUT" host "/lip-test/a b/ä+.txt" "Hello, Lip!".toUTF8
    "20261209" "20261209T000000Z" (some "text/plain")
  let credential := "AWS4-HMAC-SHA256 Credential=AKIAIOSFODNN7EXAMPLE/20261209/us-east-1/s3/aws4_request, SignedHeaders="
  check (get.get? "authorization" == some (credential ++
    "host;x-amz-content-sha256;x-amz-date, Signature=0e8a4308f3d02a5e7cd1e07db6b8bd8b28e2d266086afd1d6ddd2eb814d11bf8"))
    "S3 GET signature"
  check (put.get? "authorization" == some (credential ++
    "content-type;host;x-amz-content-sha256;x-amz-date, Signature=e6a51d6c07b45bf1bef4accb2ec59e2365fea72f5db9e690cb520a494b03879b"))
    "S3 PUT signature"

private def mock (send : HttpLean.Request → IO (Except HttpLean.Error HttpLean.Response)) :
    HttpLean.Client := {
  send, stream := fun _ _ => pure (.error .unsupported), close := pure ()
}

private def origins : IO Unit := do
  let requests ← IO.mkRef (#[] : Array String)
  let http := mock fun req => do
    requests.modify (·.push req.url)
    return .ok { status := 200 }
  for endpoint in ["http://storage.test", "http://127.0.0.1:9000", "https://user@storage.test",
      "https://storage.test/sub", "https://storage.test/", "https://storage.test?q",
      "https://storage.test#", "https://storage.test#section"] do
    let blobs := BlobStore.s3 http { config with endpoint }
    check (!(← (blobs.put "item.txt" "text/plain" "data".toUTF8).toBaseIO).isOk) s!"accepted untrusted endpoint {endpoint}"
  check (← requests.get).isEmpty "sent bytes to an invalid origin"
  for pathStyle in [true, false] do
    let blobs := BlobStore.s3 http {
      config with endpoint := "https://storage.test:9000", keyPrefix := "a b", pathStyle
    }
    blobs.put "item+.txt" "text/plain" "data".toUTF8
  check ((← requests.get) == #[
    "https://storage.test:9000/lip-test/a%20b/item%2B.txt",
    "https://lip-test.storage.test:9000/a%20b/item%2B.txt"
  ]) "unexpected S3 path or host"

private def owner : User := { id := 1, email := "owner@example.test", fullName := "Owner" }
private def other : User := { id := 2, email := "other@example.test", fullName := "Other" }
private def upload : Upload := {
  id := 1, ownerId := owner.id, path := "/user_uploads/1/item.txt"
  fileName := "item.txt", contentType := "text/plain", size := 4, timestamp := 1
}

private def withUpload (databaseUrl : String) (test : Store → IO Unit) : IO Unit := do
  let store ← Store.open databaseUrl { users := #[owner, other], uploads := #[upload], nextUploadId := 2 }
  try test store finally
    store.close
    Lip.Test.resetLipTables databaseUrl

private def checkFailedDelete (store : Store) (result : ApiResult) : IO Unit := do
  let .error err := result | throw (IO.userError "reported success on storage failure")
  check (err.status == 503 && err.code == "ATTACHMENT_DELETE_FAILED") "wrong deletion error"
  check ((← store.read).uploads == #[upload]) "lost attachment metadata after failed deletion"
  let listed ← Files.attachmentList store owner
  let some #[item] := jget (α := Array Lean.Json) listed "attachments"
    | throw (IO.userError "owner lost retry entry")
  check (jget item "id" == some upload.id && jget item "deletion_pending" == some true &&
    (jget (α := String) item "path_id").isNone) "pending entry exposed a path or lost its retry ID"

private def localDeletion (store : Store) : IO Unit := IO.FS.withTempDir fun root => do
  let blobs := BlobStore.localFs root
  blobs.delete "absent.txt"
  blobs.put "item.txt" "text/plain" "data".toUTF8
  let remove := Files.removeAttachment store blobs owner upload.id
  -- No search permission: even a preflight stat would fail here.
  IO.setAccessRights root {}
  try
    checkFailedDelete store (← remove)
  finally
    IO.setAccessRights root { user := { read := true, write := true, execution := true } }
  check ((← blobs.get "item.txt") == some "data".toUTF8) "failed unlink lost the file"
  check ((← Files.download store blobs owner "item.txt").status == 404) "pending file was downloadable"
  let .error err ← Files.removeAttachment store blobs other upload.id
    | throw (IO.userError "non-owner could retry deletion")
  check (err.status == 404 && err.code == "NOT_FOUND" && err.msg == "Attachment not found")
    "wrong non-owner rejection"
  check (← remove).isOk "retry after restoring permissions failed"
  check ((← blobs.get "item.txt").isNone && (← store.read).uploads.isEmpty) "local retry did not finish"
  blobs.delete "item.txt"

private def waitFor (task : Task α) (label : String) : IO α := do
  for _ in [:500] do
    if (← IO.getTaskState task) == .finished then return ← IO.wait task
    IO.sleep 10
  throw (IO.userError label)

private def checkUnavailable (op : String) (result : Option ApiResult) : IO Unit := do
  let some (.error err) := result | throw (IO.userError s!"{op} accepted an unavailable upload")
  check (err.status == 400 && err.msg == "Attachment is unavailable") s!"wrong {op} error: {err.msg}"

private def site := "https://chat.example.test"
private def encodedHostLinks :=
  ["%63hat.example.test", "chat%E3%80%82example.test", "chat%EF%BC%8Eexample.test",
    "chat%EF%BD%A1example.test"].map fun host => s!"(https://{host}{upload.path})"
private def labelledLink := "[See /user_uploads/1/item.txt](/user_uploads/1/item.txt)"

private def checkRejectedReference (store : Store) (target : String) : IO Unit := do
  let content := ("content", s!"See {target}")
  let params := #[("type", "private"), ("to", "[2]"), content]
  checkUnavailable s!"send {target}" (← Messages.dispatch {
    method := "POST", path := ["messages"], params, origin := some site
  } store owner)
  checkUnavailable s!"edit {target}" (← Messages.dispatch {
    method := "PATCH", path := ["messages", "1"], params := #[content], origin := some site
  } store owner)
  checkUnavailable s!"schedule {target}" (← Scheduled.dispatch {
    method := "POST", path := ["scheduled_messages"], origin := some site
    params := params.push ("scheduled_delivery_timestamp", toString ((← unixSeconds) + 60))
  } store owner)
  checkUnavailable s!"scheduled edit {target}" (← Scheduled.dispatch {
    method := "PATCH", path := ["scheduled_messages", "1"], params := #[content], origin := some site
  } store owner)

private def checkRejectedReferences (store : Store) : IO Unit := do
  let before ← store.read
  let url := site ++ upload.path
  for reference in encodedHostLinks ++ [labelledLink, s!"({url})", s!"[{url}]", s!"<{url}>",
      s!"\"{url}\"", s!"'{url}'", s!"**{url}**", s!"prefix:{url}."] do
    checkRejectedReference store reference
  for target in [upload.path, "/user%5Fuploads/1/item.txt", "/user_uploads/1/%69tem%2Etxt",
      "/user_uploads/1/%2e/item.txt", "/user_uploads/1/a/%2e%2e/item.txt",
      "/a/../user_uploads/1/./item.txt", site ++ "/a/%2E./user_uploads/1/item.txt",
      site ++ upload.path ++ "?download=1#page", "https://CHAT.example.test:443/user%5fuploads//%31/item.txt/"] do
    checkRejectedReference store s!"[file]({target})"
  let after ← store.read
  check (after.messages == before.messages && after.scheduledMessages == before.scheduledMessages)
    "a rejected upload reference persisted"

private def retryDeletion (store : Store) : IO Unit := do
  let external := "[host](https://chat.example.test.other/user_uploads/1/missing.txt) " ++
    "[port](https://chat.example.test:8443/user_uploads/1/missing.txt) " ++
    "[scheme](http://chat.example.test/user%5Fuploads/1/missing.txt) " ++
    "[outside](/user_uploads/%2E%2e/elsewhere) `(https://chat.example.test/user_uploads/1/missing.txt)`"
  let params := #[("type", "private"), ("to", "[2]"), ("content", external)]
  let some (.ok _) ← Messages.dispatch {
    method := "POST", path := ["messages"], params, origin := some site
  } store owner | throw (IO.userError "treated an external URL as a local upload")
  let some (.ok _) ← Scheduled.dispatch {
    method := "POST", path := ["scheduled_messages"]
    params := params.push ("scheduled_delivery_timestamp", toString ((← unixSeconds) + 60))
  } store owner | throw (IO.userError "could not create scheduled message for editing")
  for content in encodedHostLinks ++ [labelledLink, "/user_uploads/1/missing.txt"] do
    let some (.ok _) ← Messages.dispatch {
      method := "POST", path := ["messages"], origin := some site
      params := #[("type", "private"), ("to", "[2]"), ("content", content)]
    } store owner | throw (IO.userError s!"rejected valid message content {content}")
  let started ← IO.Promise.new
  let resumeDelete ← IO.Promise.new
  let _ ← store.register owner.id "owner"
  let attempts ← IO.mkRef 0
  let http := mock fun req => do
    check (req.method == "DELETE" && req.url == config.endpoint ++ "/lip-test/item.txt") "wrong DELETE"
    attempts.modify (· + 1)
    match ← attempts.get with
    | 1 =>
      started.resolve ()
      let _ ← IO.wait resumeDelete.result!
      return .error .timeout
    | 2 => return .ok { status := 503 }
    | 3 => return .ok { status := 202 }
    | _ => return .ok { status := 204 }
  let blobs := BlobStore.s3 http config
  let remove := Files.removeAttachment store blobs owner upload.id
  let first ← IO.asTask remove
  try
    let _ ← waitFor started.result! "S3 deletion did not start"
    let concurrent ← IO.asTask do
      let .ok id ← store.withTx (fun db => do return .ok (← Db.allocMessageId db))
        | throw (IO.userError "concurrent write rejected")
      let (snapshot, _) ← store.register owner.id "during-delete"
      check (snapshot.nextMessageId == id + 1) "registration missed the concurrent write"
      check ((← store.withReadIO (Db.getUploadByPath · upload.path)).isNone)
        "in-flight file was still available"
      checkRejectedReferences store
    IO.ofExcept (← waitFor concurrent "S3 deletion blocked writes or queue registration")
  finally
    resumeDelete.resolve ()
  checkFailedDelete store (← IO.ofExcept (← IO.wait first))
  checkRejectedReferences store
  for _ in [:2] do
    checkFailedDelete store (← remove)
    let .ok events ← store.poll owner.id "owner" (-1) | throw (IO.userError "could not read events")
    check events.isEmpty "announced deletion before storage confirmed it"
  check (← remove).isOk "confirmed deletion failed"
  check ((← attempts.get) == 4 && (← store.read).uploads.isEmpty) "deletion retry did not finish"
  checkRejectedReferences store
  for queueId in ["owner", "during-delete"] do
    let .ok events ← store.poll owner.id queueId (-1) | throw (IO.userError "missing events")
    check (events.size == 1 && jget events[0]! "op" == some "remove") s!"wrong removal events for {queueId}"

def main (args : List String) : IO Unit := do
  signatures
  origins
  let url ← Lip.Test.parseDatabaseUrl args
  withUpload url localDeletion
  withUpload url retryDeletion
  IO.println "Lip S3 signatures, origin checks and local and S3 attachment deletion passed"
