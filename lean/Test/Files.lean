import Lip.Files
import Lip.Messages
import Lip.Scheduled
import LipDb.Migrations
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

private def multipart : IO Unit := do
  let parseHeader := fun params => Files.multipartBoundary ("multipart/form-data; " ++ params)
  for (params, boundary) in [("Boundary=\"a:b\"", "a:b"), ("boundary=\"a b\"", "a b"),
      ("charset=utf-8; BOUNDARY=AbC", "AbC"), ("x=\"a;\\\"b\\\\c\"; boundary=abc", "abc")] do
    check (parseHeader params == some boundary) s!"rejected valid parameters {params}"
  for params in ["boundary=a:b", "boundary=a b", "boundary=\"abc \"", "boundary=\"abc",
      "boundary=\"abc\"extra", "boundary=", "boundary=abc; BOUNDARY=abc", "boundary=a; bad",
      "x=y; X=z; boundary=a", "boundary=a; x=\"unterminated", "boundary=a;"] do
    check (parseHeader params).isNone s!"accepted malformed parameters {params}"
  let header := "--bndry\r\nContent-Disposition: form-data; name=\"file\"; filename=\"item.txt\"\r\n\r\n"
  let complete := header ++ "hello\r\n--bndry--"
  for preamble in ["intro\r\n", "--bndryX\r\nnotes\r\n", "one\r\n--bndry-\r\n"] do
    let some file := Files.findFile (preamble ++ complete).toUTF8 "bndry"
      | throw (IO.userError "legal preamble rejected")
    check (file.bytes == "hello".toUTF8) "preamble changed file"
  for invalid in ["junk", "junk\n", "--bndry--\r\n"] do
    check (Files.findFile (invalid ++ complete).toUTF8 "bndry").isNone "invalid opening accepted"
  let quoted := fun b => Files.multipartBoundary s!"multipart/form-data; boundary=\"{b}\""
  let limit := String.ofList (List.replicate 70 'a')
  for b in ["", "abc ", "a@b", "a\tb", "é", "bad!", limit ++ "a"] do
    check (quoted b).isNone s!"accepted invalid quoted boundary {b}"
    check (Files.findFile (complete.replace "bndry" b).toUTF8 b).isNone "invalid boundary parsed"
  for b in ["a", "a b'()+_,-./:=?", limit] do
    check (quoted b == some b && (Files.findFile (complete.replace "bndry" b).toUTF8 b).isSome)
      "valid quoted boundary rejected"
  let parse := fun body => Files.findFile (header ++ body).toUTF8 "bndry"
  for payload in ["hello\r\n--bndryX\r\nworld", "one\r\n--bnd\r\ntwo", "a\r\n--bndry--X\r\nb",
      "\r\n--bndry-\r\n", "a\r\n--bndry \tb"] do
    for suffix in ["--", "--\r\n", "-- \t\r\nepilogue",
        " \t\r\nContent-Disposition: form-data; name=\"note\"\r\n\r\nvalue\r\n--bndry--"] do
      let some file := parse (payload ++ "\r\n--bndry" ++ suffix)
        | throw (IO.userError "valid multipart rejected")
      check (file.bytes == payload.toUTF8) "partial boundary truncated payload"
  for suffix in ["", "-", "--X", "--\r", "\r\n", "\r\nContent-Disposition: form-data; name=\"n\"\r\n\r\nvalue"] do
    check (parse ("hello\r\n--bndry" ++ suffix)).isNone "accepted missing or incomplete multipart close"

private def committedUpload (url : String) (store : Store) : IO Unit := IO.FS.withTempDir fun root => do
  let blobs := BlobStore.localFs root
  let bytes := "data".toUTF8
  let key := "committed.txt"
  let record : IO (Except IO.Error ApiResult) := do
    let .ok () ← store.withTx (fun db => do
      Db.upsertUpload db { upload with id := ← Db.allocUploadId db, fileName := key, path := "/user_uploads/1/" ++ key }
      return .ok ()) | throw (IO.userError "upload transaction rejected")
    throw (IO.userError "lost commit acknowledgement")
  check (!(← (Files.persistBlob blobs key "text/plain" bytes record).toBaseIO).isOk) "lost commit error"
  let reply ← Files.download store blobs owner key
  check (reply.status == 200 && reply.body == bytes) "committed upload lost its backing blob"
  let rejected ← Files.persistBlob blobs "rejected.txt" "text/plain" bytes do
    store.withEventTxResult fun _ => pure (.error ApiError.unauthorized)
  check (!rejected.isOk && (← blobs.get "rejected.txt").isNone) "rollback left an orphan"
  let before ← store.read
  let failed := Files.persistBlob blobs "duplicate.txt" "text/plain" bytes do
    store.withEventTxResult fun db => do
      -- A distinct ID with the existing path violates the real SQL unique constraint.
      Db.upsertUpload db { upload with id := ← Db.allocUploadId db }
      return .ok (ok [], #[])
  let .error err ← failed.toBaseIO | throw (IO.userError "duplicate upload succeeded")
  check (err.toString.contains "uploads_path_key" && (← blobs.get "duplicate.txt").isNone &&
    (← store.read).nextUploadId == before.nextUploadId) "SQL rollback leaked blob or allocation"

  -- A deferred constraint errors during COMMIT, beyond the rollback handler.
  discard <| Lip.Test.queryRawSql url
    "ALTER TABLE lip.uploads ADD CONSTRAINT check_at_commit UNIQUE (file_name) DEFERRABLE INITIALLY DEFERRED"
  try
    let uncertain := Files.persistBlob blobs "deferred.txt" "text/plain" bytes do
      store.withEventTxResult fun db => do
        Db.upsertUpload db { upload with id := ← Db.allocUploadId db, path := "/user_uploads/1/deferred.txt" }
        return .ok (ok [], #[])
    let .error err ← uncertain.toBaseIO | throw (IO.userError "deferred constraint succeeded")
    check (err.toString.contains "Could not commit Lip transaction" && err.toString.contains "check_at_commit" &&
      (← blobs.get "deferred.txt") == some bytes) "COMMIT failure unlinked blob"
  finally
    discard <| Lip.Test.queryRawSql url "ALTER TABLE lip.uploads DROP CONSTRAINT check_at_commit"

private def uploadWithoutWriter (url : String) : IO Unit := IO.FS.withTempDir fun root => do
  let blobs := BlobStore.localFs root
  for exclusive in [true, false] do
    let store ← Store.open url (exclusiveLock := exclusive) (seedIfEmpty := false)
    if exclusive then store.close
    try
      let key := if exclusive then "closed.txt" else "readonly.txt"
      let written ← IO.mkRef false
      let save := Files.persistBlob blobs key "text/plain" "data".toUTF8 do
        written.set ((← blobs.get key) == some "data".toUTF8)
        store.withEventTxResult fun _ => pure (.ok (ok [], #[]))
      let result ← save.toBaseIO
      check ((← written.get) && !result.isOk && (← blobs.get key).isNone) s!"startup failure leaked {key}"
    finally
      if !exclusive then store.close

private def encodedAttachment (store : Store) : IO Unit := IO.FS.withTempDir fun root => do
  let blobs := BlobStore.localFs root
  blobs.put "item.txt" "text/plain" "data".toUTF8
  let stranger : User := { id := 3, email := "third@example.test", fullName := "Third" }
  let .ok () ← store.withTx (fun db => do Db.upsertUser db stranger; return .ok ())
    | throw (IO.userError "third user missing")
  let some (.ok _) ← Messages.dispatch {
    method := "POST", path := ["messages"], origin := some site
    params := #[("type", "private"), ("to", "[2]"), ("content", "[link](/user_uploads/1/%69tem%2Etxt)")]
  } store owner | throw (IO.userError "encoded reference rejected")
  check ((← Files.download store blobs other "item.txt").body == "data".toUTF8) "recipient lost encoded attachment"
  check ((← Files.download store blobs stranger "item.txt").status == 404) "private attachment exposed"
  let some (.ok _) ← Messages.dispatch {
    method := "PATCH", path := ["messages", "1"], origin := some site
    params := #[("content", "[external](https://other.example.test/user_uploads/1/item.txt)")]
  } store owner | throw (IO.userError "attachment edit rejected")
  check ((← Files.download store blobs other "item.txt").status == 404) "stale or external link granted access"

private def deferredDelivery (url : String) : IO Unit := IO.FS.withTempDir fun root => do
  let blobs := BlobStore.localFs root
  blobs.put "item.txt" "text/plain" "data".toUTF8
  let stranger : User := { id := 3, email := "third@example.test", fullName := "Third" }
  let link := "[file](https://chat.example.test/user_uploads/1/%69tem%2Etxt)"
  let store ← Store.open url { users := #[owner, other, stranger], uploads := #[upload] }
  try
    let now ← unixSeconds
    let .ok () ← store.withTx (fun db => do
      Db.upsertScheduledMessage db {
        id := ← Db.allocScheduledMessageId db, userId := owner.id, recipient := .direct #[1, 2]
        topic := "", deliveryAt := now, content := link }
      return .ok ()) | throw (IO.userError "could not schedule originless upload")
    Scheduled.runDue store
    let some (.ok _) ← Messages.dispatch {
      method := "POST", path := ["messages"]
      params := #[("type", "private"), ("to", "[1]"), ("content", "plain")]
    } store owner | throw (IO.userError "could not seed attachment edit")
    let some (.ok _) ← Messages.dispatch {
      method := "PATCH", path := ["messages", "2"], params := #[("content", link)]
    } store owner | throw (IO.userError "could not edit originless upload")
    check ((← store.withReadIO (Db.listMissingAttachmentPaths · 0)) == #[(1, link), (2, link)])
      "originless delivery or edit finalized deferred paths"
    check ((← Files.download store blobs other "item.txt").status == 404) "originless delivery guessed an origin"
  finally store.close
  let mut firstVersion := ""
  for restart in [false, true] do
    let store ← Store.open url (origin := some site)
    try
      let #[rows] ← Lip.Test.queryRawSql url
        "SELECT count(*) FILTER (WHERE attachment_paths = jsonb_build_array('/user_uploads/1/item.txt')) = 2,
           string_agg(xmin::text, ',' ORDER BY id) FROM lip.messages"
        | throw (IO.userError "missing delivery backfill")
      check ((rows.get (α := Bool) 0 0).toOption == some true) "incorrect deferred paths"
      let .ok version := rows.get (α := String) 0 1 | throw (IO.userError "missing delivery versions")
      if restart then check (version == firstVersion) "restart rewrote resolved paths"
      firstVersion := version
      let reply ← Files.download store blobs other "item.txt"
      check (reply.status == 200 && reply.body == "data".toUTF8) "scheduled recipient lost download"
      check ((← Files.download store blobs stranger "item.txt").status == 404) "scheduled DM exposed"
    finally store.close

private def upgradeAttachments (databaseUrl : String) : IO Unit := IO.FS.withTempDir fun root => do
  let url := databaseUrl.replace "/postgres?" "/lip_upgrade?"
  check (url != databaseUrl) "expected the pg_live_test postgres URL"
  discard <| Lip.Test.queryRawSql databaseUrl "CREATE DATABASE lip_upgrade TEMPLATE template0"
  try
    for sql in LipDb.Migrations.allSql.extract 0 4 do
      discard <| Lip.Test.queryRawSql url sql
    discard <| Lip.Test.queryRawSql url
      "INSERT INTO lip.realm (id, realm_name, next_message_id) VALUES (1, 'Upgrade', 202);
       INSERT INTO lip.users (id, email, full_name) VALUES
         (1, 'owner@example.test', 'Owner'), (2, 'other@example.test', 'Other'), (3, 'third@example.test', 'Third');
       INSERT INTO lip.uploads (id, owner_id, path, file_name, content_type, size, timestamp)
         VALUES (1, 1, '/user_uploads/1/item.txt', 'item.txt', 'text/plain', 4, 1),
                (2, 1, '/user_uploads/1/local.txt', 'local.txt', 'text/plain', 4, 1);
       INSERT INTO lip.messages (id, sender_id, recipient_kind, direct_user_ids, content, timestamp, rendered_content)
         SELECT i, 1, 'direct', ARRAY[1,2], CASE i
           WHEN 200 THEN '[other](https://example.test/news) [relative](/user_uploads/1/%6Fther%2Etxt)'
           WHEN 201 THEN '[file](https://chat.example.test/user_uploads/1/%69tem%2Etxt) [local](/user_uploads/1/local.txt)'
           ELSE 'plain' END, 1, '<p>legacy</p>'
         FROM generate_series(1,201) i"
    let blobs := BlobStore.localFs root
    blobs.put "item.txt" "text/plain" "data".toUTF8
    blobs.put "local.txt" "text/plain" "data".toUTF8
    let stranger : User := { id := 3, email := "third@example.test", fullName := "Third" }
    -- add-user migrates the schema before serve has supplied an origin.
    let cli ← Store.open url
    try
      let #[rows] ← Lip.Test.queryRawSql url
        "SELECT attachment_paths IS NULL FROM lip.messages WHERE id = 201"
        | throw (IO.userError "missing absolute link")
      check ((rows.get (α := Bool) 0 0).toOption == some true) "originless startup finalized absolute link"
      check ((← Files.download cli blobs other "item.txt").status == 404) "guessed origin granted access"
      check ((← Files.download cli blobs other "local.txt").status == 200) "deferred row lost relative link"
      check ((← Files.download cli blobs stranger "local.txt").status == 404) "deferred row leaked DM"
    finally cli.close
    let mut firstVersion := ""
    for restart in [false, true] do
      let store ← Store.open url (origin := some site)
      try
        let #[rows] ← Lip.Test.queryRawSql url
          "SELECT count(*) = 201 AND count(attachment_paths) = 201 AND
             count(*) FILTER (WHERE attachment_paths = '[]'::jsonb) = 199 AND
             bool_or(id = 200 AND attachment_paths = jsonb_build_array('/user_uploads/1/other.txt')) AND
             bool_or(id = 201 AND attachment_paths = jsonb_build_array('/user_uploads/1/item.txt', '/user_uploads/1/local.txt')),
             string_agg(xmin::text, ',' ORDER BY id) FROM lip.messages"
          | throw (IO.userError "missing upgrade results")
        check ((rows.get (α := Bool) 0 0).toOption == some true) "incomplete attachment backfill"
        let .ok version := rows.get (α := String) 0 1 | throw (IO.userError "missing row versions")
        if restart then check (firstVersion == version) "restart rewrote backfilled messages"
        firstVersion := version
        let reply ← Files.download store blobs other "item.txt"
        check (reply.status == 200 && reply.body == "data".toUTF8) "legacy recipient lost download"
        check ((← Files.download store blobs stranger "item.txt").status == 404) "legacy DM exposed"
        if restart then
          let some (.ok _) ← Messages.dispatch {
            method := "PATCH", path := ["messages", "201"], params := #[("content", "removed")]
          } store owner | throw (IO.userError "legacy edit failed")
          check ((← Files.download store blobs other "item.txt").status == 404) "legacy access survived edit"
      finally store.close
    let finalStore ← Store.open url (origin := some site)
    try
      check (← finalStore.withReadIO (Db.listMissingAttachmentPaths · 0)).isEmpty "restart left NULL paths"
      check ((← Files.download finalStore blobs other "item.txt").status == 404) "restart restored revoked access"
    finally finalStore.close
  finally
    discard <| Lip.Test.queryRawSql databaseUrl "DROP DATABASE lip_upgrade"

def main (args : List String) : IO Unit := do
  signatures
  origins
  let url ← Lip.Test.parseDatabaseUrl args
  multipart
  upgradeAttachments url
  withUpload url (committedUpload url)
  uploadWithoutWriter url
  withUpload url encodedAttachment
  withUpload url localDeletion
  withUpload url retryDeletion
  deferredDelivery url
  IO.println "Lip S3 signatures, origin checks and local and S3 attachment deletion passed"
