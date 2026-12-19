import Lip.Channels
import Lip.Scheduled
import Lip.Users
import Test.PgHelper

open Lip Std.Async
open Lean (Json toJson)

private def check (condition : Bool) (message : String) : IO Unit :=
  unless condition do throw (IO.userError message)

private def unwrap (result : Except ApiError α) : IO α :=
  IO.ofExcept (result.mapError fun err => IO.userError s!"{err.status} {err.msg}")

private def expectApiError (result : Except ApiError α) (expected : ApiError) : IO Unit := do
  let .error err := result | throw (IO.userError s!"Expected {repr expected}, got success")
  check (err.status == expected.status && err.code == expected.code && err.msg == expected.msg)
    s!"Expected {repr expected}, got {repr err}"

private def expectIOError (result : Except IO.Error α) (expected : String) : IO Unit := do
  let .error err := result | throw (IO.userError s!"Expected {expected}, got success")
  check (err.toString == expected) s!"Expected {expected}, got {err}"

private def dispatch (action : IO (Option ApiResult)) : IO ApiResult := do
  let some result ← action | throw (IO.userError "Unhandled test request")
  return result

private def owner : User := { id := 1, email := "a@example.test", fullName := "A", role := 100 }
private def member : User := { id := 2, email := "b@example.test", fullName := "B" }
private def initial : ChatState := {
  users := #[owner, member], nextUserId := 3
  channels := #[{ id := 1, name := "private", creatorId := 1, subscribers := #[1, 2], isPrivate := true }]
  nextChannelId := 2
}

private def message (store : Store) (user : User) (method : String) (path : List String)
    (params : Array (String × String) := #[]) : IO ApiResult :=
  dispatch (Messages.dispatch { method, path, params } store user)

private def send (store : Store) (user : User) (content : String) : IO ApiResult :=
  message store user "POST" ["messages"] #[("type", "stream"), ("to", "1"), ("content", content)]

private def star (store : Store) (user : User) (id : Nat) : IO ApiResult :=
  message store user "POST" ["messages", "flags"]
    #[("messages", (toJson #[id]).compress), ("op", "add"), ("flag", "starred")]

-- Issue the competing operations from independent workers, joining both before inspecting state.
private def together (left : IO α) (right : IO β) : IO (α × β) := do
  let a ← IO.asTask left
  let b ← IO.asTask right
  let first ← IO.wait a
  let second ← IO.wait b
  return (← IO.ofExcept first, ← IO.ofExcept second)

-- Pause both readers before their first application SELECT. The writer must
-- finish while they wait, and neither pinned snapshot may see its commit.
private def revisions (store : Store) : IO Unit := do
  let ready ← IO.Promise.new
  let installed ← IO.Promise.new
  let resumeRead ← IO.Promise.new
  let reader ← IO.asTask <| store.withSnapshotRead fun db rev => do
    ready.resolve ()
    let _ ← await resumeRead.result?
    return .ok (rev, ← Db.getMessageById db 1)
  let registration ← IO.asTask <| store.registerWith owner.id "snapshot" {} fun db => do
    installed.resolve ()
    let _ ← await resumeRead.result?
    return .ok (← Db.getMessageById db 1)
  try
    let _ ← IO.wait ready.result!
    let _ ← IO.wait installed.result!
    discard <| unwrap (← send store owner "first")
  finally
    resumeRead.resolve ()
  let (before, old) ← unwrap (← IO.ofExcept (← IO.wait reader))
  let (registered, cursor, baseline) ← unwrap (← IO.ofExcept (← IO.wait registration))
  check (before == 0 && baseline == before && old.isNone && registered.isNone)
    "snapshot revision did not match pinned database state"
  let events ← unwrap (← store.poll owner.id "snapshot" cursor)
  check (events.size == 1 && jget events[0]! "rev" == some (before + 1)) "registration missed a commit"
  expectApiError (← store.withTx (α := Unit) fun _ => do return .error .unauthorized) .unauthorized
  let (after, row) ← unwrap (← store.withSnapshotRead fun db rev => do
    return .ok (rev, ← Db.getMessageById db 1))
  check (after == before + 1 && row.any (·.content == "first")) "rollback advanced revision or read missed write"

private def messageIsolation (store : Store) : IO Unit := do
  discard <| unwrap (← send store owner "original")
  let edit := message store owner "PATCH" ["messages", "1"] #[("content", "edited")]
  let (edited, (a, b)) ← together edit (together (star store owner 1) (star store member 1))
  for result in [edited, a, b] do discard <| unwrap result
  let some saved := (← store.read).message? 1 | throw (IO.userError "lost message")
  check (saved.content == "edited" && (saved.flagsFor 1).contains "starred" &&
    (saved.flagsFor 2).contains "starred") "concurrent edits or flags overwrote each other"
  let (deleted, flagged) ← together (message store owner "DELETE" ["messages", "1"])
    (message store member "POST" ["messages", "flags"]
      #[("messages", "[1]"), ("op", "add"), ("flag", "read")])
  discard <| unwrap deleted
  discard <| unwrap flagged
  check ((← store.read).message? 1).isNone "a flag write resurrected a deleted message"

private def privateChannel (store : Store) : IO Unit := do
  let ready ← IO.Promise.new
  let resumeRead ← IO.Promise.new
  -- Pause between the membership check and fetching history. Other readers and
  -- the writer must progress while this reader holds its original snapshot.
  let reader ← IO.asTask <| store.withReadIO fun db => do
    let state ← Db.loadCoreContext db member.id
    ready.resolve ()
    let _ ← await resumeRead.result?
    let messages ← Db.listMessagesByChannel db 1
    return messages.filter (state.canReadMessage member.id)
  try
    let _ ← IO.wait ready.result!
    let remove := dispatch <| Channels.dispatch {
      method := "DELETE", path := ["users", "me", "subscriptions"]
      params := #[("subscriptions", "[\"private\"]"), ("principals", "[2]")]
    } store owner
    let rename := dispatch <| Channels.dispatch {
      method := "PATCH", path := ["streams", "1"], params := #[("description", "edited")]
    } store owner
    let (removed, edited) ← together remove rename
    discard <| unwrap removed
    discard <| unwrap edited
    let some channel := (← store.read).channel? 1 | throw (IO.userError "missing channel")
    check (!channel.subscribers.contains member.id && channel.description == "edited")
      "private channel edit and removal lost an update"
    let _ ← store.register member.id "removed"
    discard <| unwrap (← send store owner "after removal")
    expectApiError (← send store member "forbidden") (.badRequest "Invalid channel")
    check (← unwrap (← store.poll member.id "removed" (-1))).isEmpty "private delivery after removal"
  finally
    resumeRead.resolve ()
  check (← IO.ofExcept (← IO.wait reader)).isEmpty "stale membership exposed messages posted after removal"

private def passwords (store : Store) : IO Unit := do
  let u ← unwrap (← Auth.addUser store none "password@example.test" "C" "first-pass")
  let keep ← unwrap (← Auth.createSession store u)
  let old ← unwrap (← Auth.createSession store u)
  let (change, racingLogin) ← together
    (Auth.changePassword store u (some keep) "first-pass" "second-pass")
    (Auth.createSession store u)
  discard <| unwrap change
  let sessions := (← store.read).sessions.filter (·.userId == u.id)
  check (sessions == #[keep] && !sessions.contains old) "password change did not revoke old sessions"
  match racingLogin with
  | .ok racing => check (!sessions.contains racing) "login with an old hash survived password change"
  | .error _ => expectApiError racingLogin .unauthorized
  expectApiError (← Auth.createSession store u) .unauthorized

private def scheduled (store : Store) : IO Unit := do
  let now ← unixSeconds
  discard <| unwrap (← store.withTx fun db => do
    let id ← Db.allocScheduledMessageId db
    Db.upsertScheduledMessage db {
      id, userId := owner.id, recipient := .channel 1, topic := "today", content := "cancel me", deliveryAt := now
    }
    return .ok ())
  let cancel := dispatch <| Scheduled.dispatch {
    method := "DELETE", path := ["scheduled_messages", "1"]
  } store owner
  let (result, _) ← together cancel (Scheduled.runDue store)
  Scheduled.runDue store
  let state ← store.read
  let sent := state.messages.filter (·.content == "cancel me")
  check state.scheduledMessages.isEmpty "scheduled delivery remained pending"
  match result with
  | .ok _ => check sent.isEmpty "successfully cancelled message was delivered"
  | .error _ =>
    expectApiError result (.notFound "Scheduled message does not exist")
    check (sent.size == 1) "delivery must win exactly once before cancellation"

private def owners (store : Store) : IO Unit := do
  let presence ← Std.Mutex.new (0, {})
  let change (actor : User) (id role : Nat) := dispatch <| Users.dispatch {
    method := "PATCH", path := ["users", toString id], params := #[("role", toString role)]
  } store presence (Json.mkObj []) actor
  let tooLarge := 2^64 + owner.id
  check ((Db.toInt64? (2^63 - 1)) == some Int64.maxValue && (Db.toInt64? (2^63)).isNone)
    "incorrect PostgreSQL BIGINT bounds"
  check (← store.withReadIO (Db.getUserById · tooLarge)).isNone "oversized ID resolved to owner"
  expectApiError (← change owner tooLarge 400) (.notFound "User not found")
  expectApiError (← star store owner tooLarge) (.badRequest "Database value out of range")
  discard <| unwrap (← change owner member.id 100)
  let (a, b) ← together (change owner owner.id 400) (change member member.id 400)
  let rejected := if a.isOk then b else a
  expectApiError rejected (.badRequest "The organization must have an active owner")
  check (a.isOk || b.isOk) "both owner demotions failed"
  let owners := (← store.read).users.filter (fun u => u.active && u.role == 100)
  check (owners.size == 1) "concurrent demotions left the organization without an owner"

private def competingStartup (url : String) (_store : Store) : IO Unit := do
  -- The initial migration would recreate this index even on an existing schema.
  discard <| Lip.Test.queryRawSql url "DROP INDEX lip.messages_sender_id_idx"
  try
    let competing ← (Store.open url).toBaseIO
    if let .ok other := competing then other.close
    expectIOError competing "The Lip database is already open by another process"
    let #[rows] ← Lip.Test.queryRawSql url "SELECT to_regclass('lip.messages_sender_id_idx') IS NULL"
      | throw (IO.userError "missing index check")
    check ((rows.get (α := Bool) 0 0).toOption == some true) "competing startup ran migrations"
  finally
    discard <| Lip.Test.queryRawSql url "CREATE INDEX IF NOT EXISTS messages_sender_id_idx ON lip.messages(sender_id)"

private def rollbackFailure (store : Store) : IO Unit := do
  for queueId in ["api-error", "exception"] do
    let result ← (store.registerWith (α := Unit) owner.id queueId {} fun db => do
      discard <| unwrap (← store.poll owner.id queueId (-1))
      db.raw.close
      if queueId == "exception" then throw (IO.userError "snapshot load failed")
      return .error (.badRequest "snapshot load failed")).toBaseIO
    expectIOError result "Could not roll back Lip transaction: connection is closed"
    expectApiError (← store.poll owner.id queueId (-1))
      { status := 400, code := "BAD_EVENT_QUEUE_ID", msg := s!"Bad event queue ID: {queueId}" }

private def readOnly (url : String) (_store : Store) : IO Unit := do
  let readOnly ← Store.open url (exclusiveLock := false)
  try
    check ((← readOnly.read).users == initial.users) "read-only CLI access failed"
    let users ← unwrap (← readOnly.withSnapshotRead fun db _ => do return .ok (← Db.loadFullChatState db).users)
    check (users == initial.users) "read-only CLI snapshot failed"
    let write ← (readOnly.withTx fun db => do return .ok (← Db.allocMessageId db)).toBaseIO
    expectIOError write "Lip database is open read-only"
  finally
    readOnly.close

private def lockLoss (url : String) (store : Store) : IO Unit := do
  let before := (← store.read).nextMessageId
  let _ ← store.register owner.id "lock"
  let ready ← IO.Promise.new
  let resumeWrite ← IO.Promise.new
  let inFlight ← IO.asTask <| store.withEventTx fun db => do
    let id ← Db.allocMessageId db
    ready.resolve ()
    let _ ← await resumeWrite.result?
    return .ok (id, #[{ data := Json.mkObj [("type", toJson "write")] }])
  try
    let _ ← IO.wait ready.result!
    let results ← Lip.Test.queryRawSql url
      "SELECT pg_terminate_backend(pid, 5000) FROM pg_locks WHERE locktype = 'advisory'
       AND objid = 76697021 AND granted AND database = (SELECT oid FROM pg_database WHERE datname = current_database())"
    let some rows := results[0]? | throw (IO.userError "missing lock owner")
    check (rows.rows.size == 1 && (rows.get (α := Bool) 0 0).toOption == some true)
      "did not terminate lock-owning connection"
  finally
    resumeWrite.resolve ()
  expectIOError (← IO.wait inFlight) "Could not roll back Lip transaction: connection is closed"
  check (← unwrap (← store.poll owner.id "lock" (-1))).isEmpty "published a failed write"
  let replacement ← Store.open url
  try
    let retried ← (store.withTx fun db => do return .ok (← Db.allocMessageId db)).toBaseIO
    expectIOError retried "Could not begin Lip transaction: connection is closed"
    check ((← replacement.read).nextMessageId == before) "former owner committed after lock loss"
    check ((← unwrap (← replacement.withTx fun db => do return .ok (← Db.allocMessageId db))) == before)
      "new lock owner could not write"
    let lost := "Lip database writer no longer holds the advisory lock"
    expectIOError (← (store.register owner.id "stale").toBaseIO) lost
    expectApiError (← store.poll owner.id "stale" (-1))
      { status := 400, code := "BAD_EVENT_QUEUE_ID", msg := "Bad event queue ID: stale" }
    expectIOError (← (store.withSnapshotRead fun db rev => do
      return .ok (rev, (← Db.loadFullChatState db).nextMessageId)).toBaseIO) lost
    -- A live connection without the session lock must fail the same check.
    discard <| unwrap (← replacement.withTx fun db => do
      if let .error err ← db.raw.exec "SELECT pg_advisory_unlock_all()" then throw (IO.userError s!"{err}")
      return .ok ())
    expectIOError (← (replacement.withSnapshotRead fun _ rev => pure (.ok rev)).toBaseIO) lost
  finally
    replacement.close

private def eventBytes : IO Unit := do
  let bus ← EventBus.create
  let payload := String.ofList (List.replicate 550000 'é') ++ String.ofList (List.replicate 550000 '\n')
  let event (body : String) : PendingEvent := { data := Json.mkObj [("body", toJson body)] }
  bus.install owner.id "pages"
  bus.publish (Array.replicate 3 (event payload))
  for cursor in [(-1 : Int), -1, 0, 1] do
    let page ← unwrap (← bus.poll owner.id "pages" cursor)
    check (page.size == 1 && jget page[0]! "id" == some (cursor + 1) &&
      (ok [("events", toJson page)]).compress.utf8ByteSize <= 4 * 1024 * 1024)
      "poll split, replay or acknowledgement lost a serialized event"
  -- Acknowledging two events freed room for two more.
  bus.publish (Array.replicate 2 (event payload))
  check ((← unwrap (← bus.poll owner.id "pages" 2)).size == 1) "acknowledged bytes still buffered"
  bus.install owner.id "oversize"
  let waiting ← unwrap (← bus.pollReady owner.id "oversize" (-1))
  bus.publish #[event (payload ++ payload)]
  check ((← IO.getTaskState waiting.changed) == .finished) "oversized event left a long poll asleep"
  expectApiError (← bus.poll owner.id "oversize" (-1))
    { status := 400, code := "BAD_EVENT_QUEUE_ID", msg := "Bad event queue ID: oversize" }

private def withStore (url : String) (test : Store → IO Unit) : IO Unit := do
  let store ← Store.open url initial
  try
    test store
  finally
    store.close
    Lip.Test.resetLipTables url

def main (args : List String) : IO Unit := do
  let url ← Lip.Test.parseDatabaseUrl args
  eventBytes
  withStore url (competingStartup url)
  withStore url rollbackFailure
  withStore url revisions
  withStore url messageIsolation
  withStore url privateChannel
  withStore url passwords
  withStore url scheduled
  withStore url owners
  withStore url (readOnly url)
  withStore url (lockLoss url)
  IO.println "Lip concurrent PostgreSQL transactions and lock loss passed"
