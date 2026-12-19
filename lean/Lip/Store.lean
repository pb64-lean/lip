import Lip.AttachmentPaths
import Lip.Db
import Lip.Markdown
import Lip.Model
import LipDb.Migrations
import Std.Data.HashMap
import Std.Sync.Mutex

namespace Lip

open Lean Std.Async System

structure QueueOptions where
  eventTypes : Option (Array String) := none
  accepts : Json → Bool := fun _ => true

structure QueuePoll where
  events : Array Json
  changed : Task (Option Unit)

structure PoolStats where
  configuredSize : Nat
  idle : Nat
  active : Nat
  opening : Nat
  queuedWaiters : Nat
  closed : Bool
  deriving Repr, BEq, Inhabited

private structure QueuedEvent where
  id : Nat
  data : Json
  bytes : Nat

private structure Queue where
  userId : Nat
  options : QueueOptions
  lastPollMs : Nat
  nextEventId : Nat := 0
  events : Array QueuedEvent := #[]
  bufferedBytes : Nat := 0
  changed : IO.Promise Unit

private structure AsyncLock where
  state : Std.Mutex (Bool × Std.Queue (IO.Promise Unit))

private def AsyncLock.new : IO AsyncLock :=
  return { state := ← Std.Mutex.new (false, ∅) }

private def AsyncLock.withLock (lock : AsyncLock) (action : Async α) : Async α := do
  let waiter? ← lock.state.atomically do
    let (held, waiters) ← get
    if !held then
      set (true, waiters)
      return none
    else
      let p ← IO.Promise.new
      set (true, waiters.enqueue p)
      return some p
  if let some p := waiter? then
    let _ ← await p.result?
  try
    action
  finally
    let next? ← lock.state.atomically do
      let (_, waiters) ← get
      match waiters.dequeue? with
      | some (next, rest) =>
        set (true, rest)
        return some next
      | none =>
        set (false, (∅ : Std.Queue (IO.Promise Unit)))
        return none
    if let some next := next? then
      next.resolve ()

private structure PoolState where
  idle : List DbConn := []
  active : Nat := 0
  opening : Nat := 0
  waiters : Std.Queue (IO.Promise (Except String (Option DbConn))) := ∅
  waiterCount : Nat := 0
  closed : Bool := false

/-- Bounded pool of already-attached `lean-pgx` checked connections.
Each physical session keeps its own prepared-statement cache; broken or non-idle
connections are closed and retired rather than re-attached. -/
structure CheckedPool where
  private config : Pg.ConnectConfig
  private size : Nat
  private state : Std.Mutex PoolState

namespace CheckedPool

private def openChecked (config : Pg.ConnectConfig) : Async DbConn := do
  let raw ← Pg.connect config
  try
    match ← LipDb.attach raw with
    | .ok checked => pure checked
    | .error err => throw (IO.userError s!"Could not attach Lip schema: {err}")
  catch error =>
    try raw.close catch _ => pure ()
    throw error

def create (config : Pg.ConnectConfig) (size : Nat := 8) (initial : List DbConn := []) :
    IO CheckedPool := do
  let size := max 1 size
  return {
    config
    size
    state := ← Std.Mutex.new { idle := initial }
  }

private def openForSlot (pool : CheckedPool) : Async DbConn := do
  try
    let conn ← openChecked pool.config
    let kept ← pool.state.atomically do
      let st ← get
      let opening := st.opening - 1
      if st.closed then
        set { st with opening }
        return false
      else
        set { st with opening, active := st.active + 1 }
        return true
    unless kept do
      try conn.raw.close catch _ => pure ()
      throw (IO.userError "Lip database pool is closed")
    return conn
  catch error =>
    let nextWaiter? ← pool.state.atomically do
      let st ← get
      let opening := st.opening - 1
      if st.closed then
        set { st with opening }
        return none
      else
        match st.waiters.dequeue? with
        | some (w, rest) =>
          set { st with opening := opening + 1, waiters := rest, waiterCount := st.waiterCount - 1 }
          return some w
        | none =>
          set { st with opening }
          return none
    if let some w := nextWaiter? then
      w.resolve (.ok none)
    throw error

private inductive AcquireDecision
  | closed
  | got (conn : DbConn)
  | openNew
  | wait (promise : IO.Promise (Except String (Option DbConn)))

private def acquire (pool : CheckedPool) : Async DbConn := do
  let decision ← pool.state.atomically do
    let st ← get
    if st.closed then
      return AcquireDecision.closed
    match st.idle with
    | conn :: rest =>
      set { st with idle := rest, active := st.active + 1 }
      return AcquireDecision.got conn
    | [] =>
      if st.active + st.opening < pool.size then
        set { st with opening := st.opening + 1 }
        return AcquireDecision.openNew
      else
        let p ← IO.Promise.new
        set { st with waiters := st.waiters.enqueue p, waiterCount := st.waiterCount + 1 }
        return AcquireDecision.wait p
  match decision with
  | .closed => throw (IO.userError "Lip database pool is closed")
  | .got conn => return conn
  | .openNew => openForSlot pool
  | .wait p =>
    match ← await p.result? with
    | none => throw (IO.userError "Lip database pool acquisition cancelled")
    | some (.error msg) => throw (IO.userError msg)
    | some (.ok (some conn)) => return conn
    | some (.ok none) => openForSlot pool

private inductive ReleaseAction
  | done
  | closeConn
  | handOff (waiter : IO.Promise (Except String (Option DbConn)))

private def release (pool : CheckedPool) (conn : DbConn) (healthy : Bool) : Async Unit := do
  let reusable ←
    if !healthy then pure false
    else
      try pure ((← conn.raw.quiescentTransactionStatus?) == some .idle)
      catch _ => pure false
  if reusable then
    let action ← pool.state.atomically do
      let st ← get
      if st.closed then
        set { st with active := st.active - 1 }
        return ReleaseAction.closeConn
      else
        match st.waiters.dequeue? with
        | some (w, rest) =>
          set { st with waiters := rest, waiterCount := st.waiterCount - 1 }
          return ReleaseAction.handOff w
        | none =>
          set { st with active := st.active - 1, idle := conn :: st.idle }
          return ReleaseAction.done
    match action with
    | .done => pure ()
    | .closeConn => try conn.raw.close catch _ => pure ()
    | .handOff w => w.resolve (.ok (some conn))
  else
    try conn.raw.close catch _ => pure ()
    let nextWaiter? ← pool.state.atomically do
      let st ← get
      let active := st.active - 1
      if st.closed then
        set { st with active }
        return none
      else
        match st.waiters.dequeue? with
        | some (w, rest) =>
          set { st with active, opening := st.opening + 1, waiters := rest, waiterCount := st.waiterCount - 1 }
          return some w
        | none =>
          set { st with active }
          return none
    if let some w := nextWaiter? then
      w.resolve (.ok none)

def withConnection (pool : CheckedPool) (action : DbConn → Async α) : Async α := do
  let conn ← acquire pool
  let mut healthy := true
  try
    let value ← action conn
    return value
  catch error =>
    healthy := false
    throw error
  finally
    release pool conn healthy

def stats (pool : CheckedPool) : IO PoolStats :=
  pool.state.atomically do
    let st ← get
    return {
      configuredSize := pool.size
      idle := st.idle.length
      active := st.active
      opening := st.opening
      queuedWaiters := st.waiterCount
      closed := st.closed
    }

def close (pool : CheckedPool) : Async Unit := do
  let (idle, waiters) ← pool.state.atomically do
    let st ← get
    if st.closed then return ([], #[])
    set { st with closed := true, idle := [], waiters := ∅, waiterCount := 0 }
    return (st.idle, st.waiters.toArray)
  for w in waiters do
    w.resolve (.error "Lip database pool is closed")
  for conn in idle do
    try conn.raw.close catch _ => pure ()

end CheckedPool

/-- In-memory per-user event queue bus, decoupled from PostgreSQL connections and queries. -/
structure EventBus where
  private queues : Std.Mutex (Std.HashMap String Queue)

namespace EventBus

private def queueLifetimeMs : Nat := 20 * 60 * 1000
private def queueLimit : Nat := 20
private def backlogLimit : Nat := 4096
private def backlogByteLimit : Nat := 8 * 1024 * 1024
private def pollByteLimit : Nat := 4 * 1024 * 1024
private def pollOverhead := (ok [("events", Json.arr #[])]).compress.utf8ByteSize

private def queueMissing (queueId : String) : ApiError :=
  { status := 400, code := "BAD_EVENT_QUEUE_ID", msg := s!"Bad event queue ID: {queueId}" }

def create : IO EventBus :=
  return { queues := ← Std.Mutex.new {} }

private def prune (queues : Std.HashMap String Queue) (now : Nat) :
    BaseIO (Std.HashMap String Queue) := do
  let mut remaining := queues
  for (queueId, queue) in queues.toArray do
    if queue.lastPollMs + queueLifetimeMs ≤ now then
      queue.changed.resolve ()
      remaining := remaining.erase queueId
  return remaining

private def visible (queue : Queue) (event : PendingEvent) : Bool :=
  event.audience.all (·.contains queue.userId) &&
    queue.options.eventTypes.all (fun eventTypes =>
      (event.data.getObjValAs? String "type").toOption.any eventTypes.contains) &&
    queue.options.accepts event.data

private def eventData (queueId : String) (event : PendingEvent) : Json :=
  if event.localQueueId.any (· != queueId) then
    match event.data with
    | .obj fields => .obj (fields.erase "local_message_id")
    | other => other
  else event.data

def install (bus : EventBus) (userId : Nat) (queueId : String) (options : QueueOptions := {}) :
    IO Unit :=
  bus.queues.atomically do
    let current ← get
    let now ← IO.monoMsNow
    let mut queues ← prune current now
    let owned := queues.toArray.filter (fun (_, queue) => queue.userId == userId)
    if owned.size ≥ queueLimit then
      if let some (oldId, oldQueue) := (owned.qsort (fun a b => a.2.lastPollMs < b.2.lastPollMs))[0]? then
        oldQueue.changed.resolve ()
        queues := queues.erase oldId
    if let some previous := queues[queueId]? then previous.changed.resolve ()
    let queue := { userId, options, lastPollMs := now, changed := ← IO.Promise.new }
    set (queues.insert queueId queue)

def remove (bus : EventBus) (queueId : String) : IO Unit :=
  bus.queues.atomically do
    let current ← get
    if let some queue := current[queueId]? then
      queue.changed.resolve ()
      set (current.erase queueId)

def publish (bus : EventBus) (pending : Array PendingEvent) : IO Unit := do
  if pending.isEmpty then return
  bus.queues.atomically do
    let current ← get
    let now ← IO.monoMsNow
    let queues ← prune current now
    let mut updated := queues
    for (queueId, queue) in queues.toArray do
      let mut events := queue.events
      let mut bufferedBytes := queue.bufferedBytes
      let mut nextId := queue.nextEventId
      let mut overflow := false
      for event in pending do
        if visible queue event then
          let data := (eventData queueId event).setObjValAs! "id" nextId
          -- Measure the actual wire representation, including escapes and the queue-local ID.
          let bytes := data.compress.utf8ByteSize
          bufferedBytes := bufferedBytes + bytes
          if bytes + pollOverhead > pollByteLimit || bufferedBytes > backlogByteLimit ||
              events.size >= backlogLimit then
            overflow := true
            break
          events := events.push { id := nextId, data, bytes }
          nextId := nextId + 1
      if overflow || nextId != queue.nextEventId then
        queue.changed.resolve ()
        if overflow then
          updated := updated.erase queueId
        else
          let changed ← IO.Promise.new
          updated := updated.insert queueId { queue with nextEventId := nextId, events, bufferedBytes, changed }
    set updated

def pollReady (bus : EventBus) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError QueuePoll) :=
  bus.queues.atomically do
    let current ← get
    let now ← IO.monoMsNow
    let some queue := current[queueId]? | return .error (queueMissing queueId)
    if queue.userId != userId then return .error (queueMissing queueId)
    if queue.lastPollMs + queueLifetimeMs ≤ now then
      queue.changed.resolve ()
      set (current.erase queueId)
      return .error (queueMissing queueId)
    if lastEventId < -1 || lastEventId ≥ Int.ofNat queue.nextEventId then
      return .error (ApiError.badRequest "Invalid last_event_id")
    let events := queue.events.filter (fun event => Int.ofNat event.id > lastEventId)
    let bufferedBytes := events.foldl (fun n event => n + event.bytes) 0
    let updated := { queue with events, bufferedBytes, lastPollMs := now }
    set (current.insert queueId updated)
    -- Only the cursor acknowledges events. Leave the unreturned suffix queued.
    let mut batch := #[]
    let mut bytes := pollOverhead
    for event in events do
      bytes := bytes + event.bytes + (if batch.isEmpty then 0 else 1)
      if bytes > pollByteLimit then break
      batch := batch.push event.data
    return .ok { events := batch, changed := queue.changed.result? }

def poll (bus : EventBus) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError (Array Json)) := do
  return (← bus.pollReady userId queueId lastEventId).map (·.events)

def deleteQueue (bus : EventBus) (userId : Nat) (queueId : String) :
    IO (Except ApiError Unit) :=
  bus.queues.atomically do
    let current ← get
    let some queue := current[queueId]? | return .error (queueMissing queueId)
    if queue.userId != userId then return .error (queueMissing queueId)
    queue.changed.resolve ()
    set (current.erase queueId)
    return .ok ()

def close (bus : EventBus) : IO Unit :=
  bus.queues.atomically do
    let current ← get
    for (_, queue) in current.toArray do
      queue.changed.resolve ()
    set ({} : Std.HashMap String Queue)

end EventBus

structure Store where
  private pool : CheckedPool
  private writer : Option DbConn
  private eventBus : EventBus
  private writeGate : AsyncLock
  private revision : IO.Ref Nat

namespace Store

private def lipAdvisoryLockKey : Int64 := 76697021

private def formatTxFailure (context : String) (failure : Pg.Transaction.Failure) : String :=
  match failure.error? with
  | some err => s!"{context}: {err}"
  | none => s!"{context}: {reprStr failure}"

private def bootstrapAndAttach (config : Pg.ConnectConfig) :
    Async DbConn := do
  let raw ← Pg.connect config
  try
    -- The schema may not exist yet. Take the session lock before any DDL,
    -- then migrate and attach on this same writer connection.
    match ← raw.executeCached LipDb.Queries.AcquireLock.spec.sql #[Pg.PgEncode.encode lipAdvisoryLockKey] with
    | .error err => throw (IO.userError s!"Could not acquire Lip database lock: {err}")
    | .ok rows =>
      match rows.get (α := Bool) 0 0 with
      | .ok true => pure ()
      | .ok false => throw (IO.userError "The Lip database is already open by another process")
      | .error err => throw (IO.userError s!"Could not decode Lip database lock: {err}")
    match ← raw.withTransaction {} fun conn => do
      for sql in LipDb.Migrations.allSql do
        if let .error err := ← conn.exec sql then
          return .error err
      return .ok ()
    with
    | .ok () => pure ()
    | .error failure => throw (IO.userError (formatTxFailure "Could not initialize Lip schema" failure))
    match ← LipDb.attach raw with
    | .ok checked => pure checked
    | .error err => throw (IO.userError s!"Could not attach Lip schema: {err}")
  catch error =>
    try raw.close catch _ => pure ()
    throw error

private def backfillRenderedContent (db : DbConn) : Async Unit := do
  let unrendered ← Db.listUnrenderedMessages db
  if unrendered.isEmpty then return
  let users ← Db.listUsers db
  let resolver := Messages.resolveMention { users }
  match ← db.raw.withTransaction {} fun _ => do
    for (id, content) in unrendered do
      let rendered := Markdown.renderMessage content resolver
      Db.updateMessageRenderedContent db id rendered
    return .ok ()
  with
  | .ok () => pure ()
  | .error failure => throw (IO.userError (formatTxFailure "Could not backfill rendered_content" failure))

/-- Commit one bounded page at a time under the startup writer lock. After
an interruption the next startup visits only rows still missing paths. -/
private def backfillAttachmentPaths (db : DbConn) (origin : Option String) : Async Unit := do
  let mut batch ← Db.listMissingAttachmentPaths db 0
  if batch.isEmpty then return
  let realm ← Db.getRealm? db
  let ctx : ChatState := {
    users := ← Db.listUsers db
    realmSettings := (realm.map (·.realmSettings)).getD (Json.mkObj [])
  }
  while !batch.isEmpty do
    match ← db.raw.withTransaction {} fun _ => do
      for (id, content) in batch do
        -- A CLI startup may precede the first serve with a canonical origin.
        if let some paths := Messages.storedUploadPaths ctx origin content then
          Db.updateAttachmentPaths db id paths
      return .ok ()
    with
    | .ok () => batch ← Db.listMissingAttachmentPaths db batch.back!.1
    | .error failure => throw (IO.userError (formatTxFailure "Could not backfill attachment_paths" failure))

/-- The writer owns the advisory lock for its entire lifetime. Read-only CLI
instances attach to an existing schema without migrating, seeding or backfilling. -/
def «open» (databaseUrl : String) (initial : ChatState := {})
    (exclusiveLock : Bool := true) (seedIfEmpty : Bool := true) (poolSize : Nat := 8)
    (origin : Option String := none) :
    IO Store := do
  let config ← match Pg.ConnectConfig.parseUri databaseUrl with
    | .ok cfg => pure cfg
    | .error err => throw (IO.userError s!"Invalid PostgreSQL database URL: {err}")
  let bootstrapDb ← Async.block do
    unless exclusiveLock do return ← CheckedPool.openChecked config
    let db ← bootstrapAndAttach config
    try
      if (← Db.getRealm? db).isNone && seedIfEmpty then
        let resolver := Messages.resolveMention initial
        let seeded : ChatState := {
          initial with
          messages := initial.messages.map fun m =>
            if m.renderedContent.isEmpty then
              { m with renderedContent := Markdown.renderMessage m.content resolver }
            else m
        }
        match ← db.raw.withTransaction {} fun _ => do
          Db.seedChatState db seeded
          return .ok ()
        with
        | .ok () => pure ()
        | .error failure =>
          throw (IO.userError (formatTxFailure "Could not initialize Lip realm" failure))
      backfillRenderedContent db
      backfillAttachmentPaths db origin
      return db
    catch error =>
      try db.raw.close catch _ => pure ()
      throw error
  return {
    pool := ← CheckedPool.create config poolSize (if exclusiveLock then [] else [bootstrapDb])
    writer := if exclusiveLock then some bootstrapDb else none
    eventBus := ← EventBus.create
    writeGate := ← AsyncLock.new
    revision := ← IO.mkRef 0
  }

def close (store : Store) : IO Unit := Async.block do
  store.writeGate.withLock do
    if let some db := store.writer then
      try db.raw.close catch _ => pure ()
    store.pool.close
    store.eventBus.close

def poolStats (store : Store) : IO PoolStats :=
  store.pool.stats

private def isConnectionLostError : Pg.Error → Bool
  | .server _ | .rejected _ => false
  | _ => true

private def runRollback (db : DbConn) : Async Unit := do
  if let .error err ← db.raw.exec "ROLLBACK" then
    db.raw.close
    throw (IO.userError s!"Could not roll back Lip transaction: {err}")

/-- Keep authorization checks and their data on the same snapshot. Independent
pooled readers can progress while a write transaction is in flight. -/
def withReadIO (store : Store) (action : DbConn → Async α) : IO α := Async.block do
  store.pool.withConnection fun db => do
    match ← db.raw.withTransaction { isolation := .repeatableRead, readOnly := true }
        (fun _ => .ok <$> action db) with
    | .ok value => return value
    | .error failure => throw (IO.userError (formatTxFailure "Could not read Lip database" failure))

private def checkArguments (action : Async (Except ApiError α)) : Async (Except ApiError α) := do
  try action catch
    | .invalidArgument none 0 _ => return .error (ApiError.badRequest "Database value out of range")
    | err => throw err

def withRead (store : Store) (action : DbConn → Async (Except ApiError α)) :
    IO (Except ApiError α) :=
  store.withReadIO fun db => checkArguments (action db)

/-- A returned error certifies the action never ran or was rolled back. Failed rollback,
uncertain COMMIT and post-commit publication failures still throw. -/
private def commitWithRevision (store : Store)
    (action : DbConn → Async (Except ApiError (α × Array PendingEvent))) :
    IO (Except IO.Error (Except ApiError (α × Nat))) := Async.block do
  let some db := store.writer | return .error (IO.userError "Lip database is open read-only")
  store.writeGate.withLock do
    try
      if let .error err ← db.raw.exec (Pg.Transaction.beginSql {}) then
        return .error (IO.userError s!"Could not begin Lip transaction: {err}")
    catch err =>
      return .error err
    let result ← try
      let result ← checkArguments (action db)
      if result.isOk && (← db.raw.quiescentTransactionStatus?) != some .inTransaction then
        throw (IO.userError "Lip transaction aborted before commit")
      pure result
    catch err =>
      runRollback db
      return .error err
    match result with
    | .error err =>
      runRollback db
      return .ok (.error err)
    | .ok (value, events) =>
      if let .error err ← db.raw.exec "COMMIT" then
        db.raw.close
        throw (IO.userError s!"Could not commit Lip transaction: {err}")
      let rev ← store.revision.modifyGet fun r => (r + 1, r + 1)
      store.eventBus.publish (events.map fun e => { e with data := e.data.setObjValAs! "rev" rev })
      return .ok (.ok (value, rev))

def withEventTxResult (store : Store)
    (action : DbConn → Async (Except ApiError (α × Array PendingEvent))) :
    IO (Except IO.Error (Except ApiError α)) := do
  return (← store.commitWithRevision action).map (·.map Prod.fst)

def withEventTxRev (store : Store)
    (action : DbConn → Async (Except ApiError (α × Array PendingEvent))) :
    IO (Except ApiError (α × Nat)) := do
  IO.ofExcept (← store.commitWithRevision action)

/-- Serialize the entire read-modify-write cycle and publish only after commit.
Never replace this session or retry a write on a pool connection. Losing the
session also releases the advisory lock, so further writes must fail. -/
def withEventTx (store : Store)
    (action : DbConn → Async (Except ApiError (α × Array PendingEvent))) :
    IO (Except ApiError α) := do
  IO.ofExcept (← store.withEventTxResult action)

def withTx (store : Store) (action : DbConn → Async (Except ApiError α)) :
    IO (Except ApiError α) :=
  store.withEventTx fun db => do
    return (← action db).map (·, #[])

-- Inspect the session lock without acquiring it again. PostgreSQL stores a
-- single bigint key in the two halves classid and objid, with objsubid = 1.
private def verifyWriter (store : Store) : Async Unit := do
  let some db := store.writer | return ()
  try
    let result ← db.raw.executeCached
      "SELECT EXISTS (SELECT 1 FROM pg_catalog.pg_locks
       WHERE pid = pg_backend_pid() AND locktype = 'advisory' AND mode = 'ExclusiveLock' AND granted
         AND objsubid = 1 AND ((classid::bigint << 32) | objid::bigint) = $1::bigint)"
      #[Pg.PgEncode.encode lipAdvisoryLockKey]
    if let .ok rows := result then
      if (rows.get (α := Bool) 0 0).toOption == some true then return ()
  catch _ => pure ()
  try db.raw.close catch _ => pure ()
  throw (IO.userError "Lip database writer no longer holds the advisory lock")

/-- Pin MVCC and sample the commit counter in one critical section. Neither
pool acquisition nor the actual read holds the writer gate. -/
private def snapshot (store : Store) (install cleanup : IO Unit)
    (load : DbConn → Nat → Async (Except ApiError α)) : IO (Except ApiError α) := Async.block do
  let beginSnapshot (db : DbConn) : Async (Except Bool Nat) := do
    store.writeGate.withLock do
      store.verifyWriter
      match ← db.raw.exec (Pg.Transaction.beginSql { isolation := .repeatableRead, readOnly := true }) with
      | .error err =>
        if isConnectionLostError err then
          try db.raw.close catch _ => pure ()
          return .error true
        throw (IO.userError s!"Could not begin snapshot transaction: {err}")
      | .ok _ =>
        -- Pin the REPEATABLE READ MVCC snapshot before installing the event queue.
        match ← db.raw.exec "SELECT 1" with
        | .error err =>
          runRollback db
          throw (IO.userError s!"Could not pin snapshot transaction: {err}")
        | .ok _ =>
          -- The writer can be terminated while the pooled reader pins MVCC.
          store.verifyWriter
          let rev ← store.revision.get
          install
          return .ok rev

  let finishSnapshot (db : DbConn) (rev : Nat) : Async (Except ApiError α) := do
    let result ← try checkArguments (load db rev) catch err =>
      runRollback db
      throw err
    match result with
    | .error err =>
      runRollback db
      return .error err
    | .ok value =>
      if let .error err ← db.raw.exec "COMMIT" then
        try db.raw.close catch _ => pure ()
        throw (IO.userError s!"Could not finish snapshot transaction: {err}")
      return .ok value

  let attempt : Async (Except Bool (Except ApiError α)) :=
    store.pool.withConnection fun db => do
      match ← beginSnapshot db with
      | .error retry => return .error retry
      | .ok rev =>
        -- Keep only committed registrations, even if rollback itself throws.
        let (result, _) ← tryFinally' (finishSnapshot db rev) fun
          | some (.ok _) => pure ()
          | _ => cleanup
        return .ok result

  match ← attempt with
  | .ok result => return result
  | .error _ =>
    match ← attempt with
    | .ok result => return result
    | .error _ => throw (IO.userError "Could not begin snapshot transaction after reconnect")

def withSnapshotRead (store : Store) (action : DbConn → Nat → Async (Except ApiError α)) :
    IO (Except ApiError α) :=
  store.snapshot (pure ()) (pure ()) action

def registerWith (store : Store) (userId : Nat) (queueId : String)
    (options : QueueOptions := {}) (load : DbConn → Async (Except ApiError α)) :
    IO (Except ApiError (α × Int × Nat)) :=
  store.snapshot (store.eventBus.install userId queueId options) (store.eventBus.remove queueId) fun db rev => do
    return (← load db).map (·, -1, rev)

/-- Load a full `ChatState` directly from PostgreSQL (never cached in RAM; intended for tests and CLI). -/
def read (store : Store) : IO ChatState :=
  store.withReadIO Db.loadFullChatState

/-- Register an event queue and return a linearized full `ChatState` snapshot (for tests). -/
def register (store : Store) (userId : Nat) (queueId : String)
    (options : QueueOptions := {}) : IO (ChatState × Int) := do
  match ← store.registerWith userId queueId options (fun db => .ok <$> Db.loadFullChatState db) with
  | .ok (state, cursor, _) => return (state, cursor)
  | .error err => throw (IO.userError s!"Could not register queue: {err.msg}")

def publish (store : Store) (events : Array PendingEvent) : IO Unit :=
  store.eventBus.publish events

def pollReady (store : Store) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError QueuePoll) :=
  store.eventBus.pollReady userId queueId lastEventId

def poll (store : Store) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError (Array Json)) :=
  store.eventBus.poll userId queueId lastEventId

def deleteQueue (store : Store) (userId : Nat) (queueId : String) :
    IO (Except ApiError Unit) :=
  store.eventBus.deleteQueue userId queueId

end Store
end Lip
