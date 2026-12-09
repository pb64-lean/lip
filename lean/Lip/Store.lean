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

private structure Queue where
  userId : Nat
  options : QueueOptions
  lastPollMs : Nat
  nextEventId : Nat := 0
  events : Array QueuedEvent := #[]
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
      let mut nextId := queue.nextEventId
      for event in pending do
        if visible queue event then
          let data := (eventData queueId event).setObjValAs! "id" nextId
          events := events.push { id := nextId, data }
          nextId := nextId + 1
      if nextId != queue.nextEventId then
        queue.changed.resolve ()
        if events.size > backlogLimit then
          updated := updated.erase queueId
        else
          let changed ← IO.Promise.new
          updated := updated.insert queueId { queue with nextEventId := nextId, events, changed }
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
    let updated := { queue with events, lastPollMs := now }
    set (current.insert queueId updated)
    return .ok { events := events.map (·.data), changed := queue.changed.result? }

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
  private lockConn : Std.Mutex (Option Pg.Connection)
  private eventBus : EventBus
  private eventGate : AsyncLock

namespace Store

private def lipBootstrapLockKey : Int64 := 76697020
private def lipAdvisoryLockKey : Int64 := 76697021

private def formatTxFailure (context : String) (failure : Pg.Transaction.Failure) : String :=
  match failure.error? with
  | some err => s!"{context}: {err}"
  | none => s!"{context}: {reprStr failure}"

private def resolveMentionFromUsers (users : Array User) (value : String) : Option (Nat × String) := do
  let user ← match Markdown.mentionId value with
    | some id => users.find? (·.id == id)
    | none => users.find? (fun u => u.fullName == value)
  return (user.id, user.fullName)

private def bootstrapAndAttach (config : Pg.ConnectConfig) (exclusiveLock : Bool) :
    Async DbConn := do
  let raw ← Pg.connect config
  try
    -- Apply idempotent schema migrations serialized across concurrent startups.
    match ← raw.withTransaction {} fun conn => do
      match ← conn.exec s!"SELECT pg_advisory_xact_lock({lipBootstrapLockKey})" with
      | .error err => return .error err
      | .ok _ =>
        for sql in LipDb.Migrations.allSql do
          if let .error err := ← conn.exec sql then
            return .error err
        return .ok ()
    with
    | .ok () => pure ()
    | .error failure => throw (IO.userError (formatTxFailure "Could not initialize Lip schema" failure))
    let db ← match ← LipDb.attach raw with
      | .ok checked => pure checked
      | .error err => throw (IO.userError s!"Could not attach Lip schema: {err}")
    if exclusiveLock then
      match ← LipDb.Queries.AcquireLock.run db { lockKey := lipAdvisoryLockKey } with
      | .error err => throw (IO.userError s!"Could not acquire Lip database lock: {err}")
      | .ok row =>
        unless row.val.acquired == some true do
          throw (IO.userError "The Lip database is already open by another process")
    return db
  catch error =>
    try raw.close catch _ => pure ()
    throw error

private def backfillRenderedContent (db : DbConn) : Async Unit := do
  let unrendered ← Db.listUnrenderedMessages db
  if unrendered.isEmpty then return
  let users ← Db.listUsers db
  let resolver := resolveMentionFromUsers users
  match ← db.raw.withTransaction {} fun _ => do
    for (id, content) in unrendered do
      let rendered := Markdown.renderMessage content resolver
      Db.updateMessageRenderedContent db id rendered
    return .ok ()
  with
  | .ok () => pure ()
  | .error failure => throw (IO.userError (formatTxFailure "Could not backfill rendered_content" failure))

/-- Connect to PostgreSQL, apply idempotent migrations, verify the `lip` schema via
`lean-pgx`, optionally acquire the session advisory lock, seed if empty, backfill
`rendered_content`, and initialize a bounded `CheckedPool` and decoupled `EventBus`. -/
def «open» (databaseUrl : String) (initial : ChatState := {})
    (exclusiveLock : Bool := true) (seedIfEmpty : Bool := true) (poolSize : Nat := 8) :
    IO Store := do
  let config ← match Pg.ConnectConfig.parseUri databaseUrl with
    | .ok cfg => pure cfg
    | .error err => throw (IO.userError s!"Invalid PostgreSQL database URL: {err}")
  let bootstrapDb ← Async.block do
    let db ← bootstrapAndAttach config exclusiveLock
    try
      if (← Db.getRealm? db).isNone && seedIfEmpty then
        let users := initial.users
        let resolver := resolveMentionFromUsers users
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
      return db
    catch error =>
      try db.raw.close catch _ => pure ()
      throw error
  let (pool, lockConn?) ←
    if exclusiveLock then
      -- Keep bootstrapDb.raw solely to hold the session advisory lock until Store.close.
      pure (← CheckedPool.create config poolSize [], some bootstrapDb.raw)
    else
      pure (← CheckedPool.create config poolSize [bootstrapDb], none)
  return {
    pool
    lockConn := ← Std.Mutex.new lockConn?
    eventBus := ← EventBus.create
    eventGate := ← AsyncLock.new
  }

def close (store : Store) : IO Unit := do
  store.eventBus.close
  store.pool.close.block
  let lockConn? ← store.lockConn.atomically do
    let c ← get
    set (none : Option Pg.Connection)
    return c
  if let some conn := lockConn? then
    try conn.close.block catch _ => pure ()

def poolStats (store : Store) : IO PoolStats :=
  store.pool.stats

private def isConnectionLostError : Pg.Error → Bool
  | .server _ | .rejected _ => false
  | _ => true

private def runRollback (db : DbConn) : Async Unit := do
  try
    let _ ← db.raw.exec "ROLLBACK"
    pure ()
  catch _ => pure ()

/-- Execute a direct read-only query block on a pooled `DbConn` (100% concurrent, no global lock). -/
def withReadIO (store : Store) (action : DbConn → Async α) : IO α :=
  (store.pool.withConnection action).block

/-- Execute a fallible read-only query block on a pooled `DbConn` (100% concurrent, no global lock). -/
def withRead (store : Store) (action : DbConn → Async (Except ApiError α)) :
    IO (Except ApiError α) :=
  (store.pool.withConnection action).block

private def runTxOnce (store : Store) (publishEvents : Bool)
    (action : DbConn → Async (Except ApiError (α × Array PendingEvent))) :
    Async (Except Bool (Except ApiError α)) := do
  store.pool.withConnection fun db => do
    match ← db.raw.exec (Pg.Transaction.beginSql {}) with
    | .error err =>
      if isConnectionLostError err then
        try db.raw.close catch _ => pure ()
        return .error true
      throw (IO.userError s!"Could not begin Lip transaction: {err}")
    | .ok _ =>
      let res : Except IO.Error (Except ApiError (α × Array PendingEvent)) ←
        try pure (.ok (← action db))
        catch err => pure (.error err)
      match res with
      | .error exc =>
        runRollback db
        throw exc
      | .ok (.error apiErr) =>
        runRollback db
        return .ok (.error apiErr)
      | .ok (.ok (value, events)) =>
        let commitAction : Async Unit := do
          match ← db.raw.exec "COMMIT" with
          | .ok _ =>
            if publishEvents && !events.isEmpty then
              store.eventBus.publish events
          | .error err =>
            try db.raw.close catch _ => pure ()
            throw (IO.userError s!"Could not commit Lip transaction: {err}")
        if publishEvents && !events.isEmpty then
          store.eventGate.withLock commitAction
        else
          commitAction
        return .ok (.ok value)

/-- Execute a direct PostgreSQL write transaction with automatic retry if an idle pooled
connection dropped before `BEGIN`. Does not acquire `eventGate`. -/
def withTx (store : Store) (action : DbConn → Async (Except ApiError α)) :
    IO (Except ApiError α) := Async.block do
  let wrapped : DbConn → Async (Except ApiError (α × Array PendingEvent)) := fun db => do
    return (← action db).map (·, #[])
  match ← runTxOnce store false wrapped with
  | .ok result => return result
  | .error _ =>
    match ← runTxOnce store false wrapped with
    | .ok result => return result
    | .error _ => throw (IO.userError "Could not begin Lip transaction after reconnect")

/-- Execute a direct PostgreSQL write transaction that emits ordered `EventBus` events on
commit. Commits and event publication are linearized via `eventGate` so concurrent commits
always deliver events in PostgreSQL commit order and never publish rolled-back work. -/
def withEventTx (store : Store)
    (action : DbConn → Async (Except ApiError (α × Array PendingEvent))) :
    IO (Except ApiError α) := Async.block do
  match ← runTxOnce store true action with
  | .ok result => return result
  | .error _ =>
    match ← runTxOnce store true action with
    | .ok result => return result
    | .error _ => throw (IO.userError "Could not begin Lip transaction after reconnect")

/-- Install an event queue and capture a PostgreSQL `REPEATABLE READ` snapshot linearized
at the exact same commit point via `eventGate`; all snapshot SELECTs then execute concurrently. -/
def registerWith (store : Store) (userId : Nat) (queueId : String)
    (options : QueueOptions := {}) (load : DbConn → Async (Except ApiError α)) :
    IO (Except ApiError (α × Int)) := Async.block do
  let beginSnapshot (db : DbConn) : Async (Except Bool Unit) := do
    store.eventGate.withLock do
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
          store.eventBus.install userId queueId options
          return .ok ()

  let attempt : Async (Except Bool (Except ApiError (α × Int))) :=
    store.pool.withConnection fun db => do
      match ← beginSnapshot db with
      | .error retry => return .error retry
      | .ok () =>
        let res : Except IO.Error (Except ApiError α) ←
          try pure (.ok (← load db))
          catch err => pure (.error err)
        match res with
        | .error exc =>
          runRollback db
          store.eventBus.remove queueId
          throw exc
        | .ok (.error apiErr) =>
          runRollback db
          store.eventBus.remove queueId
          return .ok (.error apiErr)
        | .ok (.ok value) =>
          match ← db.raw.exec "COMMIT" with
          | .ok _ => return .ok (.ok (value, -1))
          | .error err =>
            try db.raw.close catch _ => pure ()
            store.eventBus.remove queueId
            throw (IO.userError s!"Could not finish snapshot transaction: {err}")

  match ← attempt with
  | .ok result => return result
  | .error _ =>
    match ← attempt with
    | .ok result => return result
    | .error _ => throw (IO.userError "Could not begin snapshot transaction after reconnect")

/-- Load a full `ChatState` directly from PostgreSQL (never cached in RAM; intended for tests and CLI). -/
def read (store : Store) : IO ChatState :=
  store.withReadIO Db.loadFullChatState

/-- Register an event queue and return a linearized full `ChatState` snapshot (for tests). -/
def register (store : Store) (userId : Nat) (queueId : String)
    (options : QueueOptions := {}) : IO (ChatState × Int) := do
  match ← store.registerWith userId queueId options (fun db => .ok <$> Db.loadFullChatState db) with
  | .ok pair => return pair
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
