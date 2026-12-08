module

public import Lip.Model
import Std.Data.HashMap
import Std.Sync.Mutex

public section

namespace Lip

open Lean System

structure QueueOptions where
  eventTypes : Option (Array String) := none
  accepts : Json → Bool := fun _ => true

structure QueuePoll where
  events : Array Json
  changed : Task (Option Unit)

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

private structure StoreState where
  chat : ChatState
  queues : Std.HashMap String Queue := {}

structure Store where
  private file : Option FilePath
  private lockHandle : Option IO.FS.Handle
  private state : Std.Mutex StoreState

namespace Store

private def queueLifetimeMs : Nat := 20 * 60 * 1000

private def queueLimit : Nat := 20

private def backlogLimit : Nat := 4096

private def queueMissing (queueId : String) : ApiError :=
  { status := 400, code := "BAD_EVENT_QUEUE_ID", msg := s!"Bad event queue ID: {queueId}" }

private def snapshot (file : FilePath) (chat : ChatState) : IO Unit := do
  let parent := file.parent.getD "."
  let stage := parent / s!".lip-write-{← randomToken 12}"
  IO.FS.createDir stage
  try
    IO.setAccessRights stage { user := { read := true, write := true, execution := true } }
    let stagedFile := stage / "state.json"
    IO.FS.withFile stagedFile .write fun handle => do
      IO.setAccessRights stagedFile { user := { read := true, write := true } }
      handle.putStrLn (toJson chat).compress
      handle.flush
    IO.FS.rename stagedFile file
  finally
    -- Cleanup is independent of whether the rename committed the new snapshot.
    let _ ← (IO.FS.removeDirAll stage).toBaseIO

private def fillMissing (object : Json) (defaults : List (String × Json)) : Json :=
  (Json.mkObj defaults).mergeObj object

private def legacyRecipients (channels : Array Channel) (subscriptions : Array Subscription)
    (message : Json) : Array Nat := Id.run do
  let sender := (message.getObjValAs? Nat "senderId").toOption
  let id := (message.getObjValAs? Nat "id").toOption.getD 0
  let recipient := (message.getObjValAs? Recipient "recipient").toOption
  let recipients := match recipient with
    | some (.direct users) => users
    | some (.channel channelId) =>
      let active := (channels.find? (fun (channel : Channel) => channel.id == channelId)).map Channel.subscribers |>.getD #[]
      let eligible := subscriptions.filter fun (sub : Subscription) =>
        sub.channelId == channelId && sub.historyStartId ≤ id && active.contains sub.userId
      eligible.map Subscription.userId
    | none => #[]
  let flags := (message.getObjValAs? (Array UserMessageFlags) "flags").toOption.getD #[]
  return (recipients.toList ++ flags.toList.map UserMessageFlags.userId ++ sender.toList).eraseDups.toArray

/-- Early version 1 snapshots omit the optional collections added during development.
Keep malformed records as errors and fill only fields introduced since the first snapshot. -/
private def migrateVersionOne (object : Json) : Except String Json := do
  let messages ← object.getObjValAs? (Array Json) "messages"
  let channels ← object.getObjValAs? (Array Channel) "channels"
  let subscriptions ← object.getObjValAs? (Array Subscription) "subscriptions"
  let messages := messages.map fun message =>
    fillMissing message [
      ("client", toJson "API"), ("deliveredTo", toJson (legacyRecipients channels subscriptions message))]
  let object := object.setObjValAs! "messages" messages
  return fillMissing object [
    ("externalIdentities", .arr #[]),
    ("oauthGrants", .arr #[]),
    ("channelFolders", .arr #[]),
    ("defaultChannelIds", .arr #[]),
    ("scheduledMessages", .arr #[]),
    ("reminders", .arr #[]),
    ("nextScheduledMessageId", toJson (1 : Nat)),
    ("nextReminderId", toJson (1 : Nat))]

private def decodeSnapshot (raw : String) (expectedVersion : Nat) : Except String ChatState := do
  let json ← Json.parse raw
  let version ← json.getObjValAs? Nat "formatVersion"
  unless version == expectedVersion do throw s!"Unsupported Lip data version {version}"
  match fromJson? json with
  | .ok state => return state
  | .error reason =>
    unless version == 1 do throw reason
    fromJson? (← migrateVersionOne json)

private def openSnapshot (file : FilePath) (initial : ChatState) :
    IO (ChatState × IO.FS.Handle) := do
  IO.FS.createDirAll (file.parent.getD ".")
  -- The lock file remains on the same inode when the database file is replaced.
  let lock ← IO.FS.Handle.mk (FilePath.mk (file.toString ++ ".lock")) .append
  unless ← lock.tryLock do
    throw (IO.userError s!"The Lip data file is already open: {file}")
  if ← file.pathExists then
    let raw ← IO.FS.readFile file
    match decodeSnapshot raw initial.formatVersion with
    | .error reason => throw (IO.userError s!"Could not read Lip data file {file}: {reason}")
    | .ok chat => return (chat, lock)
  snapshot file initial
  return (initial, lock)

/-- An optional snapshot file is owned exclusively by this store for its lifetime. -/
def «open» (file : Option FilePath) (initial : ChatState) : IO Store := do
  let (chat, lockHandle) ← match file with
    | some path => do
      let (chat, lock) ← openSnapshot path initial
      pure (chat, some lock)
    | none => pure (initial, none)
  return { file, lockHandle, state := ← Std.Mutex.new { chat } }

def read (store : Store) : IO ChatState :=
  store.state.atomically do return (← get).chat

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

private def distribute (queues : Std.HashMap String Queue) (pending : Array PendingEvent)
    (now : Nat) : BaseIO (Std.HashMap String Queue) := do
  let queues ← prune queues now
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
  return updated

/-- Commit the next snapshot before exposing its state or events. Rejected changes leave both
the snapshot and the event queues alone. -/
def modify (store : Store) (f : ChatState → Except ApiError (α × ChatState × Array PendingEvent)) :
    IO (Except ApiError α) :=
  store.state.atomically do
    let current ← get
    match f current.chat with
    | .error error => return .error error
    | .ok (result, chat, events) =>
      if let some file := store.file then snapshot file chat
      let queues ← distribute current.queues events (← IO.monoMsNow)
      set ({ chat, queues } : StoreState)
      return .ok result

def publish (store : Store) (events : Array PendingEvent) : IO Unit :=
  store.state.atomically do
    let current ← get
    let queues ← distribute current.queues events (← IO.monoMsNow)
    set { current with queues }

/-- Install the event queue and capture its initial-state snapshot under the same lock. -/
def register (store : Store) (userId : Nat) (queueId : String)
    (options : QueueOptions := {}) : IO (ChatState × Int) :=
  store.state.atomically do
    let current ← get
    let now ← IO.monoMsNow
    let mut queues ← prune current.queues now
    let owned := queues.toArray.filter (fun (_, queue) => queue.userId == userId)
    if owned.size ≥ queueLimit then
      if let some (oldId, oldQueue) := (owned.qsort (fun a b => a.2.lastPollMs < b.2.lastPollMs))[0]? then
        oldQueue.changed.resolve ()
        queues := queues.erase oldId
    if let some previous := queues[queueId]? then previous.changed.resolve ()
    let queue := { userId, options, lastPollMs := now, changed := ← IO.Promise.new }
    set { current with queues := queues.insert queueId queue }
    return (current.chat, -1)

/-- Return buffered events and a wake-up task from the same lock acquisition. Callers can wait
on the task or a timeout without racing a new event. -/
def pollReady (store : Store) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError QueuePoll) :=
  store.state.atomically do
    let current ← get
    let now ← IO.monoMsNow
    let some queue := current.queues[queueId]? | return .error (queueMissing queueId)
    if queue.userId != userId then return .error (queueMissing queueId)
    if queue.lastPollMs + queueLifetimeMs ≤ now then
      queue.changed.resolve ()
      set { current with queues := current.queues.erase queueId }
      return .error (queueMissing queueId)
    if lastEventId < -1 || lastEventId ≥ Int.ofNat queue.nextEventId then
      return .error (ApiError.badRequest "Invalid last_event_id")
    let events := queue.events.filter (fun event => Int.ofNat event.id > lastEventId)
    let updated := { queue with events, lastPollMs := now }
    set { current with queues := current.queues.insert queueId updated }
    return .ok { events := events.map (·.data), changed := queue.changed.result? }

def poll (store : Store) (userId : Nat) (queueId : String) (lastEventId : Int) :
    IO (Except ApiError (Array Json)) := do
  return (← store.pollReady userId queueId lastEventId).map (·.events)

def deleteQueue (store : Store) (userId : Nat) (queueId : String) :
    IO (Except ApiError Unit) :=
  store.state.atomically do
    let current ← get
    let some queue := current.queues[queueId]? | return .error (queueMissing queueId)
    if queue.userId != userId then return .error (queueMissing queueId)
    queue.changed.resolve ()
    set { current with queues := current.queues.erase queueId }
    return .ok ()

end Store
end Lip
