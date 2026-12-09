import Lip.Api
import Lip.Messages
import Lip.Store
import Test.PgHelper

open Lean Lip

private def alice : User := { id := 1, email := "alice@example.test", fullName := "Alice" }
private def bob : User := { id := 2, email := "bob@example.test", fullName := "Bob" }
private def carol : User := {
  id := 3, email := "carol@example.test", fullName := "Carol"
  settings := Json.mkObj [
    ("alert_words", toJson #["start"]),
    ("muted_users", Json.arr #[Json.mkObj [("id", toJson (1 : Nat)), ("timestamp", toJson (1 : Nat))]])
  ]
}
private def base : ChatState := {
  users := #[alice, bob, carol]
  channels := #[
    { id := 1, name := "General", subscribers := #[1,2,3], creatorId := 1 },
    { id := 2, name := "Private", isPrivate := true, subscribers := #[1,2], creatorId := 1 }]
}
private def check (condition : Bool) (label : String) : IO Unit :=
  unless condition do throw (IO.userError label)

private def call (store : Store) (user : User) (method : String) (path : List String)
    (params : Array (String × String) := #[]) : IO Json := do
  match ← Messages.dispatch { method, path, params } store user with
  | some (.ok answer) => return answer
  | some (.error error) => throw (IO.userError s!"{error.msg}: {method} {path}")
  | none => throw (IO.userError s!"Missing route: {method} {path}")

private def arrayFor (value : Json) (key : String) : Array Json :=
  (jget value key).getD #[]

def main (args : List String) : IO Unit := do
  let databaseUrl ← Lip.Test.parseDatabaseUrl args
  let store ← Store.open databaseUrl base
  try
    let _ ← store.register 1 "alice-local"
    let _ ← store.register 1 "alice-second"
    let _ ← store.register 2 "bob"
    let _ ← store.register 3 "carol"
    let sent ← call store alice "POST" ["messages"] #[
      ("type", "stream"), ("to", "1"), ("topic", ""), ("content", "Flat **start** <script> @**Bob|2**"),
      ("local_id", "1.01"), ("queue_id", "alice-local")]
    check (jget sent "id" == some 1) "send ID"
    let .ok origin ← store.poll 1 "alice-local" (-1) | throw (IO.userError "origin queue")
    check (origin.size == 1 && jget origin[0]! "local_message_id" == some "1.01") "sender local ID"
    let .ok secondary ← store.poll 1 "alice-second" (-1) | throw (IO.userError "other sender queue")
    check ((jget secondary[0]! "local_message_id" : Option String).isNone) "local ID leaks to second queue"
    let .ok got ← store.poll 2 "bob" (-1) | throw (IO.userError "bob queue")
    check (got.size == 1 && (jget got[0]! "flags" : Option (Array String)) == some #["mentioned"]) "mention"
    let .ok muted ← store.poll 3 "carol" (-1) | throw (IO.userError "carol queue")
    let flags : Array String := (jget muted[0]! "flags").getD #[]
    check (muted.size == 1 && flags.contains "read" && flags.contains "has_alert_word")
      "muted sender and alert word flags"
    let loaded ← call store bob "GET" ["messages"] #[
      ("anchor", "newest"), ("num_before", "40"), ("num_after", "0"),
      ("narrow", "[{\"operator\":\"channel\",\"operand\":1},{\"operator\":\"topic\",\"operand\":\"\"}]"),
      ("allow_empty_topic_name", "true")]
    let list := arrayFor loaded "messages"
    check (list.size == 1 && jget list[0]! "subject" == some "") "empty-topic list"
    let messageContent : String := (jget list[0]! "content").getD ""
    check ((messageContent.splitOn "<strong>start</strong>").length == 2 &&
      (messageContent.splitOn "&lt;script&gt;").length == 2) "safe HTML rendering"
    let _ ← call store bob "PATCH" ["messages", "1"] #[("topic", "Thread"), ("propagate_mode", "change_one")]
    let _ ← call store bob "POST" ["messages"] #[
      ("type", "stream"), ("to", "1"), ("topic", "Thread"), ("content", "Thread reply")]
    let .ok updates ← store.poll 1 "alice-local" 0 | throw (IO.userError "updates")
    check (updates.size == 2 && jget updates[0]! "type" == some "update_message" &&
      jget updates[0]! "topic" == some "Thread") "thread move event"
    let thread ← call store alice "GET" ["messages"] #[
      ("anchor", "oldest"), ("num_before", "0"), ("num_after", "40"),
      ("narrow", "[[\"channel\",1],[\"topic\",\"Thread\"]]")]
    check ((arrayFor thread "messages").size == 2) "thread list"
    -- Verify PostgreSQL GIN FTS search (global and channel-scoped)
    let globalSearch ← call store alice "GET" ["messages"] #[
      ("anchor", "newest"), ("num_before", "20"), ("num_after", "0"),
      ("narrow", "[{\"operator\":\"search\",\"operand\":\"Thread\"}]")]
    check ((arrayFor globalSearch "messages").size == 2) "global FTS search"
    let chanSearch ← call store alice "GET" ["messages"] #[
      ("anchor", "newest"), ("num_before", "20"), ("num_after", "0"),
      ("narrow", "[[\"channel\",1],[\"search\",\"reply\"]]")]
    check ((arrayFor chanSearch "messages").size == 1 &&
      jget (arrayFor chanSearch "messages")[0]! "id" == some 2) "channel FTS search"
    -- Verify rendered_content is persisted directly in PostgreSQL
    let renderedRows ← Lip.Test.queryRawSql databaseUrl "SELECT rendered_content FROM lip.messages WHERE id = 2"
    let renderedHtml := renderedRows[0]?.bind (fun rs => (rs.get (α := String) 0 0).toOption) |>.getD ""
    check (renderedHtml.contains "Thread reply") "rendered_content persisted in PostgreSQL"
    let _ ← call store bob "POST" ["messages", "flags", "narrow"] #[
      ("anchor", "oldest"), ("num_before", "0"), ("num_after", "20"),
      ("include_anchor", "false"), ("narrow", "[[\"is\",\"unread\"]]"), ("op", "add"), ("flag", "read")]
    check (jget (Messages.unreadState (← store.read) bob.id) "count" == some 0) "marked read"
    let _ ← call store alice "POST" ["messages", "1", "reactions"] #[("emoji_name", "thumbs_up")]
    let _ ← call store alice "PATCH" ["messages", "1"] #[("content", "Edited")]
    let edited ← call store carol "GET" ["messages", "1"]
    let editedFlags : Array String := ((edited.getObjVal? "message").toOption.bind (jget · "flags")).getD #[]
    check (editedFlags.contains "read" && !editedFlags.contains "has_alert_word")
      "editing retained read and recalculated alert word flags"
    let history ← call store alice "GET" ["messages", "1", "history"] #[("allow_empty_topic_name", "true")]
    check ((arrayFor history "message_history").size == 3) "edit history"
    let selected ← call store alice "GET" ["messages"] #[("message_ids", "[2,1,1]")]
    check ((arrayFor selected "messages").size == 2) "fetch by ID"
    let invalid := {
      method := "POST"
      path := ["messages"]
      params := #[("type", "stream"), ("to", "[1,2]"), ("content", "Multiple channels")]
    }
    check ((← Messages.dispatch invalid store alice).any (fun result => !result.isOk))
      "a single submission accepted multiple channel recipients"
    let dm ← call store alice "POST" ["messages"] #[
      ("type", "private"), ("to", "[2]"), ("content", "Private DM")]
    check (jget dm "id" == some 3) "DM send"
    let _ ← call store alice "POST" ["messages"] #[("type", "stream"), ("to", "2"), ("content", "Private channel")]
    let outside ← call store carol "GET" ["messages"] #[("message_ids", "[3,4]")]
    check ((arrayFor outside "messages").isEmpty) "Carol can see private content"
    let _ ← call store alice "DELETE" ["messages", "1", "reactions"] #[("emoji_name", "thumbs_up")]
    let _ ← call store alice "DELETE" ["messages", "1"]
    let gone ← call store bob "GET" ["messages"] #[("message_ids", "[1]")]
    check ((arrayFor gone "messages").isEmpty) "deleted message can be fetched"
  finally
    store.close

  -- Simulate legacy pre-0002 row with empty rendered_content and verify startup backfill
  let _ ← Lip.Test.queryRawSql databaseUrl "UPDATE lip.messages SET rendered_content = '' WHERE id = 2"
  let reloaded ← Store.open databaseUrl {}
  try
    let state ← reloaded.read
    check ((state.message? 1).isNone) "deleted message reappeared after PostgreSQL reload"
    check ((state.message? 2).any fun m => m.content == "Thread reply" && m.renderedContent.contains "Thread reply")
      "thread reply and backfilled rendered_content persisted"
    check ((state.message? 3).any (·.recipient == .direct #[1, 2])) "DM recipient did not persist"
    check ((state.message? 4).any (·.recipient == .channel 2)) "private channel message did not persist"
    let stats ← reloaded.poolStats
    check (stats.configuredSize == 8 && stats.active == 0) "pool stats idle after reads"
  finally
    reloaded.close
  IO.println "Lip messaging PostgreSQL smoke passed"
