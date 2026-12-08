import Pg

namespace Lip.Test

open Std.Async

/-- Extract `--url URL` from `pg_live_test` runner arguments (ignoring `--migration PATH` pairs). -/
def parseDatabaseUrl (args : List String) : IO String :=
  go args none
where
  go : List String → Option String → IO String
    | [], some url =>
      if url.isEmpty then throw (IO.userError "Empty --url argument")
      else pure url
    | [], none => throw (IO.userError "Expected --url URL argument")
    | "--url" :: url :: rest, _ => go rest (some url)
    | "--migration" :: _ :: rest, found => go rest found
    | arg :: _, _ => throw (IO.userError s!"Unexpected test runner argument: {arg}")

/-- Execute raw SQL against `databaseUrl` for test setup or direct table inspection. -/
def queryRawSql (databaseUrl sql : String) : IO (Array Pg.Rows) := do
  let cfg ← match Pg.ConnectConfig.parseUri databaseUrl with
    | .ok c => pure c
    | .error err => throw (IO.userError s!"Invalid test PostgreSQL URL: {err}")
  Async.block do
    let conn ← Pg.connect cfg
    try
      match ← conn.query sql with
      | .ok rows => pure rows
      | .error err => throw (IO.userError s!"Test SQL failed: {err}")
    finally
      try conn.close catch _ => pure ()

/-- Clear all rows in the `lip` schema between independent subtests sharing one cluster. -/
def resetLipTables (databaseUrl : String) : IO Unit := do
  let _ ← queryRawSql databaseUrl
    "TRUNCATE lip.realm, lip.users, lip.channels, lip.channel_folders, lip.messages, \
     lip.sessions, lip.external_identities, lip.oauth_grants, lip.subscriptions, \
     lip.topic_prefs, lip.user_statuses, lip.drafts, lip.scheduled_messages, \
     lip.reminders, lip.uploads CASCADE"
  pure ()

end Lip.Test
