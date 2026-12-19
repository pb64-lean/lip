-- Match Lean String.toLower independently of the database locale.
CREATE INDEX IF NOT EXISTS messages_channel_ascii_topic_id_idx
  ON lip.messages (channel_id, lower(topic COLLATE "C"), id);
CREATE INDEX IF NOT EXISTS topic_prefs_channel_ascii_topic_idx
  ON lip.topic_prefs (channel_id, lower(topic COLLATE "C"));

-- NULL identifies older messages whose Markdown still needs to be parsed.
ALTER TABLE lip.messages ADD COLUMN IF NOT EXISTS attachment_paths JSONB;
CREATE INDEX IF NOT EXISTS messages_attachment_paths_idx
  ON lip.messages USING GIN (attachment_paths);
-- Keep the startup check small once the backfill has finished.
CREATE INDEX IF NOT EXISTS messages_missing_attachment_paths_idx
  ON lip.messages (id) WHERE attachment_paths IS NULL;
