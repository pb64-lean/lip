ALTER TABLE lip.messages
  ADD COLUMN IF NOT EXISTS rendered_content TEXT NOT NULL DEFAULT '';

CREATE INDEX IF NOT EXISTS messages_channel_id_idx
  ON lip.messages(channel_id, id);

CREATE INDEX IF NOT EXISTS messages_fts_idx
  ON lip.messages USING GIN (to_tsvector('simple', topic || ' ' || content));

CREATE INDEX IF NOT EXISTS sessions_expires_at_idx
  ON lip.sessions(expires_at);
