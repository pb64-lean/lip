CREATE SCHEMA IF NOT EXISTS lip;

DO $$
BEGIN
  IF NOT EXISTS (
    SELECT 1
    FROM pg_catalog.pg_type t
    JOIN pg_catalog.pg_namespace n ON n.oid = t.typnamespace
    WHERE n.nspname = 'lip' AND t.typname = 'recipient_kind'
  ) THEN
    CREATE TYPE lip.recipient_kind AS ENUM ('channel', 'direct');
  END IF;
END
$$;

CREATE TABLE IF NOT EXISTS lip.realm (
  id SMALLINT PRIMARY KEY CHECK (id = 1),
  realm_name TEXT NOT NULL,
  realm_settings JSONB NOT NULL DEFAULT '{}'::jsonb,
  default_channel_ids BIGINT[] NOT NULL DEFAULT ARRAY[]::bigint[],
  next_user_id BIGINT NOT NULL DEFAULT 1 CHECK (next_user_id >= 1),
  next_channel_id BIGINT NOT NULL DEFAULT 1 CHECK (next_channel_id >= 1),
  next_message_id BIGINT NOT NULL DEFAULT 1 CHECK (next_message_id >= 1),
  next_draft_id BIGINT NOT NULL DEFAULT 1 CHECK (next_draft_id >= 1),
  next_scheduled_message_id BIGINT NOT NULL DEFAULT 1 CHECK (next_scheduled_message_id >= 1),
  next_reminder_id BIGINT NOT NULL DEFAULT 1 CHECK (next_reminder_id >= 1),
  next_upload_id BIGINT NOT NULL DEFAULT 1 CHECK (next_upload_id >= 1)
);

CREATE TABLE IF NOT EXISTS lip.users (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  email TEXT NOT NULL UNIQUE,
  full_name TEXT NOT NULL,
  api_key TEXT NOT NULL DEFAULT '',
  password_hash TEXT NOT NULL DEFAULT '',
  active BOOLEAN NOT NULL DEFAULT TRUE,
  role INTEGER NOT NULL DEFAULT 400,
  joined_at BIGINT NOT NULL DEFAULT 0,
  avatar_url TEXT,
  is_bot BOOLEAN NOT NULL DEFAULT FALSE,
  bot_owner_id BIGINT,
  settings JSONB NOT NULL DEFAULT '{}'::jsonb
);

CREATE TABLE IF NOT EXISTS lip.sessions (
  token TEXT PRIMARY KEY,
  csrf TEXT NOT NULL,
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  expires_at BIGINT NOT NULL
);
CREATE INDEX IF NOT EXISTS sessions_user_id_idx ON lip.sessions(user_id);

CREATE TABLE IF NOT EXISTS lip.external_identities (
  issuer TEXT NOT NULL,
  subject TEXT NOT NULL,
  provider TEXT NOT NULL,
  email TEXT NOT NULL,
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  linked_at BIGINT NOT NULL DEFAULT 0,
  PRIMARY KEY (issuer, subject)
);
CREATE INDEX IF NOT EXISTS external_identities_user_id_idx ON lip.external_identities(user_id);
-- Apply to existing installations too. Conflicting legacy links require review,
-- never choose a winning identity automatically.
CREATE UNIQUE INDEX IF NOT EXISTS external_identities_provider_user_idx
  ON lip.external_identities(provider, user_id);
CREATE UNIQUE INDEX IF NOT EXISTS external_identities_provider_subject_idx
  ON lip.external_identities(provider, subject);

CREATE TABLE IF NOT EXISTS lip.oauth_grants (
  provider TEXT NOT NULL,
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  issuer TEXT NOT NULL,
  subject TEXT NOT NULL,
  scopes TEXT[] NOT NULL DEFAULT ARRAY[]::text[],
  encrypted_token TEXT NOT NULL,
  expires_at BIGINT,
  updated_at BIGINT NOT NULL DEFAULT 0,
  PRIMARY KEY (provider, user_id)
);

CREATE TABLE IF NOT EXISTS lip.channels (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  name TEXT NOT NULL,
  description TEXT NOT NULL DEFAULT '',
  is_private BOOLEAN NOT NULL DEFAULT FALSE,
  is_archived BOOLEAN NOT NULL DEFAULT FALSE,
  is_web_public BOOLEAN NOT NULL DEFAULT FALSE,
  history_public_to_subscribers BOOLEAN NOT NULL DEFAULT TRUE,
  subscribers BIGINT[] NOT NULL DEFAULT ARRAY[]::bigint[],
  creator_id BIGINT NOT NULL,
  created_at BIGINT NOT NULL DEFAULT 0,
  settings JSONB NOT NULL DEFAULT '{}'::jsonb
);

CREATE TABLE IF NOT EXISTS lip.channel_folders (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  name TEXT NOT NULL,
  description TEXT NOT NULL DEFAULT '',
  creator_id BIGINT NOT NULL,
  created_at BIGINT NOT NULL DEFAULT 0,
  sort_order INTEGER NOT NULL DEFAULT 0,
  is_archived BOOLEAN NOT NULL DEFAULT FALSE
);

CREATE TABLE IF NOT EXISTS lip.subscriptions (
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  channel_id BIGINT NOT NULL REFERENCES lip.channels(id) ON DELETE CASCADE,
  history_start_id BIGINT NOT NULL DEFAULT 0,
  settings JSONB NOT NULL DEFAULT '{}'::jsonb,
  PRIMARY KEY (user_id, channel_id)
);
CREATE INDEX IF NOT EXISTS subscriptions_channel_id_idx ON lip.subscriptions(channel_id);

CREATE TABLE IF NOT EXISTS lip.messages (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  sender_id BIGINT NOT NULL,
  recipient_kind lip.recipient_kind NOT NULL,
  channel_id BIGINT,
  direct_user_ids BIGINT[] NOT NULL DEFAULT ARRAY[]::bigint[],
  topic TEXT NOT NULL DEFAULT '',
  content TEXT NOT NULL,
  timestamp BIGINT NOT NULL,
  client TEXT NOT NULL DEFAULT 'API',
  delivered_to BIGINT[] NOT NULL DEFAULT ARRAY[]::bigint[],
  last_edit_timestamp BIGINT,
  last_moved_timestamp BIGINT,
  edit_history JSONB NOT NULL DEFAULT '[]'::jsonb,
  reactions JSONB NOT NULL DEFAULT '[]'::jsonb,
  flags JSONB NOT NULL DEFAULT '[]'::jsonb
);
CREATE INDEX IF NOT EXISTS messages_channel_topic_id_idx ON lip.messages(channel_id, topic, id);
CREATE INDEX IF NOT EXISTS messages_sender_id_idx ON lip.messages(sender_id);

CREATE TABLE IF NOT EXISTS lip.topic_prefs (
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  channel_id BIGINT NOT NULL REFERENCES lip.channels(id) ON DELETE CASCADE,
  topic TEXT NOT NULL,
  visibility_policy INTEGER NOT NULL,
  last_updated BIGINT NOT NULL,
  PRIMARY KEY (user_id, channel_id, topic)
);

CREATE TABLE IF NOT EXISTS lip.user_statuses (
  user_id BIGINT PRIMARY KEY REFERENCES lip.users(id) ON DELETE CASCADE,
  text TEXT NOT NULL DEFAULT '',
  emoji_name TEXT NOT NULL DEFAULT '',
  emoji_code TEXT NOT NULL DEFAULT '',
  reaction_type TEXT NOT NULL DEFAULT 'unicode_emoji'
);

CREATE TABLE IF NOT EXISTS lip.drafts (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  recipient_kind lip.recipient_kind NOT NULL,
  channel_id BIGINT,
  direct_user_ids BIGINT[] NOT NULL DEFAULT ARRAY[]::bigint[],
  topic TEXT NOT NULL DEFAULT '',
  content TEXT NOT NULL,
  timestamp BIGINT NOT NULL
);
CREATE INDEX IF NOT EXISTS drafts_user_id_idx ON lip.drafts(user_id);

CREATE TABLE IF NOT EXISTS lip.scheduled_messages (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  recipient_kind lip.recipient_kind NOT NULL,
  channel_id BIGINT,
  direct_user_ids BIGINT[] NOT NULL DEFAULT ARRAY[]::bigint[],
  topic TEXT NOT NULL DEFAULT '',
  content TEXT NOT NULL,
  delivery_at BIGINT NOT NULL,
  client TEXT NOT NULL DEFAULT 'API',
  read_by_sender BOOLEAN NOT NULL DEFAULT FALSE,
  failed BOOLEAN NOT NULL DEFAULT FALSE
);
CREATE INDEX IF NOT EXISTS scheduled_messages_delivery_idx ON lip.scheduled_messages(delivery_at);

CREATE TABLE IF NOT EXISTS lip.reminders (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  user_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  message_id BIGINT NOT NULL,
  scheduled_at BIGINT NOT NULL,
  note TEXT NOT NULL DEFAULT '',
  failed BOOLEAN NOT NULL DEFAULT FALSE
);
CREATE INDEX IF NOT EXISTS reminders_scheduled_idx ON lip.reminders(scheduled_at);

CREATE TABLE IF NOT EXISTS lip.uploads (
  id BIGINT PRIMARY KEY CHECK (id >= 1),
  owner_id BIGINT NOT NULL REFERENCES lip.users(id) ON DELETE CASCADE,
  path TEXT NOT NULL UNIQUE,
  file_name TEXT NOT NULL,
  content_type TEXT NOT NULL,
  size BIGINT NOT NULL,
  timestamp BIGINT NOT NULL
);
CREATE INDEX IF NOT EXISTS uploads_owner_id_idx ON lip.uploads(owner_id);
