INSERT INTO lip.channels (
  id, name, description, is_private, is_archived, is_web_public,
  history_public_to_subscribers, subscribers, creator_id, created_at, settings
) VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11)
ON CONFLICT (id) DO UPDATE SET
  name = EXCLUDED.name,
  description = EXCLUDED.description,
  is_private = EXCLUDED.is_private,
  is_archived = EXCLUDED.is_archived,
  is_web_public = EXCLUDED.is_web_public,
  history_public_to_subscribers = EXCLUDED.history_public_to_subscribers,
  subscribers = EXCLUDED.subscribers,
  creator_id = EXCLUDED.creator_id,
  created_at = EXCLUDED.created_at,
  settings = EXCLUDED.settings;
