SELECT
  id, name, description, is_private, is_archived, is_web_public,
  history_public_to_subscribers, subscribers, creator_id, created_at, settings
FROM lip.channels
WHERE LOWER(name) = LOWER($1)
LIMIT 1;
