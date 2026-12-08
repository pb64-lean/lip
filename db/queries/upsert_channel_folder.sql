INSERT INTO lip.channel_folders (
  id, name, description, creator_id, created_at, sort_order, is_archived
) VALUES ($1, $2, $3, $4, $5, $6, $7)
ON CONFLICT (id) DO UPDATE SET
  name = EXCLUDED.name,
  description = EXCLUDED.description,
  creator_id = EXCLUDED.creator_id,
  created_at = EXCLUDED.created_at,
  sort_order = EXCLUDED.sort_order,
  is_archived = EXCLUDED.is_archived;
