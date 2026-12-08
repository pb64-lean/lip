INSERT INTO lip.uploads (id, owner_id, path, file_name, content_type, size, timestamp)
VALUES ($1, $2, $3, $4, $5, $6, $7)
ON CONFLICT (id) DO UPDATE SET
  owner_id = EXCLUDED.owner_id,
  path = EXCLUDED.path,
  file_name = EXCLUDED.file_name,
  content_type = EXCLUDED.content_type,
  size = EXCLUDED.size,
  timestamp = EXCLUDED.timestamp;
