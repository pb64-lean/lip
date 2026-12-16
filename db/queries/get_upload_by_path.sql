SELECT id, owner_id, path, file_name, content_type, size, timestamp
FROM lip.uploads
WHERE path = $1 AND NOT deletion_pending;
