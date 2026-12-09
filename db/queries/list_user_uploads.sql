SELECT id, owner_id, path, file_name, content_type, size, timestamp
FROM lip.uploads
WHERE owner_id = $1
ORDER BY id;
