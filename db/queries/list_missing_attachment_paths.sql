SELECT id, content
FROM lip.messages
WHERE id > $1 AND attachment_paths IS NULL
ORDER BY id
LIMIT 200;
