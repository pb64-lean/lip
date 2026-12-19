UPDATE lip.messages SET attachment_paths = $2
WHERE id = $1 AND attachment_paths IS NULL;
