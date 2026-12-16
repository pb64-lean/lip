DELETE FROM lip.uploads
WHERE id = $1 AND path = $2 AND deletion_pending
RETURNING id;
