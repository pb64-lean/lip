UPDATE lip.scheduled_messages SET failed = TRUE
WHERE id = $1 AND NOT failed AND delivery_at <= $2;
