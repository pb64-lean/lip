SELECT id, user_id, message_id, scheduled_at, note, failed
FROM lip.reminders
WHERE NOT failed AND scheduled_at <= $1
ORDER BY scheduled_at, id
LIMIT 100;
