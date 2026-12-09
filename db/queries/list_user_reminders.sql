SELECT id, user_id, message_id, scheduled_at, note, failed
FROM lip.reminders
WHERE user_id = $1
ORDER BY scheduled_at, id;
