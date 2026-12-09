SELECT id, user_id, message_id, scheduled_at, note, failed
FROM lip.reminders
WHERE id = $1;
