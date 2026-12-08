INSERT INTO lip.reminders (id, user_id, message_id, scheduled_at, note, failed)
VALUES ($1, $2, $3, $4, $5, $6)
ON CONFLICT (id) DO UPDATE SET
  user_id = EXCLUDED.user_id,
  message_id = EXCLUDED.message_id,
  scheduled_at = EXCLUDED.scheduled_at,
  note = EXCLUDED.note,
  failed = EXCLUDED.failed;
