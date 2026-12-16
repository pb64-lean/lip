INSERT INTO lip.scheduled_messages (
  id, user_id, recipient_kind, channel_id, direct_user_ids, topic, content,
  delivery_at, client, read_by_sender, failed, origin
) VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12)
ON CONFLICT (id) DO UPDATE SET
  user_id = EXCLUDED.user_id,
  recipient_kind = EXCLUDED.recipient_kind,
  channel_id = EXCLUDED.channel_id,
  direct_user_ids = EXCLUDED.direct_user_ids,
  topic = EXCLUDED.topic,
  content = EXCLUDED.content,
  delivery_at = EXCLUDED.delivery_at,
  client = EXCLUDED.client,
  read_by_sender = EXCLUDED.read_by_sender,
  failed = EXCLUDED.failed,
  origin = EXCLUDED.origin;
