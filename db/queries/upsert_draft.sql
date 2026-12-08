INSERT INTO lip.drafts (
  id, user_id, recipient_kind, channel_id, direct_user_ids, topic, content, timestamp
) VALUES ($1, $2, $3, $4, $5, $6, $7, $8)
ON CONFLICT (id) DO UPDATE SET
  user_id = EXCLUDED.user_id,
  recipient_kind = EXCLUDED.recipient_kind,
  channel_id = EXCLUDED.channel_id,
  direct_user_ids = EXCLUDED.direct_user_ids,
  topic = EXCLUDED.topic,
  content = EXCLUDED.content,
  timestamp = EXCLUDED.timestamp;
