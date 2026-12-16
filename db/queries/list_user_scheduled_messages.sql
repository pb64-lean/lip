SELECT
  id, user_id, recipient_kind, channel_id, direct_user_ids, topic, content,
  delivery_at, client, read_by_sender, failed, origin
FROM lip.scheduled_messages
WHERE user_id = $1
ORDER BY delivery_at, id;
