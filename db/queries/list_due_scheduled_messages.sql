SELECT
  id, user_id, recipient_kind, channel_id, direct_user_ids, topic, content,
  delivery_at, client, read_by_sender, failed, origin
FROM lip.scheduled_messages
WHERE NOT failed AND delivery_at <= $1
ORDER BY delivery_at, id
LIMIT 100;
