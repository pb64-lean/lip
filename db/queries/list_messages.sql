SELECT
  id, sender_id, recipient_kind, channel_id, direct_user_ids, topic, content,
  timestamp, client, delivered_to, last_edit_timestamp, last_moved_timestamp,
  edit_history, reactions, flags
FROM lip.messages
ORDER BY id;
