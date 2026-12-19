INSERT INTO lip.messages (
  id, sender_id, recipient_kind, channel_id, direct_user_ids, topic, content,
  rendered_content, timestamp, client, delivered_to, last_edit_timestamp,
  last_moved_timestamp, edit_history, reactions, flags, attachment_paths
) VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12, $13, $14, $15, $16, $17)
ON CONFLICT (id) DO UPDATE SET
  sender_id = EXCLUDED.sender_id,
  recipient_kind = EXCLUDED.recipient_kind,
  channel_id = EXCLUDED.channel_id,
  direct_user_ids = EXCLUDED.direct_user_ids,
  topic = EXCLUDED.topic,
  content = EXCLUDED.content,
  rendered_content = EXCLUDED.rendered_content,
  timestamp = EXCLUDED.timestamp,
  client = EXCLUDED.client,
  delivered_to = EXCLUDED.delivered_to,
  last_edit_timestamp = EXCLUDED.last_edit_timestamp,
  last_moved_timestamp = EXCLUDED.last_moved_timestamp,
  edit_history = EXCLUDED.edit_history,
  reactions = EXCLUDED.reactions,
  flags = EXCLUDED.flags,
  attachment_paths = CASE WHEN messages.content = EXCLUDED.content
    THEN COALESCE(EXCLUDED.attachment_paths, messages.attachment_paths)
    ELSE EXCLUDED.attachment_paths END;
