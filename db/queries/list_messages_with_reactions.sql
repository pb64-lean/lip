SELECT
  id, sender_id, recipient_kind, channel_id, direct_user_ids, topic, content,
  rendered_content, timestamp, client, delivered_to,
  jsonb_build_object(
    'last_edit_timestamp', last_edit_timestamp,
    'last_moved_timestamp', last_moved_timestamp,
    'edit_history', edit_history,
    'reactions', reactions,
    'flags', flags
  ) AS metadata
FROM lip.messages
WHERE jsonb_array_length(reactions) > 0
ORDER BY id;
