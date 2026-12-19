SELECT
  id, sender_id, recipient_kind, channel_id, direct_user_ids, topic, content,
  rendered_content, timestamp, client, delivered_to, attachment_paths,
  jsonb_build_object(
    'last_edit_timestamp', last_edit_timestamp,
    'last_moved_timestamp', last_moved_timestamp,
    'edit_history', edit_history,
    'reactions', reactions,
    'flags', flags
  ) AS metadata
FROM lip.messages
WHERE attachment_paths @> jsonb_build_array($1::text) OR attachment_paths IS NULL
ORDER BY id;
