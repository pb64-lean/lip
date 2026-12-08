SELECT id, user_id, recipient_kind, channel_id, direct_user_ids, topic, content, timestamp
FROM lip.drafts
ORDER BY id;
