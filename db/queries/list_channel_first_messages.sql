SELECT channel_id, MIN(id) AS first_message_id
FROM lip.messages
WHERE recipient_kind = 'channel' AND channel_id IS NOT NULL
GROUP BY channel_id;
