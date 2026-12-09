SELECT id AS first_message_id
FROM lip.messages
WHERE recipient_kind = 'channel' AND channel_id = $1
ORDER BY id ASC
LIMIT 1;
