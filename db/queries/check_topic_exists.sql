SELECT id
FROM lip.messages
WHERE recipient_kind = 'channel'
  AND channel_id = $1
  AND LOWER(topic) = LOWER($2)
  AND ($3 OR sender_id = $4 OR $4 = ANY(delivered_to) OR id >= $5)
LIMIT 1;
