SELECT id
FROM lip.messages
WHERE recipient_kind = 'channel'
  AND channel_id = $1
  AND lower(topic COLLATE "C") = lower($2::text COLLATE "C")
  AND ($3 OR $4 = ANY(delivered_to) OR id >= $5)
LIMIT 1;
