SELECT topic, MAX(id) AS max_id
FROM lip.messages
WHERE recipient_kind = 'channel'
  AND channel_id = $1
  AND ($2 OR sender_id = $3 OR $3 = ANY(delivered_to) OR id >= $4)
GROUP BY topic
ORDER BY max_id DESC;
