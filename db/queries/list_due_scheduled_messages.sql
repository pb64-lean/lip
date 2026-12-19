SELECT id, delivery_at
FROM lip.scheduled_messages
WHERE NOT failed AND delivery_at <= $1
  AND (delivery_at, id) > ($2, $3)
ORDER BY delivery_at, id
LIMIT 100;
