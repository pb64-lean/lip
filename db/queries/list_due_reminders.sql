SELECT id, scheduled_at
FROM lip.reminders
WHERE NOT failed AND scheduled_at <= $1
  AND (scheduled_at, id) > ($2, $3)
ORDER BY scheduled_at, id
LIMIT 100;
