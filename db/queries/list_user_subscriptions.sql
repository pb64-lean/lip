SELECT user_id, channel_id, history_start_id, settings
FROM lip.subscriptions
WHERE user_id = $1
ORDER BY channel_id;
