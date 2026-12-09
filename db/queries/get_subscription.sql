SELECT user_id, channel_id, history_start_id, settings
FROM lip.subscriptions
WHERE user_id = $1 AND channel_id = $2;
