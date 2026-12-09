SELECT user_id, channel_id, topic, visibility_policy, last_updated
FROM lip.topic_prefs
WHERE user_id = $1
ORDER BY channel_id, topic;
