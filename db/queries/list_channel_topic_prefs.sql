SELECT user_id, channel_id, topic, visibility_policy, last_updated
FROM lip.topic_prefs
WHERE channel_id = $1 AND LOWER(topic) = LOWER($2);
