SELECT user_id, channel_id, topic, visibility_policy, last_updated
FROM lip.topic_prefs
ORDER BY user_id, channel_id, topic;
