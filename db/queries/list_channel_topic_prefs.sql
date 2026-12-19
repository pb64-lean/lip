SELECT user_id, channel_id, topic, visibility_policy, last_updated
FROM lip.topic_prefs
WHERE channel_id = $1 AND lower(topic COLLATE "C") = lower($2::text COLLATE "C");
