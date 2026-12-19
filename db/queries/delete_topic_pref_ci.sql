DELETE FROM lip.topic_prefs
WHERE user_id = $1 AND channel_id = $2 AND lower(topic COLLATE "C") = lower($3::text COLLATE "C");
