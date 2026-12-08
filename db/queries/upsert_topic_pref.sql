INSERT INTO lip.topic_prefs (user_id, channel_id, topic, visibility_policy, last_updated)
VALUES ($1, $2, $3, $4, $5)
ON CONFLICT (user_id, channel_id, topic) DO UPDATE SET
  visibility_policy = EXCLUDED.visibility_policy,
  last_updated = EXCLUDED.last_updated;
