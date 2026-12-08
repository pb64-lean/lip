INSERT INTO lip.subscriptions (user_id, channel_id, history_start_id, settings)
VALUES ($1, $2, $3, $4)
ON CONFLICT (user_id, channel_id) DO UPDATE SET
  history_start_id = EXCLUDED.history_start_id,
  settings = EXCLUDED.settings;
