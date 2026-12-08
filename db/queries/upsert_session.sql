INSERT INTO lip.sessions (token, csrf, user_id, expires_at)
VALUES ($1, $2, $3, $4)
ON CONFLICT (token) DO UPDATE SET
  csrf = EXCLUDED.csrf,
  user_id = EXCLUDED.user_id,
  expires_at = EXCLUDED.expires_at;
