SELECT token, csrf, user_id, expires_at
FROM lip.sessions
ORDER BY expires_at, token;
