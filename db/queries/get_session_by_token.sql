SELECT token, csrf, user_id, expires_at
FROM lip.sessions
WHERE token = $1 AND expires_at > $2;
