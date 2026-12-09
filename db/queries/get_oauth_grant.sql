SELECT provider, issuer, subject, user_id, scopes, encrypted_token, expires_at, updated_at
FROM lip.oauth_grants
WHERE provider = $1 AND user_id = $2;
