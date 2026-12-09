SELECT provider, issuer, subject, user_id, scopes, encrypted_token, expires_at, updated_at
FROM lip.oauth_grants
WHERE user_id = $1
ORDER BY provider;
