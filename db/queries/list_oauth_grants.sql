SELECT provider, issuer, subject, user_id, scopes, encrypted_token, expires_at, updated_at
FROM lip.oauth_grants
ORDER BY user_id, provider;
