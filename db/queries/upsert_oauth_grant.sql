INSERT INTO lip.oauth_grants (
  provider, user_id, issuer, subject, scopes, encrypted_token, expires_at, updated_at
) VALUES ($1, $2, $3, $4, $5, $6, $7, $8)
ON CONFLICT (provider, user_id) DO UPDATE SET
  issuer = EXCLUDED.issuer,
  subject = EXCLUDED.subject,
  scopes = EXCLUDED.scopes,
  encrypted_token = EXCLUDED.encrypted_token,
  expires_at = EXCLUDED.expires_at,
  updated_at = EXCLUDED.updated_at;
