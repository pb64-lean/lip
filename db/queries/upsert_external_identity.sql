INSERT INTO lip.external_identities (issuer, subject, provider, email, user_id, linked_at)
VALUES ($1, $2, $3, $4, $5, $6)
ON CONFLICT (issuer, subject) DO UPDATE SET
  provider = EXCLUDED.provider,
  email = EXCLUDED.email,
  user_id = EXCLUDED.user_id,
  linked_at = EXCLUDED.linked_at;
