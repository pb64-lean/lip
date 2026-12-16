INSERT INTO lip.external_identities (issuer, subject, provider, email, user_id, linked_at)
VALUES ($1, $2, $3, $4, $5, $6)
ON CONFLICT (issuer, subject) DO UPDATE SET
  email = EXCLUDED.email
WHERE external_identities.provider = EXCLUDED.provider
  AND external_identities.user_id = EXCLUDED.user_id
RETURNING user_id;
