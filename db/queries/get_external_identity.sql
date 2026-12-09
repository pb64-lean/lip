SELECT provider, issuer, subject, email, user_id, linked_at
FROM lip.external_identities
WHERE issuer = $1 AND subject = $2;
