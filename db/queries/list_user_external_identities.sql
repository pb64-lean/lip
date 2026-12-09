SELECT provider, issuer, subject, email, user_id, linked_at
FROM lip.external_identities
WHERE user_id = $1
ORDER BY issuer, subject;
