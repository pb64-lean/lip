SELECT provider, issuer, subject, email, user_id, linked_at
FROM lip.external_identities
ORDER BY user_id, issuer, subject;
