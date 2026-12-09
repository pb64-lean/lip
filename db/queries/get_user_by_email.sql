SELECT
  id, email, full_name, api_key, password_hash, active, role,
  joined_at, avatar_url, is_bot, bot_owner_id, settings
FROM lip.users
WHERE LOWER(email) = LOWER($1)
LIMIT 1;
