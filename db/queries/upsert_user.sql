INSERT INTO lip.users (
  id, email, full_name, api_key, password_hash, active, role,
  joined_at, avatar_url, is_bot, bot_owner_id, settings
) VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12)
ON CONFLICT (id) DO UPDATE SET
  email = EXCLUDED.email,
  full_name = EXCLUDED.full_name,
  api_key = EXCLUDED.api_key,
  password_hash = EXCLUDED.password_hash,
  active = EXCLUDED.active,
  role = EXCLUDED.role,
  joined_at = EXCLUDED.joined_at,
  avatar_url = EXCLUDED.avatar_url,
  is_bot = EXCLUDED.is_bot,
  bot_owner_id = EXCLUDED.bot_owner_id,
  settings = EXCLUDED.settings;
