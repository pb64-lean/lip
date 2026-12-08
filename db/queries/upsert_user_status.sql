INSERT INTO lip.user_statuses (user_id, text, emoji_name, emoji_code, reaction_type)
VALUES ($1, $2, $3, $4, $5)
ON CONFLICT (user_id) DO UPDATE SET
  text = EXCLUDED.text,
  emoji_name = EXCLUDED.emoji_name,
  emoji_code = EXCLUDED.emoji_code,
  reaction_type = EXCLUDED.reaction_type;
