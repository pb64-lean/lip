SELECT user_id, text, emoji_name, emoji_code, reaction_type
FROM lip.user_statuses
WHERE user_id = $1;
