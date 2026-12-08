SELECT id, name, description, creator_id, created_at, sort_order, is_archived
FROM lip.channel_folders
ORDER BY sort_order, id;
