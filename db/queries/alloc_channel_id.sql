UPDATE lip.realm SET next_channel_id = next_channel_id + 1 WHERE id = 1 RETURNING next_channel_id - 1 AS id;
