UPDATE lip.realm SET next_message_id = next_message_id + 1 WHERE id = 1 RETURNING next_message_id - 1 AS id;
