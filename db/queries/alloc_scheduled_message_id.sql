UPDATE lip.realm SET next_scheduled_message_id = next_scheduled_message_id + 1 WHERE id = 1 RETURNING next_scheduled_message_id - 1 AS id;
