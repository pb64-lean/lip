UPDATE lip.realm SET next_reminder_id = next_reminder_id + 1 WHERE id = 1 RETURNING next_reminder_id - 1 AS id;
