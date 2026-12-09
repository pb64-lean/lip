UPDATE lip.realm SET next_user_id = next_user_id + 1 WHERE id = 1 RETURNING next_user_id - 1 AS id;
