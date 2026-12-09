UPDATE lip.realm SET next_upload_id = next_upload_id + 1 WHERE id = 1 RETURNING next_upload_id - 1 AS id;
