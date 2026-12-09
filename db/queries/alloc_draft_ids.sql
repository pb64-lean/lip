UPDATE lip.realm SET next_draft_id = next_draft_id + $1 WHERE id = 1 RETURNING next_draft_id - $1 AS start_id;
