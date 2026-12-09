DELETE FROM lip.sessions WHERE user_id = $1 AND token <> $2;
