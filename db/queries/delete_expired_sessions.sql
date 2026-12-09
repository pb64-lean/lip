DELETE FROM lip.sessions WHERE expires_at <= $1;
