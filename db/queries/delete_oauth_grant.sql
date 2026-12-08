DELETE FROM lip.oauth_grants WHERE provider = $1 AND user_id = $2;
