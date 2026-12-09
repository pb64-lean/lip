SELECT COALESCE(SUM(size), 0)::bigint AS total FROM lip.uploads;
