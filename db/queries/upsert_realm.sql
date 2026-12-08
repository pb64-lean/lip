INSERT INTO lip.realm (
  id, realm_name, realm_settings, default_channel_ids,
  next_user_id, next_channel_id, next_message_id, next_draft_id,
  next_scheduled_message_id, next_reminder_id, next_upload_id
) VALUES (1, $1, $2, $3, $4, $5, $6, $7, $8, $9, $10)
ON CONFLICT (id) DO UPDATE SET
  realm_name = EXCLUDED.realm_name,
  realm_settings = EXCLUDED.realm_settings,
  default_channel_ids = EXCLUDED.default_channel_ids,
  next_user_id = EXCLUDED.next_user_id,
  next_channel_id = EXCLUDED.next_channel_id,
  next_message_id = EXCLUDED.next_message_id,
  next_draft_id = EXCLUDED.next_draft_id,
  next_scheduled_message_id = EXCLUDED.next_scheduled_message_id,
  next_reminder_id = EXCLUDED.next_reminder_id,
  next_upload_id = EXCLUDED.next_upload_id;
