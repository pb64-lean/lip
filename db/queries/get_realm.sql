SELECT
  realm_name,
  realm_settings,
  default_channel_ids,
  next_user_id,
  next_channel_id,
  next_message_id,
  next_draft_id,
  next_scheduled_message_id,
  next_reminder_id,
  next_upload_id
FROM lip.realm
WHERE id = 1;
