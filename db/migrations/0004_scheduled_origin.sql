-- Delivery has no request Host header when the realm has no configured origin.
ALTER TABLE lip.scheduled_messages ADD COLUMN IF NOT EXISTS origin TEXT;
