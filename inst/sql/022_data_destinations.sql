-- What a Reader agreed to send, and where. Orientation and questions are
-- separate choices, because Orientation sends stories without being asked.
ALTER TABLE orientation_destination_settings
  RENAME TO data_destination_settings;
ALTER TABLE data_destination_settings
  ADD COLUMN purpose TEXT NOT NULL DEFAULT 'orientation'
  CHECK (purpose IN ('orientation', 'questions'));
ALTER TABLE data_destination_settings ALTER COLUMN purpose DROP DEFAULT;
ALTER TABLE data_destination_settings
  DROP CONSTRAINT orientation_destination_settings_pkey,
  ADD PRIMARY KEY (reader_id, purpose);
