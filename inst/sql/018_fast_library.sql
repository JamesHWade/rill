-- The queue reads newest or recently added stories straight from an index.
CREATE INDEX entries_queue_idx
  ON entries ((COALESCE(published_at, inserted_at)) DESC, entry_id);
CREATE INDEX entries_feed_queue_idx
  ON entries (feed_id, (COALESCE(published_at, inserted_at)) DESC, entry_id);
CREATE INDEX entries_inserted_idx ON entries (inserted_at DESC);
DROP INDEX entries_feed_published_idx;

CREATE INDEX entry_state_read_idx
  ON entry_state (reader_id, feed_id, entry_id) WHERE read_at IS NOT NULL;
CREATE INDEX entry_state_starred_idx
  ON entry_state (reader_id, entry_id) WHERE starred;
CREATE INDEX entry_state_saved_idx
  ON entry_state (reader_id, entry_id) WHERE saved;
DROP INDEX entry_state_reader_idx;

-- No query reads these; primary and unique keys cover every lookup.
DROP INDEX events_reader_time_idx;
DROP INDEX events_entry_time_idx;
DROP INDEX documents_content_hash_idx;
DROP INDEX documents_entry_received_idx;

-- Reading time becomes one event for each session and story.
INSERT INTO events (
  event_id, reader_id, entry_id, feed_id, session_id, event_type,
  happened_at, surface, payload
)
SELECT
  'reading-time:' || md5(concat_ws('|', reader_id, session_id, entry_id)),
  reader_id, entry_id, feed_id, session_id, 'reading_time',
  min(happened_at), min(surface),
  jsonb_build_object(
    'dwell_seconds',
    COALESCE(sum((payload ->> 'dwell_seconds')::numeric), 0)::integer
  )
FROM events
WHERE event_type = 'dwell_heartbeat' AND entry_id IS NOT NULL
GROUP BY reader_id, entry_id, feed_id, session_id;
DELETE FROM events WHERE event_type = 'dwell_heartbeat';

-- Superseded by documents, subscriptions, and feed Groups.
DROP TABLE article_documents;
DROP TABLE subscription_preferences;
DROP TRIGGER subscription_folder_group_trigger ON subscriptions;
DROP FUNCTION subscription_folder_group();

-- Nothing ever hid a story.
ALTER TABLE entry_state DROP COLUMN hidden;
