-- An address that a Feed permanently moved away from still identifies it.
CREATE TABLE feed_url_aliases (
  url text PRIMARY KEY,
  feed_id text NOT NULL REFERENCES feeds(feed_id) ON DELETE CASCADE,
  created_at timestamptz NOT NULL DEFAULT now()
);

CREATE INDEX feed_url_aliases_feed_idx ON feed_url_aliases (feed_id);
