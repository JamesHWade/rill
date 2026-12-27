-- Suggested sites a Reader has added or turned down, so neither is offered again.
CREATE TABLE settled_sites (
  reader_id text NOT NULL REFERENCES readers(reader_id) ON DELETE CASCADE,
  host text NOT NULL,
  settled_at timestamptz NOT NULL DEFAULT now(),
  PRIMARY KEY (reader_id, host)
);
