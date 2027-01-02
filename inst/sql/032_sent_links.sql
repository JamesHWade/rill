-- A link that a Reader sent and Rill has no text for yet. The story is listed
-- without a Document. Once a Document of theirs arrives, this row goes.
CREATE TABLE sent_links (
  reader_id TEXT NOT NULL REFERENCES readers(reader_id) ON DELETE CASCADE,
  entry_id TEXT NOT NULL REFERENCES entries(entry_id) ON DELETE CASCADE,
  url TEXT NOT NULL,
  sent_from TEXT NOT NULL,
  sent_at TIMESTAMPTZ NOT NULL,
  attempts INTEGER NOT NULL DEFAULT 0 CHECK (attempts >= 0),
  -- When Rill may try next. NULL means that only the Reader can ask again.
  next_attempt_at TIMESTAMPTZ,
  -- Who is fetching the page now, so that two processes never both save it.
  token TEXT,
  -- Why there's no text, as one of the reasons Rill can explain.
  reason TEXT,
  PRIMARY KEY (reader_id, entry_id)
);

CREATE INDEX sent_links_entry_idx ON sent_links (entry_id);
CREATE INDEX sent_links_due_idx ON sent_links (next_attempt_at)
  WHERE next_attempt_at IS NOT NULL;
