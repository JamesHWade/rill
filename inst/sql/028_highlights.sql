-- Passages a Reader marked, with their own notes. They are the Reader's words
-- about a source, so they stay apart from Documents and from what an agent wrote.
CREATE TABLE highlights (
  reader_id TEXT NOT NULL REFERENCES readers(reader_id) ON DELETE CASCADE,
  highlight_id TEXT NOT NULL,
  -- The copy the Reader was reading. It never changes, so the passage stays in it.
  document_id TEXT NOT NULL REFERENCES documents(document_id) ON DELETE CASCADE,
  passage TEXT NOT NULL,
  -- Which one, when the story says the same thing more than once.
  occurrence INTEGER NOT NULL,
  occurrences INTEGER NOT NULL,
  position INTEGER NOT NULL,
  note TEXT,
  created_at TIMESTAMPTZ NOT NULL,
  updated_at TIMESTAMPTZ NOT NULL,
  PRIMARY KEY (reader_id, highlight_id),
  CHECK (occurrence BETWEEN 1 AND occurrences)
);

CREATE INDEX highlights_updated_idx ON highlights (reader_id, updated_at DESC);
CREATE INDEX highlights_document_idx ON highlights (document_id);
