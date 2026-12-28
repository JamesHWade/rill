-- One question at a time. Scope permission separately for each feature and
-- its current destination. Replacing or clearing it discards the prior text.
CREATE TABLE reading_questions (
  reader_id TEXT PRIMARY KEY REFERENCES readers(reader_id) ON DELETE CASCADE,
  question_id TEXT NOT NULL,
  question TEXT NOT NULL CHECK (char_length(question) BETWEEN 1 AND 400),
  orientation TEXT NOT NULL,
  newsletter TEXT NOT NULL,
  started_at TIMESTAMPTZ NOT NULL
);
