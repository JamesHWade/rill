-- A citation outlives both the highlight and the feed subscription.
CREATE TABLE passage_links (
  reader_id TEXT NOT NULL REFERENCES readers(reader_id) ON DELETE CASCADE,
  passage_id TEXT NOT NULL,
  document_id TEXT NOT NULL REFERENCES documents(document_id) ON DELETE CASCADE,
  passage TEXT NOT NULL,
  occurrence INTEGER NOT NULL CHECK (occurrence > 0),
  PRIMARY KEY (reader_id, passage_id)
);
CREATE INDEX passage_links_document ON passage_links (reader_id, document_id);
