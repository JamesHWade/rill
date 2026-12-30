-- A page a Reader adds from a link preview is theirs alone, like one their
-- browser captured, but Rill fetched it, and its record says so.
ALTER TABLE documents
  DROP CONSTRAINT documents_scope_check;

ALTER TABLE documents
  ADD CONSTRAINT documents_scope_check CHECK (
    (
      acquisition_method IN ('browser_capture', 'link_capture')
      AND reader_id IS NOT NULL
    )
    OR
    (
      acquisition_method NOT IN ('browser_capture', 'link_capture')
      AND reader_id IS NULL
    )
  );
