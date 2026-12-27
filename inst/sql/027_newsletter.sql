-- An issue of the newsletter is Rill's own writing about a week of stories. It
-- has its own table, so it can never be mistaken for a source.
CREATE TABLE newsletter_issues (
  reader_id TEXT NOT NULL REFERENCES readers(reader_id) ON DELETE CASCADE,
  -- The Agent Run that wrote it. Runs expire and issues don't, so this isn't a
  -- foreign key.
  issue_id TEXT NOT NULL,
  style TEXT NOT NULL,
  title TEXT,
  body TEXT,
  sources JSONB NOT NULL DEFAULT '[]'::jsonb,
  -- Why there is nothing to read this time.
  skipped TEXT,
  story_count INTEGER NOT NULL,
  model TEXT NOT NULL,
  -- The stories came in between these two. Writing takes a while after that.
  covers_from TIMESTAMPTZ NOT NULL,
  covers_to TIMESTAMPTZ NOT NULL,
  written_at TIMESTAMPTZ NOT NULL,
  opened_at TIMESTAMPTZ,
  PRIMARY KEY (reader_id, issue_id),
  CHECK ((title IS NOT NULL AND body IS NOT NULL) <> (skipped IS NOT NULL))
);

CREATE INDEX newsletter_issues_written_idx
  ON newsletter_issues (reader_id, written_at DESC);

ALTER TABLE agent_runs
  DROP CONSTRAINT agent_runs_kind_check,
  ADD CONSTRAINT agent_runs_kind_check
    CHECK (kind IN ('orientation', 'question', 'newsletter'));

-- The newsletter sends stories without being asked, so it is a choice of its
-- own.
ALTER TABLE data_destination_settings
  DROP CONSTRAINT data_destination_settings_purpose_check,
  ADD CONSTRAINT data_destination_settings_purpose_check
    CHECK (purpose IN ('orientation', 'questions', 'newsletter'));
