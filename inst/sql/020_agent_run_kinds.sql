-- A question and an Orientation update no longer wait for each other.
DROP INDEX agent_runs_one_active_reader_idx;

CREATE UNIQUE INDEX agent_runs_one_active_idx
  ON agent_runs (reader_id, kind)
  WHERE status IN ('pending', 'running', 'cancelling');

DROP TABLE deferred_reader_questions;

-- A partial answer lives in the process that is writing it.
ALTER TABLE agent_runs DROP COLUMN partial_response;

CREATE INDEX agent_runs_question_document_idx
  ON agent_runs (reader_id, (pinned_inputs->>'document_id'), requested_at DESC)
  WHERE kind = 'question';
