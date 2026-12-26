-- A later attempt must not extend the lifetime of the original Run.
ALTER TABLE agent_runs
  DROP CONSTRAINT agent_runs_retry_of_run_id_fkey,
  ADD CONSTRAINT agent_runs_retry_of_run_id_fkey
    FOREIGN KEY (retry_of_run_id) REFERENCES agent_runs(run_id) ON DELETE SET NULL;

CREATE INDEX agent_runs_expiration_idx
  ON agent_runs (COALESCE(terminal_at, updated_at), reader_id)
  WHERE status IN ('completed', 'failed', 'cancelled', 'interrupted');

-- Suppress stale submissions even when both the exchange and its Run are
-- gone. Never save the original request key or any conversation content.
CREATE TABLE deleted_question_keys (
  reader_id text NOT NULL REFERENCES readers(reader_id) ON DELETE CASCADE,
  fingerprint bytea NOT NULL,
  PRIMARY KEY (reader_id, fingerprint)
);

INSERT INTO deleted_question_keys (reader_id, fingerprint)
SELECT reader_id, sha256(convert_to('deleted-question:' || run_id, 'UTF8'))
FROM agent_runs WHERE kind = 'question' AND terminal_reason = 'conversation_deleted';
