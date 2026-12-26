-- A later attempt must not extend the lifetime of the original Run.
ALTER TABLE agent_runs
  DROP CONSTRAINT agent_runs_retry_of_run_id_fkey,
  ADD CONSTRAINT agent_runs_retry_of_run_id_fkey
    FOREIGN KEY (retry_of_run_id) REFERENCES agent_runs(run_id) ON DELETE SET NULL;

CREATE INDEX agent_runs_expiration_idx
  ON agent_runs (COALESCE(terminal_at, updated_at), reader_id)
  WHERE status IN ('completed', 'failed', 'cancelled', 'interrupted');
