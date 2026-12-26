-- Only visible exchanges outlive execution. Do not copy the provider, memory
-- basis, tool calls, or arbitrary pinned inputs into the Reader's history.
CREATE TABLE conversation_exchanges (
  reader_id text NOT NULL,
  run_id text NOT NULL,
  requested_at timestamptz NOT NULL,
  display_inputs jsonb NOT NULL,
  response_text text NOT NULL,
  evidence jsonb,
  has_positions boolean NOT NULL,
  can_cite boolean NOT NULL,
  PRIMARY KEY (reader_id, run_id)
);

CREATE INDEX conversation_exchanges_document_idx ON conversation_exchanges
  (reader_id, (display_inputs->>'document_id'), requested_at DESC);

-- Use the same projection for upgrades and new completions. Older answers
-- without positions can still be read, subject to fresh passage verification.
CREATE VIEW finished_exchanges AS
SELECT reader_id, run_id, requested_at,
       jsonb_strip_nulls(jsonb_build_object(
         'question', pinned_inputs->>'question',
         'entry_id', pinned_inputs->>'entry_id',
         'document_id', pinned_inputs->>'document_id',
         'document_content_hash', pinned_inputs->>'document_content_hash',
         'document_record_hash', pinned_inputs->>'document_record_hash'
       )) AS display_inputs,
       response_text, evidence,
       COALESCE(pinned_inputs->>'policy_version' = 'ask-rill-v4', false) AS has_positions,
       COALESCE(terminal_reason = 'complete', false) AS can_cite
FROM agent_runs
WHERE kind = 'question' AND status = 'completed'
  AND terminal_reason IS DISTINCT FROM 'max_tokens'
  AND response_text IS NOT NULL AND pinned_inputs->>'question' IS NOT NULL;

INSERT INTO conversation_exchanges SELECT * FROM finished_exchanges;

UPDATE agent_runs a
SET pinned_inputs = a.pinned_inputs - 'question', response_text = NULL, evidence = NULL
FROM conversation_exchanges x
WHERE x.reader_id = a.reader_id AND x.run_id = a.run_id;

-- Execution and idempotent replay require an actual Run. Only the display
-- path can also see the exchanges whose execution records have expired.
CREATE VIEW agent_run_outputs AS
SELECT a.run_id, a.reader_id, a.kind, a.request_key, a.retry_of_run_id, a.status,
       CASE WHEN x.run_id IS NULL THEN a.pinned_inputs
            ELSE a.pinned_inputs || jsonb_build_object('question', x.display_inputs->>'question')
       END AS pinned_inputs,
       a.requested_at, a.started_at, a.updated_at, a.terminal_at, a.worker_id,
       a.lease_expires_at, a.cancel_requested_at, a.usage, a.terminal_reason,
       a.deputy_run_id, COALESCE(x.response_text, a.response_text) AS response_text,
       CASE WHEN x.run_id IS NULL THEN a.evidence ELSE x.evidence END AS evidence,
       false AS archived, false AS has_positions
FROM agent_runs a LEFT JOIN conversation_exchanges x USING (reader_id, run_id)
WHERE a.terminal_reason IS DISTINCT FROM 'conversation_deleted';

CREATE VIEW reader_question_history AS
SELECT * FROM agent_run_outputs WHERE kind = 'question'
UNION ALL
SELECT x.run_id, x.reader_id, 'question', NULL, NULL, 'completed', x.display_inputs,
       x.requested_at, NULL, NULL, NULL, NULL, NULL, NULL, NULL,
       CASE WHEN x.can_cite THEN 'complete' END, NULL,
       x.response_text, x.evidence, true, x.has_positions
FROM conversation_exchanges x
WHERE NOT EXISTS (
  SELECT 1 FROM agent_runs a WHERE a.reader_id = x.reader_id AND a.run_id = x.run_id
);
