-- The passages an answer cites, as [{"id": 1, "quote": "..."}]. They come from
-- the Document in pinned_inputs.
ALTER TABLE agent_runs ADD COLUMN evidence JSONB;
