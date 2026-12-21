---
status: accepted
---

# Keep Agent Runs durable and execution process-local

Rill owns a PostgreSQL Agent Run ledger independent of any Shiny session, while
Deputy executes asynchronously inside the single web process. A reconnecting
session attaches to the existing Agent Run; process loss marks leased work
interrupted rather than pretending an in-flight provider stream can resume.
This meets the private single-Reader requirement without introducing a worker
service and preserves a stable ledger a later worker could claim.

## Considered options

Session-owned execution was rejected because closing or reconnecting the browser
would lose work and make lifecycle state incoherent. A separate durable worker
was rejected for v1 because the accepted hosting shape uses one web process and
does not yet justify another deployed service.

## Consequences

- A Reader has at most one active Agent Run of each kind. A question and an
  Orientation check run side by side, each with its own limits. (Amended
  December 2026: the first version allowed one run in total, and let a question
  stop Orientation and wait for it. That lost paid work and made the Reader
  wait for a run they hadn't asked about.)
- A Run moves from pending to running and then to completed, failed, cancelled,
  or interrupted. Cancelling is a visible intermediate state, and Rill claims
  cancellation only after execution confirms it stopped. An agent that doesn't
  confirm within 30 seconds leaves an interrupted Run.
- The process holds a live handle for each Run it executes. Any number of
  sessions can watch that handle, and none of them owns it: leaving a story or
  closing the browser never stops a Run.
- Rill durably records the request, pinned input identities and policy,
  structural lifecycle events, and the answer of a completed Run, in one write.
  Text still being written stays with the live handle and is lost with the
  process. Only a completed response enters canonical Conversation history.
- A limit that trips after an answer is finished doesn't discard the answer.
  The Reader's own Stop does.
- An Action Proposal completes its Run. Approval is a separate bounded
  operation, so no Run remains suspended waiting for the Reader.
- Repeating an idempotent start returns the existing Run. Explicit Retry creates
  a linked Run over the same pinned inputs; reevaluation against current Library
  state is a distinct request.
- Orientation publishes against the unread stories its Run was given. A story
  read in the meantime drops out of the published result; it doesn't discard
  the Run.
- Every Run has bounded time, model requests, tool calls, context, output, and
  cost. Exact defaults and retention periods remain tunable through
  implementation and v1 acceptance testing.
