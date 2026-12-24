---
status: accepted
---

# Keep Run Records only on the Reader's own computer

A Reader who runs Rill on their own computer may keep a Run Record: each step of
one Agent Run, with the instructions, questions, and source text the model got,
its tool calls, and what Rill refused. It is off by default. `RILL_RUN_RECORDS_DAYS` turns it on
and sets how long each record lasts.

The ledger says how a run ended, not why. For many failed Orientation runs it
says only `error`. The reading cases show how Rill handles made-up replies. They
can't show what a real model did.

[ADR 0003](0003-persist-conversations-and-accepted-reading-artifacts.md) keeps
instructions, raw Documents, and tool output out of Conversations and telemetry.
That still holds. A Run Record is a separate file. It isn't in PostgreSQL or
telemetry, Rill never sends it anywhere, and the app never reads it.

## Considered options

- **Content in telemetry.** It sends private text to another service, and Rill
  refuses to start with it on.
- **Records in PostgreSQL.** They would enter every backup, which outlasts the
  days the Reader chose, and every Reader's data lifecycle.
- **Records on a hosted app.** An operator could read what other Readers asked,
  so Rill refuses the setting there.

## Consequences

- A record is written when a run ends. A run that ends because Rill stopped
  leaves none.
- Records are deleted by age when a new one is saved and at each hourly feed
  check. Turning the setting off deletes the rest at the next feed check.
- A copy that something else makes, such as Time Machine, is outside Rill's
  control.
- A record includes Rill's instructions to the model, because a question's story
  is part of them. Without them, nobody could tell whether the story supports the
  answer.
- [scans](https://github.com/JamesHWade/scans) reads the records from a clone of
  Rill. The app doesn't need it.
