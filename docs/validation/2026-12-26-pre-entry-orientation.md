# Orientation before a Reader arrives

For [#126](https://github.com/JamesHWade/rill/issues/126), keep execution in
the existing web process. It can prepare an Orientation without a Shiny
session when the host is awake. If the host sleeps, let the next visit check
the Library. This experiment installs no timer or service.

## What ran

The tests in `tests/testthat/test-orientation-maintenance.R` use a disposable
PostgreSQL schema, six synthetic stories and an offline agent. They exercise
the same destination settings, candidate selection, Run ledger, publication
and reuse checks as the app. No browser, credentials or hosted services were
involved.

A local run on R 4.6.2 and PostgreSQL 18 measured these wall times with
`proc.time()`. The timings include database and R work. The model returns
scripted data, so these measurements cannot predict provider latency.

| Event | Calls started | Elapsed |
| --- | ---: | ---: |
| Check an unchanged boundary | 0 | 65 ms |
| Replay unchanged entries | 0 | 37 ms |
| Add an old story outside the three candidates | 0 | 8 ms |
| Replace the boundary with three new unread stories and publish | 1 | 62 ms |
| Check on arrival | 0 | 7 ms |
| Start another check after the last pick was read | 1 | 44 ms |
| Three updates while that check ran | 0 | 7 ms each |
| Start a single follow-up at the next opportunity | 1 | 14 ms |

The test drives the next check explicitly and verifies that the normal
30-minute cooldown applies. Arrival during an active check returned busy.
One question stayed active alongside it. A superseded pick disappeared
from the visible result. An unavailable provider left both prior picks
and the queue available. The automatic retry linked back to the failed
Run. Simulated process restart prevented its late result from publishing.

## Consent and recovery

Before this change, disabling Orientation after the last session closed
could still let a pending result publish. The session observer that would
normally cancel it had gone away. Publication now checks the Reader's
current setting and pinned destination in the same transaction, holding
a shared row lock through commit. Repeating the experiment rejected the
result and kept the previous revision. Both stores also reject a change of
destination. Disabling the whole account during a Run also allowed late
publication in the original experiment. The process now checks account
status before starting and before sending. Publication locks the Reader
row alongside the destination setting. Neither store allows a new attempt
or a late result for a disabled account. Withdrawal cannot retract data
already sent.

Keep Feed polling separate. Opening another web app to prepare picks would
run process-restart recovery against live Runs. Expired-lease recovery left
the active question alone in the test. Under [ADR 0005](../adr/0005-keep-agent-runs-durable-and-execution-process-local.md),
a future wakeup should ask the existing process to check for work after
polling and respect the cooldown. A separate worker would first need an
ownership and recovery decision. No deployment behavior changed here.
