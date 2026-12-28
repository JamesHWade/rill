# Check Feed polling health

`scripts/check-polling.R` tells you whether Rill is still checking Feeds. It
reads the polling and article preparation records in PostgreSQL, prints a short
report, and exits with an error if polling needs attention. It doesn't start a
poll, apply migrations or change any data. Refreshing Feeds in the app doesn't
count as a run.

Run it from a checkout of the same revision as the poller, with Rill's package
dependencies installed and the poller's `DATABASE_URL` and
`RILL_POLL_INTERVAL_MINUTES` set:

```sh
Rscript scripts/check-polling.R
```

## Read the status

| Status | Meaning | Exits with an error |
| --- | --- | --- |
| `healthy` | The last run succeeded. | No |
| `no_due` | The last run succeeded and no Feeds were due. | No |
| `running` | A run is active. | No |
| `partial` | Some Feeds failed in the last run, below the failure threshold. | No |
| `preparation_failed` | The last run succeeded, but some articles on record couldn't be prepared. | No |
| `failed` | The last run reached `RILL_POLL_FAILURE_THRESHOLD` or stopped early. | Yes |
| `stale` | No run has finished, or the active run has lasted, more than twice `RILL_POLL_INTERVAL_MINUTES`. That is two hours by default. | Yes |
| `no_run` | There is no record of a run. | Yes |
| `unavailable` | The records couldn't be read. | Yes |

Some Feeds fail in most runs because their publishers refuse requests or have
removed them. Rill retries those itself, so `partial` doesn't exit with an
error. An article that can't be prepared stays on record after Rill stops
retrying it, so `preparation_failed` can last a long time.

The report also gives the age of the last run and of the last Feed checked
successfully, with counts of Feeds and article preparations. Feed failures are
grouped into broad categories. It leaves out IDs, titles, addresses, error
messages and credentials.

## When polling needs attention

For `stale` or `no_run`, check that the scheduler is on, uses the intended
database and isn't stuck on an earlier run. On a Mac, start with
`~/.rill/logs/poll.log`. For `failed`, find the Feeds as described in
[Configure hourly polling](connect-cloud.md#configure-hourly-polling).

The check only runs when something runs it. To notice a poller that has
stopped, schedule the check separately from the poller.
