---
status: accepted
---

# Write the newsletter while nobody has Rill open

An issue used to wait until the Reader opened Rill on Sunday, and then took a
minute or two to write. The Reader wants to find it there. On their own Mac
([ADR 0012](0012-run-the-personal-reader-on-the-readers-own-computer.md)) the web
app never stops, so it can write by itself.

The app looks for due issues on a timer, in the same process that serves pages.
That keeps [ADR 0005](0005-keep-agent-runs-durable-and-execution-process-local.md): the page follows
the run, **Turn off the newsletter** stops it, and two never run at once.

The timer runs only under the Mac service, which sets `RILL_SERVICE` and restarts
the app if it stops. There:

- An issue is due on Sunday at 5 am by the Mac's own clock. It waits for the first
  feed check that ends after that, so a Mac that slept through Sunday morning
  collects the stories before it writes about them.
- After two issues that nobody opened, Rill stops writing. When the Reader opens
  Rill again, it writes one that covers the last two weeks.

Everywhere else, Rill still writes only while a Reader has it open, because a
hosted app may not be running on Sunday morning.

In both places, a failed issue is tried again six hours later. After three
failures Rill waits for the next Sunday. If the provider refuses the sign-in or
the key, it doesn't try again, since only the Reader can fix that. **Try again**
always works.

## Considered options

- **Write from the hourly feed job.** It already runs at the right moment. But it
  is another process, so the page couldn't show progress or stop it without a
  way for the two to talk.
- **Ask macOS to start a job on Sunday.** That has the same problem, and one more
  thing to install.
- **Keep writing for a Reader who isn't reading.** Each issue uses the Reader's
  plan or money and sends stories to a provider. Two unread ones are a good sign
  to stop.

## Consequences

- Rill sends titles and stories while nobody is there. The page that turns the
  newsletter on says so.
- With every try failing, Rill sends the week's titles, and the text of up to 14
  stories, three times.
- The Reader's time zone doesn't matter on the Mac, even while they travel.
- Restarting Rill interrupts an issue in progress. It counts as a failure and is
  tried again.
