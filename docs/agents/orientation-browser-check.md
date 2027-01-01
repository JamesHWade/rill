# Orientation browser check

Use this manual smoke check after changing the Orientation entry surface. It
keeps browser verification reproducible without adding a browser-automation
dependency to the package.

## Demo flow

1. Clear `DATABASE_URL` and run `shiny::runApp(rill::rill_app())`.
2. At 1280 by 900 pixels, confirm that Orientation has the whole width beside
   the Library, shows zero to three picks, and that **Browse all unread** opens
   the queue beside it. Choose **Orientation** in the Library and confirm that
   the queue folds away again.
3. Confirm that each pick shows its passage on a marker, apart from **Rill's
   note**. Open **About this copy** and confirm that it shows an immutable
   Document ID, Original Source, acquisition metadata, and limitations.
4. At 390 by 844 pixels, confirm that the page has no horizontal overflow and
   each **About this copy** summary has a 44-pixel target. Confirm that the
   stream passes beside the text and never under it.
5. Open a card. Confirm that the normal reader opens with
   `data-selection-surface="orientation"`, and that the stream goes on below the
   story with the other picks. Choose **All picks** and check that focus lands on
   the pick you opened.
6. Open it again and scroll to the end. Confirm that the otter waits at the top of
   the stream and then goes to the next pick. Choose **Read** there, and confirm
   that the next story opens from its top.
7. Choose **Not for me** on the last pick. Confirm that it folds away with focus on
   **Undo**, and that the stream says how many you read and passed on.
8. Turn on reduced motion in the system settings and reload. Confirm that
   nothing on the page moves. `scripts/browser/orientation-motion.mjs` checks
   this too.

## Consent flow

1. Use an empty temporary PostgreSQL database and set
   `RILL_ORIENTATION_ENABLED=true`, an external `RILL_AGENT_MODEL`, its explicit
   endpoint in `RILL_AGENT_BASE_URL`, and an inspectable
   `RILL_AGENT_POLICY_URL`. Do not configure provider credentials for this
   smoke check.
2. Open the Data Destination settings and confirm that the provider, exact
   endpoint, policy link, and unread-status disclosure are visible.
3. Choose **Turn on Orientation**. Confirm that the page contains exactly one
   element with `role="dialog"`, its `aria-labelledby` target is **Turn on
   Orientation?**, and no provider request occurs before confirmation.
4. Dismiss once with Escape and once with **Not now**. Both paths must return
   focus to the Data Destination summary.
5. With no story open, confirm that the page offering Orientation says
   everything the dialog says. Choose **Not now**, reload, and confirm that the
   plain page stays, with **See what Orientation does** to bring the offer back.
6. Confirm that the browser console has no errors or accessibility warnings.

Do not choose the confirmation action during this smoke check: confirmation is
the boundary that authorizes sending bounded unread reading copies to the named
Data Destination.
