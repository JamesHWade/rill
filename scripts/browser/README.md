# Browser verification

Run from the repository root with R dependencies installed:

```sh
Rscript scripts/browser/app.R
```

In a second terminal:

```sh
npm ci --prefix scripts/browser --ignore-scripts
npm run check --prefix scripts/browser
```

The fixture binds only to loopback, clears database and provider credentials,
and creates separate bundled demo data for each session. `?stress=1` supplies
116 synthetic feeds, 150 entries, long titles, and long reading copies.
Google Chrome must be installed. `RILL_BROWSER_URL` can select another local
fixture port; the check rejects non-loopback hosts.

Results and screenshots go to `artifacts/responsive-audit/`. The suite checks
viewport transitions, real Chromium touch input, gesture exclusions, keyboard
actions, accessible names and contrast, native dialogs and errors, long code
blocks, the expanded feed picker, dark mode, reduced motion, and connection recovery. Its 320 by 225
viewport represents the available CSS space at 400% zoom on a 1280 by 900
window; it does not certify browser zoom behavior or accessibility conformance.

The fixture-only `audit_error` and `audit_disconnect` inputs exercise native
Shiny feedback and actual session loss. They are not registered by the product.
No production accounts, feeds, or model services are used.

Run `node scripts/browser/usage.mjs` from the repository root to check app
opens and visible Orientation picks on phone and desktop. It intercepts the
browser input in the demo and never writes a usage file.

Run `node feedback.mjs` from `scripts/browser` to verify Reader feedback at 320,
390, and 1440 CSS pixels. Its `?feedback=fixture` mode seeds finished synthetic
responses and one other Reader's private rating. The checks exercise optional
ratings, revision, earlier responses, downloads, withdrawal, chained-dialog focus
restoration, contrast, and overflow. The exported JSON must exclude the other
Reader's record. Results and screenshots go to `artifacts/ui-followups-feedback/` (or `RILL_BROWSER_OUTPUT`).
This local fixture does not replace hosted identity or screen-reader testing.

To capture the 15 comparison states at phone and desktop widths:

```sh
cd scripts/browser
RILL_CAPTURE_LABEL=after node capture.mjs
```

For a baseline fixture on another local port, set `RILL_CAPTURE_LABEL=before`
and `RILL_BROWSER_URL=http://127.0.0.1:3877`. The validation report records the
baseline revision and fixture adaptation. Each run writes screenshots and axe
results to `artifacts/responsive-comparison/<label>/`. The fixture's delayed
startup, access decisions, and agent output are synthetic; only the separate
hosted observations in the report use a real account and model request.

Run `node pane-focus.mjs` to check the layout: which panes step aside for Ask
Rill, the reading place through every change, both sides of the 768 and 1100 px
breakpoints, Ask Rill closing with its story, the Library drawer, skip links,
native sidebar widths, Escape, unsent drafts, doubled root text size, and
320-pixel reflow. The feedback suite also checks long Markdown, unbroken text, original-answer copying, and doubled
text size. Text enlargement is distinct from browser zoom; the automated checks
do not certify a screen reader or browser zoom behavior.

Run `node comfort.mjs` to check story addresses (Back, Forward, reload, and
bookmarks), text settings and their persistence, the keyboard shortcut list, and
links within an article. Screenshots go to `artifacts/comfort/`.

Run `node story-notes.mjs` to check that Rill's notes stay beside their passages
when a picture loads late, and that a story Rill turns down doesn't keep the
next one from getting focus.

Run `node orientation-verdict.mjs` to check the questions below Orientation's
picks at 320, 390, and 1440 pixels: that answers and words last through a reload,
a failed save, a lost connection, and new picks arriving, and that the keyboard
reaches everything. `?verdict=<name>` keeps what was said between page loads.
Screenshots go to `artifacts/orientation-verdict/`.

Run `node highlights.mjs` to highlight passages and write notes on them, with a
mouse, by touch, and by keyboard, at 320, 390, and 1440 pixels. It also checks
that nothing is lost when a change can't be saved, the connection drops, or the
story changes. `?highlights=<name>` keeps one story and its highlights between
page loads. Screenshots go to `artifacts/highlights/`.

Run `PASSAGES_ONLY=1 node highlights.mjs` against the same fixture to check
passage links, focus after navigation, missing occurrences and the Notes
handoff at 320 and 1440 pixels. The test intercepts external launches.

Run `node passage-plugin.mjs` to exercise the shipped plugin and styles at
both widths with larger type. This standalone test simulates a Lab vault,
the Obsidian protocol, browser sign-in and a missing opener. It also tests
a failed save followed by Retry and two same-origin tabs trying to cite
one passage concurrently. It uses no installed plugin, personal notes or
sign-in credentials.

Run `node save-extension.mjs` to save pages with the extension in
`integrations/browser`, from Chrome's toolbar button to the story in Rill. It
checks connecting, a failed save and its retry, closing the popup while it's
saving, short and unreadable pages, and that the page itself isn't changed. It also
saves links and fills in one that Rill couldn't read. It
starts its own demo Rill and a temporary Chrome profile, and CI runs it when the
extension or the app changes. Two steps aren't covered: Chrome's question about
reaching Rill, which has to be answered by hand, and opening the link's menu.
Screenshots go to `artifacts/save-extension/`.

Run `node highlights-page.mjs` to check the Highlights page at 320, 390, and 1440
pixels: its order, search, download, changes in place, and the way to a story and back.
`&highlighted=yes` starts a store with highlights in three stories.

Run `node search.mjs` to check search at phone, tablet, and desktop widths: the
<kbd>/</kbd> shortcut with the queue open or folded away, moving to the first
result, clearing and closing, and searching everywhere from an empty view.
Screenshots go to `artifacts/search/`.

Run `node undo.mjs` to check that marking every story as read says how many it
changes and can be undone from the keyboard, on a phone and a desktop.
Screenshots go to `artifacts/undo/`.

Run `RILL_CAPTURE_TOKEN=<token> node delete-capture.mjs` to delete captured pages at
320, 390 and 1280 pixels: the dialog, Cancel, where focus goes afterward, and a
second tab with the same page open. It needs one Rill for the whole run, so start a
demo with `rill_app()` and the same token on port 3876 instead of the fixture.
Screenshots go to `artifacts/delete-capture/`.

Run `node add-feed.mjs` to check that looking for a Feed can be stopped, survives
closing the dialog, offers a choice, and never holds up another session.
Screenshots go to `artifacts/add-feed/`.

Run `node save-link.mjs` to save links from Manage feeds at phone and desktop
widths: a refused address, a link that turns into its story while it's open, one
that the Library has already, and one that stays without text.
Screenshots go to `artifacts/save-link/`.

Run `node orientation-motion.mjs` to check that Orientation's animations end by
themselves, never hold up focus or text, and don't run with reduced motion.

Run `node orientation-stream.mjs` to read one pick after another without leaving
the story: what the stream under it shows, where focus and scrolling go, folding a
pick and bringing it back, the keys, new picks that were waiting, the end of
the last story, and the place in a story that was left halfway. It covers 320, 390, and 1440 pixels, and runs axe. Screenshots go
to `artifacts/orientation-stream/`.

Run `node orientation-still.mjs` to draw Orientation again while someone looks at
it, at 390 and 1440 pixels: the picks stay where they are on the screen, what was
open stays open, other picks start from the top, and the server learns whether
anyone is on the page.

Run `node newsletter.mjs` to check the newsletter at phone and desktop widths: the
invitation, a new issue's badge, opening a story from an issue and coming back to
the same place, an older issue, a story that has changed since, and axe in both
color schemes. Screenshots go to `artifacts/newsletter/`.

Run `node curate-feeds.mjs` to add and turn down suggested sites, and to archive,
keep, and undo feeds that look finished with, by keyboard at 320, 390, and 1440
pixels, including doubled text. Screenshots go to
`artifacts/curate-feeds/`.

Run `node manage-feeds.mjs` to browse 116 Subscriptions by keyboard at 320,
390 and 1440 CSS pixels and with doubled text at 320 pixels. The
`?stress=management` fixture includes failed checks, overlapping Groups,
Ungrouped and an inactive Subscription. Adding a synthetic Feed while searching
or renaming another checks that focus, selection and unsaved edits survive.

Run `node questions.mjs` to check that the first question waits for the Reader to
agree, that it survives **Not now**, and that Settings turns questions off,
using only the keyboard. `?questions=ask` starts the fixture without that
agreement. Screenshots go to `artifacts/questions/`.

Run `node passages.mjs` to check passages at the same widths: asking about a
selection, opening a citation from the keyboard, showing it in the story, and
copying an answer. The fixture app answers with a stand-in, so nothing goes to a
model provider. Screenshots go to `artifacts/passages/`.

Run `node evidence.mjs` to check the numbers in an answer at 320, 390, 1024 and
1440 CSS pixels: that one lights its claim and its passage, that its card moves
the story and puts it back, and that the margin, **Highlight**, **Sources** and
the way back to an answer on a phone work. Screenshots go to
`artifacts/evidence/`.

Run `node untrusted.mjs` to check that markup in an answer or any other plain
chat text stays inert while it streams, once finished, and when its story is
reopened. It also checks long passages that share a marker, Stop, Escape,
drafts, and asking again, on a phone and a desktop. Screenshots go to
`artifacts/untrusted/`.

Run `RILL_LEGACY_MEDIA_QUERIES=true node pane-focus.mjs` to repeat the pane
workflow using Rill's legacy MediaQueryList listeners. Third-party component
media queries retain their normal browser APIs.

Run `RILL_BROWSER_URL=http://127.0.0.1:3876 node timeline.mjs` to verify the
article timeline at 320, 390, 430, 768, and 1440 CSS pixels, source-image display,
keyboard actions, touch reveal/commit, Undo, vertical scrolling, and doubled
text. Its `?timeline=fixture` mode supplies fictional article text and image
URLs. The fixture serves a generated landscape and an unavailable-image response
through the same session proxy used by the Queue; the generated landscape is test material, never a production
article image. Results are written to `artifacts/article-timeline/`.

`node queue-responsiveness.mjs` exercises the 150-story fixture: initial batching,
load more, view switches, unchanged DOM rows, read/Undo, the skip link to the
queue, and opening a story. It writes browser-observed
click-to-visible timings to `artifacts/queue-responsiveness/verification.json`.
Run against the local fixture server, never production.

From the repository root, `Rscript scripts/browser/benchmark-queue.R .` measures
cold and cached card rendering. Pass a baseline checkout path instead of `.` to
compare with the earlier full-list renderer. These local measurements do not
predict hosted performance. Set `RILL_BROWSER_OUTPUT` when running `timeline.mjs`
to keep a particular run's screenshots and accessibility results together.

`node queue-review.mjs` checks reader navigation across batches, cancellation
after changing direction, keyboard focus through the final batch, missing or
throwing browser crypto, null focus, and recovery from a missing transition
acknowledgement. The timeout check intentionally takes 15 seconds.

`node orientation-review.mjs` checks the compact Orientation at desktop and phone
widths, exact Source Evidence leads, unread totals, and theme-to-Group navigation.
It also runs axe and records screenshots in `artifacts/orientation-review/`.

`node reader-swipes.mjs` checks that the headline and text follow the finger,
the toolbar stays put, and a cancelled swipe keeps the reading position. It
also checks a changed queue, short flicks through Orientation, reduced motion,
native code scrolling, returning to the queue before a story arrives, and a
disabled Next swipe outside the queue. The notice and recovery checks include
an eight-second wait for expiry. Set `RILL_SWIPES_OUTPUT` to a directory URL
ending in `/` to save the screenshots and results elsewhere.

`node queue-end.mjs` checks the page after the last story on a phone, at 320 and
390 pixels: how to reach and leave it, the next unread story, a queue with
nothing left, the shortcuts it holds back, axe, and that a wider window drops
it. It also checks that refreshing clears the stories already read, at 390 and
1180 pixels. Screenshots go to `artifacts/queue-end/`.

`node ready-stories.mjs` checks moving between stories over a slow connection, on
a phone and a desktop. The next story must show before the server could answer.
It covers several stories in a row, late answers, an action right after a move, a
story the server refuses, a lost connection, and loading more of the queue early.

`node orientation-entry.mjs` checks fresh visits with a completed answer,
Orientation in the Library and in the phone tab bar, explicit answer recovery,
reloading, and late replies after a Reader has moved on, at phone and desktop
widths. It also checks recovery after newer failed or cancelled questions
and during active Orientation. Screenshots and accessibility results
are retained in `artifacts/orientation-entry/`.

From the repository root, `Rscript scripts/browser/benchmark-reader.R .` profiles
server handling of article opens and mark-read requests. Pass another checkout
path to profile a baseline. `node scripts/browser/benchmark-reader.mjs` measures
click-to-visible browser timings on the same synthetic fixture. Set
`RILL_BENCHMARK_NEXT=true` to use the Next button and `RILL_BENCHMARK_LABEL` to
retain each comparison in `artifacts/reader-swipes/`. These are local timings;
use the operational traces to evaluate a deployed version.
