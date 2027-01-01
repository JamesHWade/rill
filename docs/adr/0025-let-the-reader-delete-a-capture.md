---
status: accepted
---

# Let the Reader delete a Capture

A Reader can delete a page they captured. Until now a Capture stayed for as long
as its Reader did, so a page saved by mistake never left.

[ADR 0007](0007-separate-shared-sources-from-reader-libraries.md) already says
what deletion has to do: show what will happen, then fall back to the public
Document in the same step, or make the item unavailable when there is none.

Deleting covers the story, not one copy of it. A page that was saved twice has two
Documents, and the Reader sees only the newer one. Removing just that one would
bring back a copy they had forgotten.

These go with the Capture:

- its Documents
- the Highlights and Notes made in them
- the passage links to them, so a citation in the Reader's own notes stops opening
- the questions asked about them, with the answers, because an answer quotes its
  Document and can't be checked without it. Since
  [ADR 0026](0026-let-ask-rill-look-beyond-the-story.md), this includes answers
  about other stories that quote them.
- the Feed Entry and its reading state, when only the Capture brought it in

A story that came from a Feed stays, with its stars and reading state.

The dialog counts what the Reader made. Rill deletes only what the dialog showed.
If a Highlight, question, or copy arrived in the meantime, nothing is deleted and
the Reader is asked to look again. Rill also waits for an answer it's still
writing.

## What stays

- Reading History keeps the story's identifier and what happened, but not its
  title or text (ADR 0007).
- A newsletter Issue keeps what it says. It's Rill's own writing, and its link to
  the page stops working. A saved rating keeps the words it was about.
- An Orientation pick disappears, but its stored quote stays until the next
  Orientation replaces it.
- Run Records and backups last as long as the Reader set them to
  ([ADR 0013](0013-keep-run-records-on-the-readers-own-computer.md)).

## Considered options

- **Undo instead of a dialog.** An Undo has to keep the text for a while, which
  isn't what Delete says. It also can't show what goes along with the page.
- **Hide the page and keep it.** It's simple and reversible, but a Reader who
  deletes a private page expects the text to be gone.
- **Keep Highlights and answers without their Document.** Each needs its source to
  be checked against ([ADR 0020](0020-keep-highlights-with-the-copy-they-were-made-in.md)).
- **Move Highlights to the public copy.** The passages may not be there, and a
  Highlight that moves without being asked isn't where the Reader left it.
- **Delete from the queue or the browser extension.** Neither shows what was
  made from the page. The story is where the Reader can see it.

## Consequences

- Saving the page again starts over: it's unread and has no Highlights.
- Saving a page is no longer permanent, so a sender can offer it in one step.
- A Reader can delete only their own Captures. Public Documents follow the
  shared-source policy
  ([ADR 0008](0008-govern-reader-data-lifecycle-and-capacity.md)).
