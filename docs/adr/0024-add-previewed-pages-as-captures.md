---
status: accepted
---

# Add previewed pages as Captures

A Reader can add the page in a link preview to their Library. It becomes a
Capture: a private, immutable Document with its own Feed Entry under Local
captures. Highlights, Notes, and Ask Rill then work on it as they do on any
story, because each of them needs a Document.

Rill saves the text that the preview shows. The server holds it for the session
and takes only the link from the browser, so a page can't put words in a Document
that Rill didn't fetch. The link has to be in a story the Reader can open, which
is the rule that previews already follow.

These Documents have their own acquisition method, `link_capture`. Until now only
`browser_capture` could be private. Rill fetched these pages, not the Reader's
browser, and a Document's record can't be corrected later. The record also names
the Document that had the link.

A link can redirect. The Feed Entry keeps the address the Reader followed, and the
Document keeps the one it came from, so either finds the story and relative links
still work.

## Considered options

- **Highlight inside the preview.** A Highlight belongs to a Document, so marking a
  passage would have to add the page anyway. That would be a second meaning for
  highlighting, which has no other effects
  ([ADR 0020](0020-keep-highlights-with-the-copy-they-were-made-in.md)).
- **Fetch the page again when it's added.** The Reader could get a different page
  from the one they chose, or a bot check instead.
- **Record it as a `browser_capture`.** This needs no migration, but the record
  would be wrong.
- **Share it as a public Document.** What one Reader keeps from a link is their
  business, and no Feed brought it.

## Consequences

- Adding a page that's already in the Library changes nothing, even when the
  preview has newer text.
- The Reader can delete an added page like any other Capture
  ([ADR 0025](0025-let-the-reader-delete-a-capture.md)).
- A release from before migration 031 won't start on a migrated database.
