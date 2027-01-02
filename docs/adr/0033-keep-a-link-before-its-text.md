---
status: accepted
---

# Keep a link before its text

A Reader can send Rill a link from a phone, from Chrome, or by pasting it. Rill
keeps the link at once and gets the page afterward. Until the text arrives, the
story is a Sent Link: it's listed, it waits in Unread, and it has no Document.

When the text arrives, it becomes a Capture with the `link_capture` method from
[ADR 0024](0024-add-previewed-pages-as-captures.md). A page saved from the
Reader's browser does the same for the same story. If Rill can't get the text, the
link stays and says why.

[ADR 0024](0024-add-previewed-pages-as-captures.md) lets Rill fetch a link only
when it's in a story the Reader can open. That rule still holds for previews.
Sending a link is the Reader's own request, so it needs the Reader's session or
their capture token instead. Rill's checks on private addresses apply to both.

## Considered options

- **Wait for the text before answering.** The sender could say right away whether
  it worked, but a phone would wait on a slow site, and a lost connection would
  lose the link.
- **Refuse a link without text.** The Reader would have to keep it somewhere else,
  which is what sending it was meant to avoid.
- **Save a Document with placeholder text.** Less would change, because every story
  would still have a Document. But a Document is a copy of its source. Ask Rill
  could quote the placeholder as Source Evidence, and the record can't be corrected
  later.
- **A separate token for each device.** One could be replaced without the others.
  There's one Reader with two senders today, so the capture token is enough.

## Consequences

- Highlights, Ask Rill, and Orientation need a Document, so a Sent Link has none of
  them.
- Nothing prepares a shared copy of a Sent Link, because the address is the
  Reader's own. A shared copy of a story under Local captures is never open to
  another Reader.
- Anyone with the capture token can make Rill fetch a public page, as well as add
  one. They can also find out whether an address is in the Library, because the
  answer says so. It doesn't give the story's title.
- The address can be a private sharing link. Rill always extracts these pages
  itself, even when it uses the hosted Defuddle for articles from Feeds.
- A link that redirects to a story already in the Library leaves that story and
  goes away. Its star and saved state move to the story.
- Sending a link, saving a page, and deleting either take turns for each Reader.
  Without that, a page that arrives late could bring back a link the Reader had
  deleted.
- Links that fail can end at the same error page, so a link whose page Rill can't
  read never gives way to another link, only to a story that has its text.
- Rill tries again by itself only after a failure that may pass, and at most five
  times.
- A release from before migration 032 won't start on a migrated database.
