---
status: accepted
---

# Keep highlights with the copy they were made in

A Reader can mark a passage in a story and write a note on it. Both belong to that
Reader alone, on every device they read Rill on.

A Highlight records the Document it was made in, the passage in that copy's own
words, and which place it is when the copy says the same thing more than once.
Documents never change, so a Highlight always has a source to go back to. It pins
that copy the way an answer or an Issue does: the Reader can open it after the
story has a newer copy, and after they archive the Feed.

When a story has a newer copy, Rill looks for each passage there. It shows the
Highlight if the passage is found in one place, or in as many places as before.
Otherwise it says which Highlights are missing and offers the older copy. It never
rewrites a passage to match new text.

Rill compares passages by the characters that show, without spacing, because the
page and the stored text break lines differently. The server finds each passage in
the Document before it saves anything, so the browser can't record words the
source doesn't have.

Two Highlights can't overlap. Marking across an earlier one makes a longer one
that keeps both notes. Each Highlight has one Note. If two devices change it at
once, the Note keeps both versions.

A Highlight and its Note are the Reader's words about a source. They aren't Source
Evidence, Reader Memory, User Engagement or a Reading Artifact, and nothing
follows from making one: it doesn't star, save, or mark a story as read. A
highlighted story was opened, so it already stays when its Feed is archived
([ADR 0015](0015-archive-feeds-and-keep-what-was-read.md)).

In a story, yellow is always the Reader's. Rill's own marks are a blue-green
underline, so nobody has to wonder who marked a passage.

## Considered options

- **Save the page's text and position.** That breaks when Rill renders a story
  differently, and can't tell the Reader what changed.
- **Always show the copy that was highlighted.** A correction to the story would
  then go unseen because of one yellow line.
- **Match passages that are nearly the same.** A changed word can change what a
  sentence says, and the Reader highlighted the words as they were.
- **Let Highlights overlap.** Two notes on nearly the same words are hard to
  choose between on a phone, and joining them loses nothing.
- **Tags and colors.** Each needs a system the Reader has to keep up. They can be
  added later.

## Consequences

- Highlights survive a refresh, a merged Feed, and archiving. Deleting a Reader
  deletes them.
- Once **Undo** has gone, two joined Highlights can't be split again.
- Rewording a highlighted sentence makes the Highlight missing in the new copy,
  even if the meaning is the same.
