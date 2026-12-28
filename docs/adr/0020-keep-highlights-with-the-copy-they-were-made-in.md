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

## What a model sees

Two features send Highlights to the model provider, and only after the Reader has
agreed to that feature. The pages that ask for that agreement say so, and the
Highlights page does too, for a Reader who agreed before there were any.

- **Ask Rill** gets the Highlights in the copy it is asked about, with their Notes.
  They tell it what the Reader cares about. They are untrusted context, like Reader
  Memory, and the only passages it can cite are the story's.
- **The newsletter** gets those from the time an Issue covers, to help pick stories
  and choose details. Each is shortened, and the latest ones go first when there are
  too many. A Note is never a fact and is never repeated: an Issue that has six words
  in a row from one isn't published unless a story says the same.

Each Run records which Highlights went with it, not what they said. Without any, the
requests are the same as before. Orientation doesn't use them.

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
- **Keep Highlights from every model.** That was the first plan. The Reader chose to
  let the two features use them, because what a person marks says more about what
  they care about than what they open.
- **Keep them as Reader Memory.** That holds what the Reader accepted as lasting
  preferences. A note on one passage isn't one.

## Consequences

- Highlights survive a refresh, a merged Feed, and archiving. Deleting a Reader
  deletes them.
- Once **Undo** has gone, two joined Highlights can't be split again.
- Rewording a highlighted sentence makes the Highlight missing in the new copy,
  even if the meaning is the same.
