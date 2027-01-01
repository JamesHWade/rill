---
status: proposed
---

# Link a reading copy to a paragraph the reader controls

A highlight can grow when it overlaps another one. A note can move. A citation
should still open the sentence that led someone to write the paragraph.

## From writing back to reading

Rill makes a Passage Link when the Reader requests one. Its opaque ID refers
to a Reader, a Document, the quoted words and their occurrence in that copy.
Rill pins the Document independently of the Highlight. Removing a Highlight
therefore leaves the cited passage and original Document in the Library.

The link uses the reader's address and `#passage=<id>`. Rill checks the
signed-in Reader on every lookup. Knowing an ID grants no access. Installations
with several addresses can set one stable [citation address](../deployment/local.md#cite-a-passage).
The plugin can recognize explicitly configured former addresses and open
their passages at the current address. Following an old Markdown link
directly still requires the old route.

## From reading into writing

The [Obsidian plugin](../../integrations/obsidian/) ships alongside Rill so a
protocol change and both ends of its tests can travel together. The plugin
has no database credentials or API key. Rill runs without it.

The Reader opens the installed app through a local URI or a configured
browser vault through a link with the passage ID in the fragment. In the
browser, the two tabs check the origin, window and ID before exchanging
the excerpt. A lost opener leaves a usable link. The plugin treats incoming
text as display text. It compares open editors with saved Markdown and
reads closed files because a ready index can still miss a citation.

The Reader writes directly in Obsidian and chooses **Add citation**. The
plugin checks the active file, cursor and editor contents again before it
inserts a Markdown link and stable block ID. It verifies the saved citation
before confirming it. Where available, a Web Lock guards the check, edit
and verification for the same passage across tabs. Other profiles and
devices can still create duplicate blocks that need the Reader's attention.

The plugin can acknowledge a citation to the opening tab by ID. An optional
return link sends only the Passage Link with `&written=1`.
The browser remembers a return link for that Reader and Document. Clearing site
data can remove the link. The Markdown survives. A new browser can recover
a paragraph by opening the passage in the same vault again. Rill needs
no access to the vault files. A Reader can let it add new ones, to
[save an answer](0027-save-an-answer-as-a-note.md).

## From writing to a reading question

The Reader can follow one Reading Question at a time. The plugin puts a
selection on the clipboard and opens `#question`. The Reader pastes the question and chooses **Follow**. A link or a clipboard change alone
cannot replace the question.

Rill looks for up to five terms in the Reader's Library. It ranks stories by
the number of matching terms and then publication date. Matches give the
Reader a place to look. They cannot establish whether a story supports or
challenges an idea.

Orientation and the newsletter each need a separate choice for the current
provider. Rill records the question version in the run and checks it again
before using the question. A replacement or withdrawal can't recall a request
already sent. Optional [local run records](0013-keep-run-records-on-the-readers-own-computer.md)
may include prompts until they expire.
