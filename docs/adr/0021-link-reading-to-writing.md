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
Changing the address later requires keeping the old route or updating citations.

## From reading into writing

The [Obsidian plugin](../../integrations/obsidian/) ships alongside Rill so a
protocol change and both ends of its tests can travel together. The plugin
has no database credentials or API key. Rill runs without it.

The Reader hands a passage to the installed app through a local URI. Inputs
are untrusted, even when the embedded link names the configured reader.
Obsidian suggests notes from its local link index. The Reader chooses a
destination and previews one paragraph. The plugin rejects a changed note
and uses a stable Markdown block ID to find the paragraph again. It will
ask the Reader to resolve duplicate blocks.

An optional return link sends only the Passage Link with `&written=1`.
The browser remembers a pencil for that Reader and Document. Clearing site
data can remove the pencil. The Markdown survives. A new browser can recover
a paragraph by choosing **Develop in Obsidian** again. There is no vault
service to expose, synchronize or monitor.

## From writing to a reading question

The Reader can follow one Reading Question at a time. The plugin puts a
selection on the clipboard and opens `#question`. The Reader pastes and
reviews the wording before Rill saves it. A link or a clipboard change alone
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
