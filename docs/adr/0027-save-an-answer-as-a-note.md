---
status: accepted
---

# Save an answer as a note in the Reader's own folder

An answer worth keeping should end up with the rest of what the Reader writes.
Until now they could only copy it, and the passages behind it were lost.

**Save as note** opens the answer in a dialog. The Reader edits the title and the
text, and saves. Rill writes a new Markdown file in one folder, set with
`RILL_NOTES_DIR`, such as a folder in an Obsidian vault. There's no button without
that setting.

The file has the text, the story and question it came from, and a footnote for each
passage it still cites. A footnote has the exact words and a Passage Link
([ADR 0021](0021-link-reading-to-writing.md)), so the Reader can go back to them. A
passage from a web page links to the page. The file says that Rill wrote it, which
keeps an Interpretation from passing for the Reader's own words later.

The agent can't save anything. Asked for a note, it writes the note as its answer,
and the Reader saves that the same way. The dialog is the preview that
[ADR 0004](0004-authorize-agent-outcomes-at-the-rill-boundary.md) asks for, and
**Save note** is the Approval.

## What Rill never does

- It never opens, changes, or replaces a file. When the name is taken, the new note
  gets a number.
- It never writes outside that folder, whatever the title says.
- It never writes on a hosted app. Only the `local` and `tailscale` sign-in modes
  have one Reader and that Reader's own disk.
- It never passes on Markdown that does something once it's a note. A story can
  talk a model into an image that calls a server, or into code for a plugin such as
  Dataview or Templater. Those become plain text before the Reader sees the draft.

## Considered options

- **Give the agent a tool that proposes a note.** It would need its own record, a
  card in the chat, and a way back to it after a reload. An answer already has all
  three.
- **Open Obsidian with the text in the address.** It needs Obsidian on the device
  in the Reader's hand, and a long note doesn't fit in an address. A browser vault
  doesn't take one.
- **Hand the note to the Rill Passages plugin.** Its handshake is for one passage
  and one cursor. It works only while the vault is open in the same browser.
- **Add to an existing note, or to the daily note.** Rill would have to change a
  file that another device may be editing. The Reader can move the text.
- **Write a tag or properties at the top.** Vaults differ. The Reader can add them.

## Consequences

- Rill doesn't keep track of a note. Editing, moving, or deleting it is up to the
  Reader, and deleting the question or the story leaves it alone.
- Each footnote to a story makes a Passage Link, which keeps that reading copy the
  way a citation does. Deleting a Capture still ends the links to it.
- Links in a note use `RILL_LINK_BASE_URL`, or the address the Reader was on.
