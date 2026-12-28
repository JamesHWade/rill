# Rill Passages

Write about a Rill highlight in an existing note. Follow its citation back to the words you read. Use the pencil in Rill to return to the paragraph even if you rename the note.

## Install from source

1. Use a Rill build that offers **Link to passage** on a saved highlight. Open your reader and copy its address up to the first question mark or hash. Include any path.
2. Review this folder. Copy `main.js`, `styles.css` and `manifest.json` to `.obsidian/plugins/rill-passages/` inside a test vault. No build step or API key is needed. Only enable community plugins and this plugin in vaults where you trust the code.
3. Enable **Rill Passages** in Obsidian and set **Rill address** in its settings. Use the same HTTPS address that Rill uses for links. HTTP works on localhost for development.
4. Open a highlight in Rill. Choose **Link to passage → Write in Obsidian**. Enter the vault name to target a specific vault on this device. Leaving it blank uses the last active vault. Check which vault opened before writing.

## Write

The plugin looks for a clipping with a matching `source` URL or note title. It offers notes that link to the clipping. Pick one, choose another note or use **Writing Inbox**. Press Command+Enter on Mac or Ctrl+Enter elsewhere to preview the paragraph. **Save paragraph** creates the inbox if needed. A link opens its existing paragraph if you send it again.

**Show passages for this note** opens the **From Rill** sidebar. It reads the active note and lists its citations. Keep the Markdown links and block IDs with their paragraphs. If you copy an entire block to a second file, remove the duplicate ID before navigating.

## Follow a question across stories

Suppose you wrote “The ferry only ran late on market days.” In **From Rill**,
choose **Follow a question…** under that sentence. Try “When did the ferry
run late on quiet days?” You can also select a question in any note and run
**Copy selected question and open Rill**.

The plugin copies the question to the system clipboard and opens
`#question` in your reader. Paste it, edit it and choose **Follow this question**.
The URL contains no question text. If you use a clipboard manager, it may keep
a copy.

Rill saves one question per reader. Highlights shows up to three stories with
matching words, with newer stories labeled **New since you asked**. Open a
story to check the passage yourself. The search works with all model features
off. If you already use Orientation or the newsletter, you can allow either
to consider the question the next time it chooses stories. Changing the
wording resets those choices. Use **Edit or stop following** to replace or
remove the question. Removing it stops future use and leaves the original
note alone. It cannot recall an earlier request to a provider. If you enabled local run records, those can retain earlier prompts until they expire.

## Privacy and recovery

Rill sends the passage address, story title, up to 420 characters of source text and the source host and path through the local Obsidian URI. This information can appear in OS or browser history. Only send material you intend to open on that device. The plugin checks your reader address and treats incoming text as a suggestion. An incoming URL can never write a note by itself.

Saving a paragraph keeps your writing in the vault. If you request a pencil, Obsidian opens the Rill citation with a flag after saving. The browser remembers the passage ID, reading copy and a reader identifier locally. Each pencil remembers the vault you chose for that passage in this browser. The return link carries no note path or prose. Choose **Hide** to remove the pencil here. On another browser you may need to confirm the return link. If a browser blocks app links, you can still copy the passage URL.

The plugin makes no background requests. Rill requires its usual sign-in. Keep the reader address stable. Browser-hosted Obsidian environments may handle app links differently.

Run `node --test integrations/obsidian/tests/*.test.cjs` from the repository root. The plugin shares Rill’s MIT license.
