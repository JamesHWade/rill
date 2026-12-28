# Rill Passages

Develop one highlight in a note you already have. Follow its citation back to the words you read. Use the pencil in Rill to return to the paragraph even if you rename the note.

## Install from source

1. Use a Rill build that offers **Link to passage** on a saved highlight. Open your reader and copy its address up to the first question mark or hash. Include any path.
2. Review this folder. Copy `main.js`, `styles.css` and `manifest.json` to `.obsidian/plugins/rill-passages/` inside a test vault. No build step or API key is needed. Only enable community plugins and this plugin in vaults where you trust the code.
3. Enable **Rill Passages** in Obsidian and set **Rill address** in its settings. Use the same HTTPS address that Rill uses for links. HTTP works on localhost for development.
4. Open a highlight in Rill. Choose **Link to passage → Develop in Obsidian**. Enter the vault name to target a specific vault on this device. Leaving it blank uses the last active vault. Check which vault opened before writing.

## Write

The plugin looks for a clipping with a matching `source` URL or note title. It offers notes that link to the clipping. Pick one, choose another note or use **Writing Inbox**. Use Command+Enter on Mac or Ctrl+Enter elsewhere to preview the addition. You can edit it before saving. Only saving a preview can create that inbox. A link opens its existing paragraph if you send it again.

**Show passages for this note** opens the **From Rill** sidebar. It reads the active note and lists its citations. Keep the Markdown links and block IDs with their paragraphs. If you copy an entire block to a second file, remove the duplicate ID before navigating.

## Privacy and recovery

Rill sends the passage address, story title, up to 420 characters of source text and the source host and path through the local Obsidian URI. This information can appear in OS or browser history. Only send material you intend to open on that device. The plugin checks your reader address and treats incoming text as a suggestion. An incoming URL can never write a note by itself.

Your writing stays in the vault. If you request a pencil, Obsidian opens the Rill citation with a flag after saving. The browser remembers the passage ID, reading copy and a reader identifier locally. Each pencil remembers the vault you chose for that passage in this browser. No note paths or prose go back. Choose **Hide** to remove the pencil here. On another browser you may need to confirm the return link. If a browser blocks app links, you can still copy the passage URL.

The plugin makes no background requests. Rill requires its usual sign-in. Keep the reader address stable. Browser-hosted Obsidian environments may handle app links differently.

Run `node --test integrations/obsidian/tests/*.test.cjs` from the repository root. The plugin shares Rill’s MIT license.
