# Rill Passages

Write about a Rill highlight in an existing note. Follow its citation back to the words you read. Use **Open in Notes** or **Open in Obsidian** in Rill to return to the paragraph even if you rename the note.

## Install from source

1. Use a Rill build that offers **Link to passage** on a saved highlight. Open your reader and copy its address up to the first question mark or hash. Include any path.
2. Review this folder. Copy `main.js`, `styles.css` and `manifest.json` to `.obsidian/plugins/rill-passages/` inside a test vault. No build step or API key is needed. Only enable community plugins and this plugin in vaults where you trust the code.
3. Enable **Rill Passages** in Obsidian and set **Rill address** in its settings. Use the same HTTPS address that Rill uses for links. HTTP works on localhost for development.
4. Choose **Link to passage** on a highlight. For the installed app, expand **Write in Obsidian** or **Obsidian vault** to set a vault name. Leave it blank to use the last active vault. Choose **Open in Obsidian**.

## Open Notes in a browser

If you run Obsidian in a browser with Ignis, install and enable the plugin in its profile too. Set the same **Rill address** there. Configure the [Notes address in Rill](../../docs/deployment/local.md#cite-a-passage) to add **Open in Notes** beside **Open in Obsidian**.

Each browser puts your last choice first. Each return link remembers where you cited that passage. You can cite one passage in Notes and another in a desktop vault and go back to either one.

Sign in to Notes when prompted. On a new browser, Ignis may ask whether you trust the vault. The plugin can run only after you allow it. If signing in takes you to the vault home, reopen the link from Rill.

## When the reader moves

Set **Rill address** to the current reader. In **Previous Rill addresses**, enter the old HTTPS addresses of that same installation, one per line. Include the exact path and trailing slash used in each citation. Save these settings in each profile you use. Leave out queries, fragments and credentials.

The plugin recognizes those old citations when it looks up a paragraph. **From Rill** opens them at the current address. The plugin never edits old Markdown or trusts an old host to exchange excerpts. Following the original Markdown link directly still requires the old route. Use the sidebar if that route has gone away.

## Write

1. Pick a note. Notes that link to a matching clipping appear first. You can search by path or choose **Create Writing Inbox** to start a new file.
2. Write in the note with the passage above the editor. You can also place the cursor in a paragraph you wrote earlier.
3. Choose **Add citation** to put a source link and a block ID at the end of that paragraph. Use a separate paragraph if it already has a block ID. Obsidian saves your edits as usual. **Dismiss** closes the passage and leaves your writing in place.

**Citation added** means the editor saved your new citation. **Citation found** means the plugin located an existing paragraph and put the cursor there. Choose **Open in Rill** to read the original passage. If Rill can't find the exact occurrence, check that you signed in to the right reader and choose **Retry lookup**.

**Show passages for this note** opens the **From Rill** sidebar. It reads the active note and lists its citations. Keep the Markdown links and block IDs with their paragraphs. If you copy an entire block to a second file, remove the duplicate ID before navigating.

### If Notes can’t find a paragraph

Check the vault name in the dialog. If it’s the wrong vault, cancel and reopen the passage in the right one. Otherwise let Notes finish syncing, repair any duplicate or incomplete citation, and choose **Retry lookup**. A retry can open an existing paragraph. Only **Add citation** can insert a citation.

If a save fails, your editor may still contain the citation. Save the note or undo the edit, then choose **Retry lookup**. The plugin confirms a citation only when the saved note and the editor agree that it exists. Retry never saves or inserts text.

In browsers with Web Locks, only one tab in the same profile and site can add a given passage at a time. If another tab is adding it, wait for that save and retry. Separate profiles and devices can still create duplicates before sync catches up. Keep one citation and remove the duplicate link and block ID before retrying.

The plugin compares open editors with saved Markdown and reads files in batches of eight. It scans on lookup, before insertion and after saving. Large or remote vaults can take longer. Run `node integrations/obsidian/tests/benchmark.cjs` for a local timing with 1,000 generated notes.

## Follow a question across stories

In **From Rill**, choose **Follow a question…** under a paragraph. Enter
a question and choose **Copy and open Rill**. To use a question you already
wrote, select it in any note and run **Copy selected question and open Rill**.

The plugin copies the question to the system clipboard and opens
`#question` in your reader. Paste the question and choose **Follow**.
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

**Open in Obsidian** sends the passage address, story title, up to 420 characters of source text and the source host and path through the local Obsidian URI. This information can appear in OS or browser history. Only send material you intend to open on that device.

**Open in Notes** puts the optional vault name in the query and the action and passage ID in the fragment. The tabs exchange the same excerpt directly after the plugin loads. If the browser separates the tabs, you can still write and cite from the link. Choose **Read in Rill** to see the original. Opening a link alone never writes to the vault.

The original Rill tab shows **Linked in Notes** when the plugin confirms a citation exists. **Open in Rill** also opens the passage with a return flag. The browser remembers the passage ID, reading copy, reader and selected vault locally. No note path or prose goes back to Rill. Choose **Hide** to remove the return link from this browser. Rill still requires its usual sign-in.

Run `node --test integrations/obsidian/tests/*.test.cjs` from the repository root. The plugin shares Rill’s MIT license.
