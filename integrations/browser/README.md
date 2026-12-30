# Save to Rill

A Chrome extension that saves the page you're reading to your Rill Library. It reads the page in your own browser, so it also works on articles you had to sign in for. Rill gets the text and never sees your cookies or passwords.

## Set up

1. Turn on captures where Rill runs. Set `RILL_CAPTURE_TOKEN` to a long random value, such as the output of `openssl rand -hex 32`, and restart Rill. If you [run Rill on your Mac](../../docs/deployment/local.md), the setting goes in `~/.rill/rill.env`.
2. In Chrome, open `chrome://extensions` and turn on **Developer mode**. Choose **Load unpacked** and pick this folder. There's nothing to build.
3. Open the extension's **Details**, then **Extension options**. Enter the address you open Rill at and the token, and choose **Connect**. Chrome asks whether the extension may reach that address.

The extension checks both before it keeps them. Chrome holds the token on this computer, in this profile, and doesn't sync it. To use the extension in a second profile or on another computer, set it up there too.

## Save a page

Choose **Save to Rill** in the toolbar, or press Alt+Shift+S (Option+Shift+S on a Mac). Check that the popup shows the article you meant, then press Return or choose **Save to Library**. **Open in Rill** takes you to the story. You can click away while it's saving. The toolbar button shows ✓ when Rill has the page, or ! if it doesn't.

- If the page is already a story in your Library, your copy becomes that story's reading copy. Otherwise it's a new unread story under **Local captures**.
- Rill has no way to delete a capture yet, which is why the extension waits for you to choose **Save to Library**.
- "This is short" often means that the site showed only the start of the article. Sign in, reload the page and try again.
- Chrome doesn't let extensions read its own pages or the Chrome Web Store. PDFs and pages at private addresses can't be saved either.

## What it can reach

The extension can read a page only after you choose it on that page. It sends pages only to the Rill address you connected. It has no analytics and asks no other service for help.

Anyone with the token can add pages to your Library but can't read it. If it gets out, set a new one, restart Rill and connect again.

## Develop

[Defuddle](https://github.com/kepano/defuddle), the library behind Obsidian Web Clipper, finds the article and turns it into Markdown. `vendor/defuddle.js` is `dist/index.full.js` from the npm package, version 0.19.13, unchanged. To update it, copy the file from a newer package and update `vendor/LICENSES.txt`.

From the repository root:

```sh
node --test integrations/browser/tests/*.test.mjs
npm ci --prefix scripts/browser --ignore-scripts
node scripts/browser/save-extension.mjs
```

The last command needs R with Rill's dependencies and a current Google Chrome. It uses its own demo Rill and a temporary Chrome profile.
