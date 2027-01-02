// Reads the page and sends it to Rill. This runs apart from the popup, so a save
// finishes even if the Reader clicks away. Links go from Chrome's own menu.
import { capturePath, capturePayload, connection, linkPath, outcome } from "./capture.js";

// Code that runs in a page can't read the token.
chrome.storage.local.setAccessLevel({ accessLevel: "TRUSTED_CONTEXTS" });

const settings = () => chrome.storage.local.get({ address: "", token: "" });

// Runs in the page, after Defuddle. `parse()` works on a copy of the page and
// asks no other service for anything.
function readPage() {
  if (!/^(text\/html|application\/xhtml\+xml)$/.test(document.contentType)) return null;
  const found = new Defuddle(document, { url: document.URL, markdown: true }).parse();
  return {
    url: document.URL,
    canonical: document.querySelector('link[rel~="canonical"]')?.href || null,
    title: found.title || document.title,
    author: found.author,
    site: found.site,
    published: found.published,
    markdown: (found.content || "").trim(),
    words: found.wordCount || 0
  };
}

async function read(tabId) {
  const { address, token } = await settings();
  if (!address || !token) return { ok: false, setup: true };
  let page;
  try {
    const target = { tabId };
    await chrome.scripting.executeScript({ target, files: ["vendor/defuddle.js"] });
    [{ result: page }] = await chrome.scripting.executeScript({ target, func: readPage });
  } catch (_error) {
    return { ok: false, message: "Chrome doesn’t let extensions read this page." };
  }
  if (!page?.markdown) {
    return { ok: false, message: "There’s no article to save on this page." };
  }
  return {
    ok: true,
    payload: capturePayload(page, {
      id: crypto.randomUUID(),
      now: new Date(),
      version: chrome.runtime.getManifest().version
    })
  };
}

async function post(address, token, payload, path = capturePath) {
  let response;
  try {
    response = await fetch(address + path, {
      method: "POST",
      headers: { Authorization: `Bearer ${token}`, "Content-Type": "application/json" },
      body: JSON.stringify(payload),
      cache: "no-store",
      credentials: "omit",
      // The token is only for this address.
      redirect: "manual",
      signal: AbortSignal.timeout(20000)
    });
  } catch (_error) {
    return { status: null, body: null };
  }
  return { status: response.status, body: await response.json().catch(() => null) };
}

// How the save went, on the toolbar button until the Reader leaves the page.
// Pointing at the button gives the words. The tab may already be closed.
async function mark(tabId, text, color, title = "") {
  // Without a tab, Chrome would mark the button in all of them.
  if (!(tabId >= 0)) return;
  await chrome.action.setBadgeText({ tabId, text }).catch(() => {});
  await chrome.action.setTitle({ tabId, title: title || "Save to Rill" }).catch(() => {});
  if (color) await chrome.action.setBadgeBackgroundColor({ tabId, color }).catch(() => {});
}

const markOutcome = (tabId, { ok, message }) =>
  ok ? mark(tabId, "✓", "#2f746d", message) : mark(tabId, "!", "#934a3c", message);

async function save(tabId, payload) {
  const { address, token } = await settings();
  await mark(tabId, "");
  const { status, body } = await post(address, token, payload);
  const result = { ...outcome(status, body, address), address };
  await markOutcome(tabId, result);
  return result;
}

// Rill fetches the page a link leads to, so only the address goes there.
async function saveLink(tabId, url) {
  const { address, token } = await settings();
  if (!address || !token) return chrome.runtime.openOptionsPage();
  await mark(tabId, "");
  const { status, body } = await post(address, token, { url }, linkPath);
  const result = outcome(status, body, address, "link");
  await markOutcome(tabId, result.ok ? { ok: true, message: body.message } : result);
}

async function check(address, token) {
  const { status, body } = await post(address, token, {});
  return connection(status, body, address);
}

const actions = {
  read: ({ tabId }) => read(tabId),
  save: ({ tabId, payload }) => save(tabId, payload),
  check: ({ address, token }) => check(address, token)
};

chrome.runtime.onMessage.addListener((message, sender, respond) => {
  if (sender.id !== chrome.runtime.id || !Object.hasOwn(actions, message?.action)) return false;
  actions[message.action](message).then(respond, () =>
    respond({ ok: false, message: "Something went wrong. Try again." }));
  return true;
});

// Chrome keeps the menu item, so it's made again only when the extension changes.
chrome.runtime.onInstalled.addListener(() => {
  chrome.contextMenus.removeAll(() => chrome.contextMenus.create({
    id: "save-link",
    title: "Save link to Rill",
    contexts: ["link"],
    targetUrlPatterns: ["http://*/*", "https://*/*"]
  }));
});
chrome.contextMenus.onClicked.addListener((info, tab) => {
  if (info.menuItemId === "save-link") saveLink(tab?.id, info.linkUrl);
});
