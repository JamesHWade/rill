import { storyAddress } from "./capture.js";

const $ = id => document.getElementById(id);
// A page with fewer words may be the start of an article that needs signing in.
const fewWords = 150;

function say(message, error = false) {
  $("status").textContent = message;
  $("status").classList.toggle("is-error", error);
}

function offerSettings(label = "Settings") {
  $("settings").textContent = label;
  $("settings").hidden = false;
}

// The Markdown's words, near enough to recognize the page by.
function excerpt(markdown) {
  const text = markdown
    .replace(/<[^>]+>/g, " ")
    .replace(/!\[[^\]]*\]\([^)]*\)/g, " ")
    .replace(/\[([^\]]*)\]\([^)]*\)/g, "$1")
    .replace(/[#>*_`~|]+/g, " ")
    .replace(/\s+/g, " ")
    .trim();
  return text.length > 180 ? `${text.slice(0, 180).trimEnd()}…` : text;
}

function show({ title, site, author, source_url: url, markdown, metadata: { words } }) {
  $("title").textContent = title;
  const place = site || new URL(url).hostname.replace(/^www\./, "");
  $("details").textContent = [place, author, `${words.toLocaleString("en-US")} words`]
    .filter(Boolean).join(" · ");
  $("excerpt").textContent = excerpt(markdown);
  $("short").hidden = words >= fewWords;
  $("short").textContent = "This is short. If the article is longer, check that you’re signed in.";
  $("page").hidden = false;
}

const [tab] = await chrome.tabs.query({ active: true, currentWindow: true });
const found = await chrome.runtime.sendMessage({ action: "read", tabId: tab.id });

$("settings").addEventListener("click", () => {
  chrome.runtime.openOptionsPage();
  window.close();
});

if (found.setup) {
  say("Tell this extension where your Rill is, and it can save pages there.");
  offerSettings("Connect to Rill");
  $("settings").classList.add("primary");
  $("settings").focus();
} else if (!found.ok) {
  say(found.message, true);
} else {
  show(found.payload);
  say("");
  $("save").hidden = false;
  $("save").focus();
}

$("save").addEventListener("click", async () => {
  if ($("save").getAttribute("aria-disabled") === "true") return;
  $("save").setAttribute("aria-disabled", "true");
  $("save").textContent = "Saving…";
  $("settings").hidden = true;
  say("");
  const result = await chrome.runtime.sendMessage({
    action: "save", tabId: tab.id, payload: found.payload
  });
  $("save").setAttribute("aria-disabled", "false");
  $("save").textContent = result.ok ? "Save to Library" : "Try again";
  if (!result.ok) {
    say(result.message, true);
    if (result.settings) offerSettings();
    return;
  }
  say("Saved to your Library.");
  $("short").hidden = true;
  $("save").hidden = true;
  $("open").hidden = false;
  $("open").focus();
  $("open").addEventListener("click", async () => {
    await chrome.tabs.create({ url: storyAddress(result.address, result.entryId) });
    window.close();
  });
});
