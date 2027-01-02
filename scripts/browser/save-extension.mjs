// Saves pages with the extension in integrations/browser, from Chrome's toolbar
// to a story in Rill. It starts its own demo Rill and a temporary Chrome profile,
// so it can't reach a real Library. The page it saves is made up here.
import assert from "node:assert/strict";
import { spawn } from "node:child_process";
import { randomUUID } from "node:crypto";
import { cpSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from "node:fs";
import { createServer } from "node:http";
import { tmpdir } from "node:os";
import { join } from "node:path";
import { setTimeout as sleep } from "node:timers/promises";
import { fileURLToPath } from "node:url";
import { chromium } from "playwright";

const root = fileURLToPath(new URL("../../", import.meta.url));
const shots = join(root, "artifacts/save-extension");
const port = Number(process.env.RILL_BROWSER_PORT || 3894);
const rill = `http://127.0.0.1:${port}`;
const token = randomUUID();
mkdirSync(shots, { recursive: true });

async function until(what, check, timeout = 6000) {
  const end = Date.now() + timeout;
  while (Date.now() < end) {
    const found = await check();
    if (found) return found;
    await sleep(50);
  }
  throw new Error(`Timed out waiting for ${what}`);
}

const answers = url => fetch(url).then(() => true, () => false);
assert.equal(await answers(rill), false, `Something else is using port ${port}`);
const app = spawn("Rscript", ["-e", `
  Sys.unsetenv(c("DATABASE_URL", "OPENAI_API_KEY", "ANTHROPIC_API_KEY"))
  Sys.setenv(RILL_IDENTITY_MODE = "local", RILL_CAPTURE_TOKEN = "${token}")
  pkgload::load_all(helpers = FALSE, quiet = TRUE)
  stopifnot(rill_config()$demo_mode)
  shiny::runApp(rill_app(), host = "127.0.0.1", port = ${port}, launch.browser = FALSE)
`], { cwd: root, stdio: ["ignore", "ignore", "pipe"] });
process.on("exit", () => app.kill());
let appLog = "";
app.stderr.on("data", data => { appLog += data; });

// Stands between the extension and Rill to see each request and to fail on cue.
const requests = [];
const paths = [];
let next = null;
const relay = createServer(async (request, response) => {
  if (request.method !== "POST") return response.end("A story would open here.");
  let body = "";
  for await (const chunk of request) body += chunk;
  requests.push(JSON.parse(body || "{}"));
  paths.push(request.url);
  const act = next;
  next = null;
  if (act === "fail") return response.writeHead(500).end();
  if (act === "slow") await sleep(1500);
  const { authorization = "", "content-type": type = "" } = request.headers;
  const answer = await fetch(rill + request.url, {
    method: "POST", headers: { authorization, "content-type": type }, body
  });
  response.writeHead(answer.status, { "content-type": "application/json" }).end(await answer.text());
}).listen(0, "127.0.0.1");

const paragraphs = Array.from({ length: 14 }, (_, n) =>
  `<p>Entry ${n + 1}. The harbor ledger records the <em>depth</em> of the water, the wind, and who was asleep on the morning crossing.</p>`);
const article = `<!doctype html><html><head><title>The harbor ledger | Sound Archive</title>
  <link rel="canonical" href="https://journal.example/ledger">
  <meta property="og:site_name" content="Sound Archive"><meta name="author" content="Ines Vale">
  <meta property="article:published_time" content="2026-12-20T08:00:00Z"></head>
  <body><nav>Home Shop Subscribe</nav><article><h1>The harbor ledger</h1>${paragraphs.join("")}
  <p>See <a href="/tides">the tide tables</a>.</p></article><footer>Cookie settings</footer></body></html>`;
const pages = {
  "/ledger": article,
  "/signal": `<title>The fog signal</title><article><h1>The fog signal</h1>${
    "<p>The fog signal sounds twice a minute until the morning crossing is in.</p>".repeat(12)}</article>`,
  "/teaser": "<title>Members only</title><article><h1>Members only</h1><p>The first line is free. Sign in to read on.</p></article>",
  "/empty": "<title>Nothing</title><body></body>"
};

const extension = mkdtempSync(join(tmpdir(), "rill-extension-"));
let context;
try {
  await until("Rill", () => {
    assert.equal(app.exitCode, null, `Rill stopped:\n${appLog}`);
    return answers(rill);
  }, 60000);

  // Chrome asks before the extension may reach Rill, in a window no test can
  // press. The test copy starts with that one permission and is otherwise the same.
  cpSync(join(root, "integrations/browser"), extension, { recursive: true });
  const manifest = JSON.parse(readFileSync(join(extension, "manifest.json")));
  manifest.host_permissions = ["http://127.0.0.1/*"];
  writeFileSync(join(extension, "manifest.json"), JSON.stringify(manifest));

  context = await chromium.launchPersistentContext("", {
    channel: "chrome",
    ignoreDefaultArgs: ["--disable-extensions"],
    args: ["--enable-unsafe-extension-debugging"],
    viewport: { width: 1100, height: 800 }
  });
  // Pages with the strictest rules about scripts still have to be readable.
  await context.route("https://journal.example/**", route => route.fulfill({
    contentType: "text/html",
    headers: { "content-security-policy": "default-src 'none'; require-trusted-types-for 'script'; trusted-types 'none'" },
    body: pages[new URL(route.request().url()).pathname]
  }));
  const chrome = await context.browser().newBrowserCDPSession();
  const { id } = await chrome.send("Extensions.loadUnpacked", { path: extension });
  const targets = async () => (await chrome.send("Target.getTargets", { filter: [{}] })).targetInfos;

  // The popup belongs to Chrome's toolbar, so Playwright doesn't list it.
  const replies = new Map();
  let message = 0;
  chrome.on("Target.receivedMessageFromTarget", ({ message: text }) => {
    const reply = JSON.parse(text);
    replies.get(reply.id)?.(reply);
  });
  async function popup(page, scheme = "light") {
    const inPage = await context.newCDPSession(page);
    const { targetInfo } = await inPage.send("Target.getTargetInfo");
    const tab = (await targets()).find(target => target.type === "tab" && target.url === targetInfo.url);
    await page.bringToFront();
    await chrome.send("Extensions.triggerAction", { id, targetId: tab.targetId });
    const shown = await until("the popup", async () => (await targets())
      .find(target => target.type === "page" && target.url.endsWith("/popup.html")));
    const { sessionId } = await chrome.send("Target.attachToTarget", { targetId: shown.targetId, flatten: false });
    const send = (method, params = {}) => new Promise((resolve, reject) => {
      const number = ++message;
      replies.set(number, ({ result, error }) => error ? reject(new Error(error.message)) : resolve(result));
      chrome.send("Target.sendMessageToTarget", {
        sessionId, message: JSON.stringify({ id: number, method, params })
      }).catch(reject);
    });
    await send("Emulation.setEmulatedMedia", { features: [{ name: "prefers-color-scheme", value: scheme }] });
    const run = async expression => {
      const { result, exceptionDetails } = await send("Runtime.evaluate", {
        expression, returnByValue: true, awaitPromise: true, userGesture: true
      });
      assert.equal(exceptionDetails, undefined, exceptionDetails?.exception?.description);
      return result.value;
    };
    // Chrome lists the popup before its page has loaded.
    const view = () => run(`({
      status: document.getElementById("status")?.textContent ?? "",
      text: document.querySelector("main")?.innerText ?? "",
      buttons: [...document.querySelectorAll("button")].filter(b => !b.hidden).map(b => b.textContent),
      focus: document.activeElement?.id,
      overflow: document.documentElement.scrollWidth - document.documentElement.clientWidth
    })`);
    return {
      run,
      view,
      settled: () => until("the popup to finish", async () => {
        const now = await view();
        return !/Reading|Saving/.test(now.text) && now.buttons.length + now.status.length && now;
      }),
      shot: async name => writeFileSync(join(shots, `${name}.png`),
        Buffer.from((await send("Page.captureScreenshot")).data, "base64")),
      close: async () => {
        await chrome.send("Target.closeTarget", { targetId: shown.targetId });
        await until("the popup to close", async () => !(await targets()).some(t => t.targetId === shown.targetId));
      }
    };
  }

  const page = await context.newPage();
  await page.goto("https://journal.example/ledger?utm_source=mail#entry-3");

  // Before it's connected.
  let shown = await popup(page);
  let now = await shown.settled();
  assert.deepEqual(now.buttons, ["Connect to Rill"]);
  assert.equal(now.focus, "settings");
  await shown.shot("connect");
  await shown.close();

  const options = await context.newPage();
  await options.goto(`chrome-extension://${id}/options.html`);
  const connect = async (address, secret, expected) => {
    await options.fill("#address", address);
    await options.fill("#token", secret);
    await options.click("button");
    await options.locator("#status", { hasText: expected }).waitFor({ timeout: 10000 });
  };
  const kept = () => options.evaluate(() => chrome.storage.local.get());
  await connect("http://mac.example", token, "starts with https://");
  await connect("http://127.0.0.1:9", token, "isn’t answering");
  await connect(rill, "wrong", "didn’t accept the token");
  assert.deepEqual(await kept(), {}, "Settings that don't work aren't kept");
  const through = `http://127.0.0.1:${relay.address().port}`;
  await connect(`${through}/#story=old`, token, "Connected");
  assert.deepEqual(await kept(), { address: through, token });
  await options.screenshot({ path: join(shots, "settings.png") });
  requests.length = 0;

  // Reading a page changes nothing in it and saves nothing.
  const before = await page.content();
  shown = await popup(page);
  now = await shown.settled();
  assert.deepEqual(now.buttons, ["Save to Library"]);
  assert.equal(now.focus, "save");
  assert.equal(now.overflow, 0);
  assert.match(now.text, /The harbor ledger[\s\S]*Sound Archive · Ines Vale · \d+ words[\s\S]*Entry 1\./);
  assert.doesNotMatch(now.text, /Subscribe|This is short/);
  assert.equal(await page.content(), before, "The page is untouched");
  assert.equal(requests.length, 0);
  await shown.shot("ready");

  // A failed save can be tried again without making a second copy.
  next = "fail";
  await shown.run(`document.getElementById("save").click()`);
  now = await shown.settled();
  assert.match(now.status, /couldn’t save this page/);
  assert.deepEqual(now.buttons, ["Try again"]);
  await shown.shot("failed");
  await shown.run(`document.getElementById("save").click()`);
  now = await shown.settled();
  assert.equal(now.status, "Saved to your Library.");
  assert.deepEqual([now.buttons, now.focus], [["Open in Rill"], "open"]);
  await shown.shot("saved");
  assert.equal(requests.length, 2);
  assert.deepEqual(requests[0], requests[1]);
  const [sent] = requests;
  assert.equal(sent.source_url, "https://journal.example/ledger?utm_source=mail");
  assert.equal(sent.canonical_url, "https://journal.example/ledger");
  assert.equal(sent.published_at, "2026-12-20T08:00:00.000Z");
  assert.match(sent.markdown, /\*depth\*[\s\S]*\[the tide tables\]\(https:\/\/journal\.example\/tides\)/);
  assert.doesNotMatch(sent.markdown, /Subscribe|Cookie/);

  const opened = context.waitForEvent("page");
  await shown.run(`document.getElementById("open").click()`);
  const link = new URL(await until("the story's address", async () => {
    const url = (await opened).url();
    return url.startsWith(through) && url;
  }));
  assert.match(link.hash, /^#story=./);
  // The relay carries captures only, so the story opens at Rill itself.
  const reader = await context.newPage();
  await reader.goto(rill + "/" + link.hash);
  await reader.getByRole("heading", { name: "The harbor ledger" }).first().waitFor({ timeout: 10000 });
  await reader.getByText("Entry 14.").first().waitFor({ timeout: 10000 });
  await reader.screenshot({ path: join(shots, "story.png") });

  const badge = () => options.evaluate(async () => {
    const [tab] = (await chrome.tabs.query({ currentWindow: true })).slice(1);
    return chrome.action.getBadgeText({ tabId: tab.id });
  });
  assert.equal(await badge(), "✓");

  // Clicking away while it's saving doesn't stop it.
  shown = await popup(page, "dark");
  await shown.settled();
  await shown.shot("ready-dark");
  next = "slow";
  await shown.run(`void document.getElementById("save").click()`);
  await until("the request", () => requests.length === 3);
  await shown.close();
  assert.equal(await badge(), "", "The last save's mark doesn't stand for this one");
  await until("the mark on the toolbar button", async () => (await badge()) === "✓");
  assert.notEqual(requests[2].capture_id, sent.capture_id);

  // Pages with little or nothing to save.
  await page.goto("https://journal.example/teaser");
  shown = await popup(page);
  now = await shown.settled();
  assert.match(now.text, /This is short\. If the article is longer/);
  assert.deepEqual(now.buttons, ["Save to Library"]);
  await shown.shot("short");
  await shown.close();
  await page.goto("https://journal.example/empty");
  shown = await popup(page);
  now = await shown.settled();
  assert.match(now.status, /no article to save/);
  assert.deepEqual(now.buttons, []);
  await shown.close();
  await page.goto("chrome://version");
  shown = await popup(page);
  now = await shown.settled();
  assert.match(now.status, /doesn’t let extensions read/);
  await shown.close();
  assert.equal(requests.length, 3);

  // A link's menu belongs to Chrome, so the test sends the click that Chrome would.
  const worker = context.serviceWorkers().find(worker => worker.url().includes(id));
  const menu = await worker.evaluate(() => new Promise(resolve =>
    chrome.contextMenus.update("save-link", {}, () => resolve(chrome.runtime.lastError?.message ?? "there"))));
  assert.equal(menu, "there");
  await page.goto("https://journal.example/teaser");
  const saveLink = async linkUrl => {
    const count = requests.length;
    await worker.evaluate(async linkUrl => {
      const [tab] = await chrome.tabs.query({ url: "https://journal.example/*" }).then(tabs =>
        tabs.length ? tabs : chrome.tabs.query({ active: true, currentWindow: true }));
      chrome.contextMenus.onClicked.dispatch({ menuItemId: "save-link", linkUrl }, tab);
    }, linkUrl);
    await until("the link", () => requests.length === count + 1);
  };
  const button = () => options.evaluate(async () => {
    const [tab] = (await chrome.tabs.query({ currentWindow: true })).slice(1);
    return [await chrome.action.getBadgeText({ tabId: tab.id }), await chrome.action.getTitle({ tabId: tab.id })];
  });
  const marked = (mark, words) => until(`${mark} ${words}`, async () => {
    const [text, title] = await button();
    return text === mark && title.includes(words);
  });
  const signal = "https://journal.example/signal?utm_source=mail";
  await saveLink(signal);
  assert.equal(paths.at(-1), "/api/v1/links");
  assert.deepEqual(requests.at(-1), { url: signal });
  await marked("✓", "Saved to Rill");
  await saveLink(signal);
  await marked("✓", "Already in your Library");
  await saveLink("http://192.168.1.1/admin");
  await marked("!", "Rill couldn’t use this link.");
  next = "fail";
  await saveLink("https://journal.example/other");
  await marked("!", "Rill couldn’t save this link.");

  // Rill can't read this page, which only exists here. The browser can, and its
  // copy goes into the link's story.
  await reader.evaluate(() => window.rillOpenQueue());
  await reader.reload();
  const row = reader.locator(".story-card", { hasText: "journal.example/signal" }).first();
  await row.click();
  await reader.getByText("Rill doesn't have the text of this page").waitFor({ timeout: 30000 });
  await reader.screenshot({ path: join(shots, "link.png") });
  await page.goto(signal);
  shown = await popup(page);
  await shown.settled();
  await shown.run(`document.getElementById("save").click()`);
  now = await shown.settled();
  assert.equal(now.status, "Saved to your Library.");
  await shown.close();
  await reader.getByText("The fog signal sounds").first().waitFor({ timeout: 45000 });
  assert.equal(await reader.locator(".story-card", { hasText: "journal.example/signal" }).count(), 0);
  await reader.screenshot({ path: join(shots, "link-read.png") });

  console.log(`Every step passed. Screenshots are in ${shots}`);
} finally {
  await context?.close();
  relay.close();
  app.kill();
  rmSync(extension, { recursive: true, force: true });
}
