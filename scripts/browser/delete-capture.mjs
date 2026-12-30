// Deletes captured pages in a demo Rill, on a phone and a desktop. It captures the
// pages itself, so the demo needs a throwaway RILL_CAPTURE_TOKEN.
import assert from "node:assert/strict";
import { mkdirSync } from "node:fs";
import { chromium } from "playwright";

const base = process.env.RILL_BROWSER_URL || "http://127.0.0.1:3876";
const token = process.env.RILL_CAPTURE_TOKEN;
assert.ok(token, "Set RILL_CAPTURE_TOKEN to the demo's token");
assert.ok(["127.0.0.1", "localhost"].includes(new URL(base).hostname), "Loopback only");
const shots = new URL("../../artifacts/delete-capture/", import.meta.url).pathname;
mkdirSync(shots, { recursive: true });

async function capture(name, width) {
  const response = await fetch(`${base}/api/v1/captures`, {
    method: "POST",
    headers: { authorization: `Bearer ${token}`, "content-type": "application/json" },
    body: JSON.stringify({
      capture_id: `${name}-${width}-${Date.now()}`,
      source_url: `https://journal.example/${name}-${width}`,
      title: "The harbor ledger",
      site: "Sound Archive",
      markdown: Array.from({ length: 12 }, (_, n) =>
        `Entry ${n + 1}. The harbor ledger records the depth of the water and the wind.`).join("\n\n"),
      captured_at: new Date().toISOString(),
      producer: "browser-check"
    })
  });
  assert.equal(response.status, 201, await response.clone().text());
  return (await response.json()).entry_id;
}

const browser = await chromium.launch({ channel: "chrome" });
try {
  await Promise.all([320, 390, 1280].map(async width => {
    const context = await browser.newContext({
      viewport: { width, height: width < 700 ? 760 : 900 }, hasTouch: width < 700
    });
    context.setDefaultTimeout(8000);
    const errors = [];
    const watch = page => page.on("pageerror", error => errors.push(error.message));
    const entry = await capture("ledger", width);
    const open = async () => {
      const page = await context.newPage();
      watch(page);
      await page.goto(`${base}/#story=${encodeURIComponent(entry)}`);
      await page.locator("#delete_capture").waitFor();
      return page;
    };
    const page = await open();
    const other = await open();

    // The keyboard reaches the button, the dialog, and back.
    const button = page.locator("#delete_capture");
    assert.equal((await button.textContent()).trim(), "Delete…");
    await page.screenshot({ path: `${shots}story-${width}.png` });
    await button.focus();
    await page.keyboard.press("Enter");
    const dialog = page.getByRole("dialog");
    await dialog.getByText("You can't undo this.").waitFor();
    assert.match(await dialog.innerText(), /The harbor ledger[\s\S]*It leaves your Library/);
    await page.waitForTimeout(400);
    await page.screenshot({ path: `${shots}dialog-${width}.png` });
    assert.equal(await page.evaluate(() =>
      document.documentElement.scrollWidth > document.documentElement.clientWidth), false);
    await dialog.getByRole("button", { name: "Cancel" }).click();
    await dialog.waitFor({ state: "hidden" });
    await page.waitForFunction(() => document.activeElement?.id === "delete_capture");

    await button.click();
    await dialog.getByRole("button", { name: "Delete page" }).click();
    await dialog.waitFor({ state: "hidden" });
    await page.locator("#reader-document").waitFor({ state: "detached" });
    await page.locator(".shiny-notification", { hasText: "Deleted the page" }).waitFor();
    await page.waitForFunction(() => document.activeElement !== document.body);
    await page.waitForTimeout(600);
    await page.screenshot({ path: `${shots}after-${width}.png` });
    const after = await page.evaluate(id => ({
      listed: Boolean(document.querySelector(`[data-entry-id="${CSS.escape(id)}"]`)),
      lost: document.activeElement === document.body || Boolean(document.activeElement.closest("[inert]")),
      focus: document.activeElement.innerText.slice(0, 40),
      backdrop: Boolean(document.querySelector(".modal-backdrop"))
    }), entry);
    console.log(width, JSON.stringify(after));
    assert.deepEqual([after.listed, after.lost, after.backdrop], [false, false, false]);

    // The address it had says that it's gone.
    const late = await context.newPage();
    watch(late);
    await late.goto(`${base}/#story=${encodeURIComponent(entry)}`);
    await late.getByText("no longer in your Library").first().waitFor();

    // Another tab still shows the page until the Reader does something there.
    await other.bringToFront();
    await other.locator("#delete_capture").click();
    await other.locator(".shiny-notification", { hasText: "You already deleted this." }).waitFor();
    await other.locator("#reader-document").waitFor({ state: "detached" });
    assert.equal(await other.locator(".modal.show").count(), 0);
    assert.deepEqual(errors, []);
    await context.close();
  }));
  console.log(`Every step passed. Screenshots are in ${shots}`);
} finally {
  await browser.close();
}
