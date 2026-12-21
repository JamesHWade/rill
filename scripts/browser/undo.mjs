import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/undo/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});

async function undo(width, height) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height}, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  page.setDefaultTimeout(30000);
  await page.goto(url);
  await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  if (touch) await page.evaluate(() => window.rillOpenQueue());
  await page.locator('.story-row').first().waitFor();
  const count = await page.locator('#story_count').innerText();
  const trigger = page.locator('.read-actions-trigger');
  const message = page.locator('#queue-notice-message');

  await trigger.click();
  const all = page.locator('#mark_all_read');
  assert.equal(await all.innerText(), `Mark ${count.trim()} stories as read`);
  await all.focus();
  await page.keyboard.press('Enter');
  await message.getByText(`Marked ${count.trim()} stories as read`).waitFor();
  await page.waitForFunction(() => !document.querySelector('.story-row'));
  assert.ok(await page.locator('.read-actions-menu').isHidden(), 'The menu closes');
  assert.ok(await trigger.evaluate(button => button === document.activeElement),
    'Focus returns to the menu button');

  // Nothing covers the notice, and it lies within the queue.
  const place = await page.evaluate(() => {
    const undo = document.getElementById('queue-undo').getBoundingClientRect();
    const notice = document.getElementById('queue-notice').getBoundingClientRect();
    const queue = document.querySelector('.story-pane').getBoundingClientRect();
    return {
      uncovered: document.elementFromPoint(undo.x + undo.width / 2, undo.y + undo.height / 2)?.id,
      inside: notice.left >= queue.left && notice.right <= queue.right
    };
  });
  assert.deepEqual(place, {uncovered: 'queue-undo', inside: true});
  await page.screenshot({path: new URL(`undo-${width}.png`, output).pathname});

  // Unlike a single story's, this notice outlasts the usual eight seconds.
  await page.waitForTimeout(8500);
  await page.locator('#queue-undo').focus();
  await page.keyboard.press('Enter');
  await message.getByText(`Marked ${count.trim()} stories as unread`).waitFor();
  await page.waitForFunction(() => document.activeElement.classList.contains('story-card'));
  assert.equal(await page.locator('#story_count').innerText(), count);
  await context.close();
}

try {
  for (const [width, height] of [[390, 844], [740, 360], [1440, 900]]) {
    await undo(width, height);
    console.log(`${width}x${height}: undo passed`);
  }
} finally {
  await browser.close();
}
