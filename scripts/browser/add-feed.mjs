import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/add-feed/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});

async function open(width, height) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height}, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  page.setDefaultTimeout(30000);
  await page.goto(url);
  await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  await page.locator('.story-row').first().waitFor({state: 'attached'});
  return page;
}

async function addFeed(width, height) {
  const page = await open(width, height);
  const address = page.locator('#new_feed_url');
  const stop = page.locator('#cancel_feed_search');
  const search = page.locator('#feed_search');
  const manage = async () => {
    if (width < 768) await page.evaluate(() => window.rillOpenLibrary());
    await page.locator('#manage_feeds').click();
    await address.waitFor();
  };
  const focused = () => page.evaluate(() => document.activeElement.id);

  // Enter adds the Feed, and an address that can't be one says so beside it.
  await manage();
  await address.fill('news');
  await address.press('Enter');
  await page.locator('#new_feed_url-feedback').getByText('Enter the address of a feed').waitFor();
  assert.equal(await address.getAttribute('aria-invalid'), 'true');

  await address.fill('slow.example.com');
  await address.press('Enter');
  await search.getByText('Looking for a feed at slow.example.com').waitFor();
  assert.equal(await address.getAttribute('aria-invalid'), null);
  await page.locator('.shiny-notification').waitFor({state: 'detached'});
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run('.modal',
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
  await page.screenshot({path: new URL(`looking-${width}.png`, output).pathname});

  // Someone else on this server reads meanwhile.
  const other = await open(1440, 900);
  const started = Date.now();
  await other.evaluate(() => window.rillOpenQueue());
  await other.locator('.story-card').nth(1).click();
  await other.locator('#reader-document').waitFor();
  assert.ok(Date.now() - started < 5000, 'Another session opens a story at once');
  await other.context().close();

  // Closing the dialog changes nothing, and it opens again as it was.
  await page.keyboard.press('Escape');
  await address.waitFor({state: 'detached'});
  await manage();
  assert.equal(await address.inputValue(), 'slow.example.com');
  await page.waitForFunction(() => document.getElementById('add_feed').disabled);
  await stop.focus();
  await page.keyboard.press('Enter');
  await stop.waitFor({state: 'detached'});
  await page.waitForFunction(() => document.activeElement.id === 'new_feed_url');
  assert.equal(await address.inputValue(), 'slow.example.com');
  await page.waitForFunction(() => !document.getElementById('add_feed').disabled);

  // A choice made from the keyboard, then the result.
  await address.fill('example.com');
  await address.press('Enter');
  const podcast = search.getByRole('button', {name: 'Podcast'});
  await podcast.waitFor();
  assert.equal(await focused(), 'new_feed_url');
  await podcast.focus();
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => document.activeElement.id === 'cancel_feed_search');
  const added = page.locator('.shiny-notification').getByText('Added Fixture feed · 1 story');
  await added.waitFor();
  await page.waitForFunction(() => document.activeElement.id === 'new_feed_url');
  assert.equal(await address.inputValue(), '');

  // The answer finds the Reader after they closed the dialog.
  await address.fill('example.com');
  await address.press('Enter');
  await stop.waitFor();
  await page.keyboard.press('Escape');
  await address.waitFor({state: 'detached'});
  await page.locator('.shiny-notification')
    .getByText('example.com offers several feeds. Choose one in Manage feeds.').waitFor();
  assert.ok(await page.evaluate(() => {
    const notice = document.querySelector('.shiny-notification').getBoundingClientRect();
    const tabs = document.querySelector('.compact-navigation').getBoundingClientRect();
    return notice.left >= 0 && notice.right <= innerWidth && (!tabs.height || notice.bottom <= tabs.top);
  }), 'The notice fits beside the page controls');
  await page.screenshot({path: new URL(`choice-${width}.png`, output).pathname});
  await manage();
  await podcast.waitFor();
  await page.context().close();
}

try {
  for (const [width, height] of [[390, 844], [1440, 900]]) {
    await addFeed(width, height);
    console.log(`${width}: add a feed passed`);
  }
} finally {
  await browser.close();
}
