import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {createRequire} from 'node:module';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/queue-end/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const axe = await fs.readFile(createRequire(import.meta.url).resolve('axe-core/axe.min.js'), 'utf8');
const browser = await chromium.launch({channel: 'chrome', headless: true});

async function visit(width, height, options = {}) {
  const context = await browser.newContext({viewport: {width, height}, hasTouch: true, ...options});
  const page = await context.newPage();
  page.setDefaultTimeout(10000);
  page.errors = [];
  page.on('pageerror', error => page.errors.push(error.message));
  const touch = await context.newCDPSession(page);
  page.swipe = async (dx, release = true, y = height * 0.6) => {
    const x = dx < 0 ? width - 60 : 60;
    await touch.send('Input.dispatchTouchEvent', {type: 'touchStart', touchPoints: [{x, y}]});
    for (let step = 1; step <= 4; step++) {
      await touch.send('Input.dispatchTouchEvent', {type: 'touchMove', touchPoints: [{x: x + dx * step / 4, y}]});
    }
    if (release) await touch.send('Input.dispatchTouchEvent', {type: 'touchEnd', touchPoints: []});
  };
  page.release = () => touch.send('Input.dispatchTouchEvent', {type: 'touchEnd', touchPoints: []});
  page.shot = name => page.screenshot({path: new URL(`${name}-${width}.png`, output).pathname, animations: 'disabled'});
  await page.goto(url);
  await page.locator('[data-rill-nav="queue"]').click();
  await page.locator('.story-card').first().waitFor();
  return page;
}

const story = page => page.locator('#reader-document').getAttribute('data-entry-id');
const open = async (page, card) => {
  const id = await card.getAttribute('data-entry-id');
  await card.click();
  await page.waitForFunction(id => document.querySelector('#reader-document')?.dataset.entryId === id &&
    document.querySelector('.story-card.is-selected')?.dataset.entryId === id, id);
  return id;
};

async function phone(width, height, options) {
  const page = await visit(width, height, options);
  const end = page.locator('#queue-end');
  const title = page.locator('#queue-end-title');
  const last = await open(page, page.locator('.story-card').last());
  assert.equal(await page.locator('.next-story-title').innerText(), 'End of the queue');
  await page.locator('.reader-scroll').evaluate(pane => { pane.scrollTop = 120; });

  await page.swipe(-130, false);
  assert.equal(await page.locator('.reader-swipe-preview').getAttribute('data-title'), 'End of the queue');
  await page.release();
  await title.waitFor();
  assert.equal(await title.innerText(), 'That was the last story');
  const unread = await page.locator('.story-row:not(.is-read)').count();
  assert.ok(unread > 1);
  assert.match(await page.locator('.queue-end-detail').innerText(), new RegExp(`^${unread} earlier stories in .+ are still unread\\.$`));
  await page.waitForFunction(() => document.activeElement?.id === 'queue-end-title');
  assert.equal(await page.locator('.compact-navigation').isVisible(), true, 'The tab bar comes back');
  assert.equal(await page.locator('.compact-navigation [aria-current="page"]').getAttribute('data-rill-nav'), 'queue');
  assert.equal(await page.locator('.reader-toolbar').isVisible(), false);
  assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= innerWidth));
  await page.shot('unread-left');
  await page.waitForFunction(() => !document.getAnimations().some(item => item.playState === 'running'));
  await page.evaluate(axe);
  const violations = await page.evaluate(() => axe.run('#queue-end', {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa', 'wcag22aa']}));
  assert.deepEqual(violations.violations.flatMap(item => item.nodes.map(node => `${item.id}: ${node.failureSummary}`)), []);

  // Going further does nothing, and shortcuts don't change a story out of sight.
  await page.swipe(-130);
  await page.keyboard.press('j');
  await page.keyboard.press('s');
  assert.equal(await end.isVisible(), true);
  assert.equal(await page.locator('.story-row.is-selected .story-save').getAttribute('aria-pressed'), 'false');

  // A swipe can start on a button without pressing it.
  const button = await page.locator('.queue-end-next').boundingBox();
  await page.swipe(130, true, button.y + button.height / 2);
  await end.waitFor({state: 'hidden'});
  assert.equal(await story(page), last);
  assert.equal(await page.locator('.reader-scroll').evaluate(pane => pane.scrollTop), 120, 'The last story keeps its place');
  await page.locator('.reader-next').click();
  await title.waitFor();
  await page.getByRole('button', {name: 'Back to the story'}).click();
  await end.waitFor({state: 'hidden'});
  await page.keyboard.press('j');
  await title.waitFor();
  await page.keyboard.press('k');
  await end.waitFor({state: 'hidden'});

  const card = page.locator('.next-story');
  await card.scrollIntoViewIfNeeded();
  await page.waitForFunction(() => !document.getAnimations().some(item => item.playState === 'running'));
  const box = await card.boundingBox();
  await page.swipe(-130, true, box.y + box.height / 2);
  await title.waitFor();
  const upcoming = await page.locator('.story-row:not(.is-read) .story-card').first().getAttribute('data-entry-id');
  await page.locator('.queue-end-next').click();
  await page.waitForFunction(id => document.querySelector('#reader-document')?.dataset.entryId === id, upcoming);
  assert.equal(await end.isVisible(), false);
  assert.equal(await page.locator('.reader-toolbar').isVisible(), true);

  // Every story opened: the end says so.
  for (let left = await page.locator('.story-row:not(.is-read)').count(); left > 0; left--) {
    await page.locator('.queue-return').click();
    await open(page, page.locator('.story-row:not(.is-read) .story-card').first());
    await page.waitForFunction(() => document.querySelector('.story-row.is-selected.is-read'));
  }
  await page.locator('.queue-return').click();
  await open(page, page.locator('.story-card').last());
  await page.swipe(-130);
  await title.waitFor();
  assert.equal(await title.innerText(), 'You’re all caught up');
  assert.equal(await page.locator('.queue-end-next').isVisible(), false);
  await page.shot('caught-up');
  await page.getByRole('button', {name: 'Open the queue'}).click();
  await page.locator('.story-pane').waitFor();
  assert.equal(await end.isVisible(), false);
  await page.locator('.reader-return').click();
  await page.locator('#reader-document').waitFor();
  assert.equal(await end.isVisible(), false, 'Coming back from the queue shows the story');

  // The tabs lead away, and a wider window shows the story again.
  await page.locator('.reader-next').click();
  await title.waitFor();
  await page.locator('.compact-navigation [data-rill-nav="library"]').click();
  await page.locator('.library-heading').waitFor();
  assert.equal(await end.isVisible(), false);
  await page.locator('.compact-navigation [data-rill-nav="queue"]').click();
  await page.locator('.reader-return').click();
  await page.locator('.reader-next').click();
  await title.waitFor();
  await page.setViewportSize({width: 1280, height: 900});
  await end.waitFor({state: 'hidden'});
  assert.equal(await page.locator('#reader-document').isVisible(), true);
  assert.equal(await page.locator('.reader-next').isDisabled(), true, 'A desktop still stops at the last story');
  assert.deepEqual(page.errors, []);
  await page.context().close();
}

// Refreshing takes the stories already read out of the queue, except one that is
// open beside it.
async function refresh(width, height) {
  const wide = width >= 768;
  const context = await browser.newContext({viewport: {width, height}, reducedMotion: 'reduce'});
  const page = await context.newPage();
  page.setDefaultTimeout(10000);
  await page.goto(url);
  await page.locator(wide ? '.orientation-browse' : '[data-rill-nav="queue"]').click();
  const card = id => page.locator(`.story-card[data-entry-id="${id}"]`);
  const read = async () => {
    const id = await open(page, page.locator('.story-row:not(.is-read) .story-card').first());
    await page.locator(`.story-row.is-read .story-card[data-entry-id="${id}"]`).waitFor({state: 'attached'});
    if (!wide) await page.locator('.queue-return').click();
    return id;
  };
  const press = async () => {
    if (!wide) await page.locator('[data-rill-nav="library"]').click();
    await page.locator('#refresh_feeds').click();
  };
  const first = await read();
  const second = await read();
  assert.equal(await card(first).count(), 1, 'A story stays once it is read');
  await press();
  await card(first).waitFor({state: 'detached'});
  if (wide) {
    assert.equal(await card(second).count(), 1, 'The story on screen stays');
    await read();
    await press();
  }
  await card(second).waitFor({state: 'detached'});
  await context.close();
}

try {
  await Promise.all([
    refresh(1180, 820),
    refresh(390, 844),
    phone(390, 844),
    phone(320, 640, {colorScheme: 'dark', reducedMotion: 'reduce'})
  ]);
  console.log('The end of the queue has its own page on a phone, in light and dark.');
  console.log('Refreshing clears the stories already read.');
} finally {
  await browser.close();
}
