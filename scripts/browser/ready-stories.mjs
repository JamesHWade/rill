import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});

// A page whose messages to and from the server each take `page.lag` ms.
async function visit(width, height) {
  const context = await browser.newContext({viewport: {width, height}, hasTouch: true});
  const page = await context.newPage();
  page.setDefaultTimeout(10000);
  page.lag = 0;
  page.errors = [];
  page.ready = [];
  page.on('pageerror', error => page.errors.push(error.message));
  page.on('console', message => { if (message.type() === 'error') page.errors.push(message.text()); });
  await page.routeWebSocket(/websocket/, socket => {
    const server = socket.connectToServer();
    // Messages keep their order, even when the delay changes.
    const delayed = send => {
      let before = Promise.resolve();
      return message => {
        const due = new Promise(resolve => setTimeout(resolve, page.lag));
        before = before.then(() => due).then(() => send(message)).catch(() => {});
      };
    };
    const toServer = delayed(message => server.send(message));
    const toPage = delayed(message => socket.send(message));
    socket.onMessage(toServer);
    server.onMessage(message => {
      const found = String(message).match(/"rill-ready-story":\{"entry_id":"([^"]+)"/);
      if (found) page.ready.push(found[1]);
      toPage(message);
    });
  });
  const touch = await context.newCDPSession(page);
  page.swipe = async dx => {
    const y = height * 0.5;
    const x = dx < 0 ? width - 60 : 60;
    await touch.send('Input.dispatchTouchEvent', {type: 'touchStart', touchPoints: [{x, y}]});
    for (let step = 1; step <= 4; step++) {
      await touch.send('Input.dispatchTouchEvent', {type: 'touchMove', touchPoints: [{x: x + dx * step / 4, y}]});
    }
    await touch.send('Input.dispatchTouchEvent', {type: 'touchEnd', touchPoints: []});
  };
  await page.goto(`${url}?stress=1`);
  await page.locator('.story-card').first().waitFor({timeout: 30000});
  page.ids = await page.locator('.story-card').evaluateAll(cards => cards.map(card => card.dataset.entryId));
  // Every story the Reader pane shows, in order.
  await page.evaluate(() => {
    window.shownStories = [];
    new MutationObserver(() => {
      const id = document.getElementById('reader-document')?.dataset.entryId;
      if (id && id !== window.shownStories.at(-1)) window.shownStories.push(id);
    }).observe(document.getElementById('reader_body'), {childList: true, subtree: true});
  });
  return page;
}

const onScreen = page => page.evaluate(() => ({
  toolbar: document.querySelector('.reader-toolbar')?.dataset.story,
  header: document.querySelector('.article-header')?.dataset.story,
  body: document.querySelector('#reader-document')?.dataset.entryId,
  row: document.querySelector('.story-card[aria-current="true"]')?.dataset.entryId
}));
const all = id => ({toolbar: id, header: id, body: id, row: id});
const shows = (page, id, timeout) => page.waitForFunction(id =>
  document.querySelector('#reader-document')?.dataset.entryId === id, id, {timeout});
const settled = (page, id) => page.waitForFunction(id =>
  !document.querySelector('.is-catching-up') && !document.querySelector('.recalculating') &&
  document.querySelector('.story-row.is-selected.is-read')?.dataset.entryId === id, id);
const prepared = async (page, ids) => {
  for (let wait = 0; wait < 100 && !ids.every(id => page.ready.includes(id)); wait++) await page.waitForTimeout(50);
  assert.deepEqual(ids.filter(id => !page.ready.includes(id)), []);
  await page.waitForTimeout(page.lag + 50);
};

async function phone() {
  const page = await visit(390, 844);
  const {ids} = page;
  await page.locator('.story-card').first().click();
  await settled(page, ids[0]);
  await prepared(page, ids.slice(1, 6));
  assert.equal(await page.locator('.story-row.is-read').count(), 1, 'Getting a story ready does not open it');

  // The next story shows long before the server could answer.
  page.lag = 600;
  await page.swipe(-150);
  await shows(page, ids[1], 500);
  assert.deepEqual(await onScreen(page), all(ids[1]));
  await page.evaluate(() => {
    window.article = document.getElementById('reader-document');
    window.toolbar = document.querySelector('.reader-toolbar');
  });
  await settled(page, ids[1]);
  assert.equal(await page.evaluate(() => window.article === document.getElementById('reader-document') &&
    window.toolbar === document.querySelector('.reader-toolbar')), true, 'The server agrees without drawing it again');

  // Several in a row, and back once. Late answers never pull the Reader back.
  await page.evaluate(() => { window.shownStories = []; });
  for (const [back, index] of [[false, 2], [false, 3], [false, 4], [true, 3], [false, 4]]) {
    if (back) await page.keyboard.press('k');
    else await page.swipe(-150);
    await shows(page, ids[index], 500);
    await page.waitForTimeout(250);
  }
  await settled(page, ids[4]);
  await page.waitForTimeout(1500);
  assert.deepEqual(await page.evaluate(() => window.shownStories), [2, 3, 4, 3, 4].map(index => ids[index]));
  assert.deepEqual(await onScreen(page), all(ids[4]));
  assert.equal(await page.locator('.story-row.is-read').count(), 5, 'Each one counts as opened');

  // An action right after a flip is about the story on screen.
  await prepared(page, [ids[5]]);
  await page.swipe(-150);
  await shows(page, ids[5], 500);
  await page.keyboard.press('s');
  await page.waitForFunction(id => document.querySelector(`.story-row[data-entry-id="${id}"] .story-save`)
    ?.getAttribute('aria-pressed') === 'true', ids[5]);
  assert.equal(await page.locator('.story-save[aria-pressed="true"]').count(), 1);
  await settled(page, ids[5]);

  // Faster than stories can be made ready. The first one that isn't opens as
  // soon as the server sends it.
  await prepared(page, ids.slice(6, 11));
  await page.evaluate(() => { window.shownStories = []; });
  for (let index = 6; index <= 12; index++) {
    await page.locator('.reader-next').click();
    await page.waitForTimeout(30);
  }
  const at = 11;
  const reached = ids[at];
  await settled(page, reached);
  await page.waitForTimeout(1500);
  assert.deepEqual(await onScreen(page), all(reached));
  const seen = (await page.evaluate(() => window.shownStories)).map(id => ids.indexOf(id));
  assert.deepEqual(seen, seen.toSorted((a, b) => a - b), 'No story comes back');

  // The server can still refuse a story that was ready.
  page.lag = 0;
  await prepared(page, [ids[at + 1]]);
  await page.evaluate(id => window.Shiny.setInputValue('audit_remove', id, {priority: 'event'}), ids[at + 1]);
  page.lag = 200;
  await page.swipe(-150);
  await shows(page, ids[at + 1], 180);
  await page.keyboard.press('s');
  await page.getByText('That story is no longer in your Library.').waitFor();
  await shows(page, reached);
  await page.waitForFunction(() => !document.querySelector('.recalculating'));
  assert.deepEqual(await onScreen(page), all(reached));
  // What was meant for the refused story doesn't happen to this one.
  await page.waitForTimeout(1000);
  const saved = page.locator(`.story-row[data-entry-id="${reached}"] .story-save`);
  assert.equal(await saved.getAttribute('aria-pressed'), 'false');
  await page.keyboard.press('s');
  await page.waitForFunction(id => document.querySelector(`.story-row[data-entry-id="${id}"] .story-save`)
    ?.getAttribute('aria-pressed') === 'true', reached);

  // Offline, a story that can't be recorded doesn't open.
  page.lag = 0;
  await page.evaluate(() => window.Shiny.setInputValue('audit_disconnect', Math.random(), {priority: 'event'}));
  await page.waitForFunction(() => window.rillUiAudit().connectionState !== 'connected');
  await page.keyboard.press('k');
  await page.waitForTimeout(300);
  assert.equal((await onScreen(page)).body, reached);
  assert.deepEqual(page.errors, []);
  await page.context().close();
}

async function desktop() {
  const page = await visit(1440, 1000);
  const {ids} = page;
  assert.equal(ids.length, 30);
  await page.locator('.story-card').nth(24).click();
  await settled(page, ids[24]);
  await prepared(page, [ids[23], ...ids.slice(25, 30)]);
  // More of the queue arrives before the last story does.
  await page.waitForFunction(() => document.querySelectorAll('.story-card').length === 60);
  page.lag = 600;
  await page.locator('.reader-scroll').evaluate(pane => { pane.scrollTop = 200; });
  for (const [key, index] of [['j', 25], ['j', 26], ['k', 25]]) {
    await page.keyboard.press(key);
    await shows(page, ids[index], 500);
    assert.deepEqual(await onScreen(page), all(ids[index]));
    assert.equal(await page.locator('.reader-scroll').evaluate(pane => pane.scrollTop), 0);
  }
  await settled(page, ids[25]);
  await page.locator('.reading-provenance .accordion-button').click();
  await page.locator('.reading-provenance .accordion-collapse.show').waitFor();
  assert.deepEqual(await onScreen(page), all(ids[25]));
  assert.equal(await page.locator('.story-card[aria-current="true"]').count(), 1);
  assert.deepEqual(page.errors, []);
  await page.context().close();
}

try {
  await Promise.all([phone(), desktop()]);
  console.log('Ready stories show at once, and the server has the last word.');
} finally {
  await browser.close();
}
