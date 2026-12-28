import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/search/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];

const quiet = page => page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false'
  && !document.documentElement.classList.contains('shiny-busy'));
const searched = (page, query) => page.waitForFunction(query =>
  (document.querySelector('#search_status [data-search]')?.dataset.search ?? null) === query, query);
const searching = page => page.locator('.story-pane.is-searching').count();
const focused = page => page.evaluate(() => document.activeElement.id || document.activeElement.className);

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run(document,
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
}

async function search(width) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 900}, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  page.setDefaultTimeout(45000);
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  await quiet(page);

  // From wherever the Reader is, "/" brings up the field without typing in it.
  await page.keyboard.press('/');
  await page.waitForFunction(() => document.activeElement.id === 'story_search');
  assert.equal(await page.inputValue('#story_search'), '');
  const field = await page.locator('#story_search').boundingBox();
  assert.ok(field.width >= 150, `The search field has room at ${width}px`);
  assert.ok(await page.evaluate(() => document.documentElement.scrollWidth <= window.innerWidth));

  // Enter waits for the results, then moves to the first one.
  await page.keyboard.type('mouse');
  await page.keyboard.press('Enter');
  await searched(page, 'mouse');
  await page.waitForFunction(() => document.activeElement.classList.contains('story-card'));
  await quiet(page);
  assert.match(await page.locator('#search_status').textContent(), /1 match in all stories/);
  assert.equal(await page.locator('.story-row').count(), 1);
  assert.deepEqual(await page.locator('.story-card mark').allTextContents(), ['mouse']);
  await audit(page);
  await page.screenshot({path: new URL(`results-${width}.png`, output).pathname});
  await page.emulateMedia({colorScheme: 'dark', reducedMotion: 'reduce'});
  await page.waitForFunction(() => document.documentElement.dataset.bsTheme === 'dark');
  await audit(page);
  await page.screenshot({path: new URL(`results-dark-${width}.png`, output).pathname});
  await page.emulateMedia({colorScheme: 'light', reducedMotion: 'reduce'});

  // Opening a result keeps the search for the way back.
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => document.getElementById('reader-document')?.checkVisibility());
  await quiet(page);
  assert.equal(await page.locator('.story-row').count(), 1);

  // Its table of shortcuts keeps every word whole, even beside a long column.
  const broken = await page.evaluate(() => {
    const words = [];
    for (const cell of document.querySelectorAll('#reader-document :is(th, td)')) {
      const text = document.createTreeWalker(cell, NodeFilter.SHOW_TEXT);
      while (text.nextNode()) {
        for (const word of text.currentNode.data.matchAll(/\S+/g)) {
          const range = document.createRange();
          range.setStart(text.currentNode, word.index);
          range.setEnd(text.currentNode, word.index + word[0].length);
          if (range.getClientRects().length > 1) words.push(word[0]);
        }
      }
    }
    return {words, cells: document.querySelectorAll('#reader-document th').length};
  });
  assert.deepEqual(broken, {words: [], cells: 2}, `Words stay whole at ${width}px`);
  await page.screenshot({path: new URL(`table-${width}.png`, output).pathname});
  if (touch) await page.evaluate(() => window.rillOpenQueue());

  // The queue takes focus a frame after it opens, but not from a Reader who is
  // already in the search field.
  if (touch) {
    assert.equal(await page.evaluate(() => new Promise(done => {
      window.rillOpenQueue();
      const field = document.getElementById('story_search');
      field.focus();
      requestAnimationFrame(() => requestAnimationFrame(() => done(document.activeElement === field)));
    })), true);
  }

  // Letters typed in the field stay letters. Escape clears, then closes.
  await page.locator('#story_search').fill('');
  await page.locator('#story_search').pressSequentially('jksf?');
  await searched(page, 'jksf?');
  await page.getByRole('heading', {name: 'No matches'}).waitFor();
  await page.keyboard.press('Escape');
  await searched(page, null);
  assert.equal(await searching(page), 1);
  await page.keyboard.press('Escape');
  assert.equal(await searching(page), 0);
  assert.match(await focused(page), /search-open/);
  assert.ok(await page.locator('.story-row').count() > 1);

  // Another view ends the search. An empty one offers to look everywhere.
  await page.locator('.search-open').click();
  await page.locator('#story_search').fill('keyboard');
  await searched(page, 'keyboard');
  const starred = page.locator('input[name="view"][value="starred"]');
  if (touch) await page.evaluate(() => window.rillOpenLibrary());
  else if (width < 1100) await page.locator('.library-toggle').click();
  await starred.click();
  await searched(page, null);
  assert.equal(await searching(page), 0);
  await page.locator('.search-open').click();
  await page.locator('#story_search').fill('keyboard');
  await page.locator('#search_everywhere').click();
  await page.waitForFunction(() => /all stories/.test(document.getElementById('search_status').textContent));
  assert.equal(await page.inputValue('#story_search'), 'keyboard');
  assert.ok(await page.locator('.story-row').count() > 1);
  await page.locator('.search-close').click();
  await searched(page, null);
  await context.close();
}

// A folded queue opens for the search, with and without Ask Rill beside it.
async function foldedQueue(width) {
  const context = await browser.newContext({viewport: {width, height: 900}});
  const page = await context.newPage();
  page.setDefaultTimeout(45000);
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  await quiet(page);
  await page.evaluate(() => window.rillOpenQueue());
  await page.locator('.story-card').first().click();
  await page.waitForFunction(() => document.getElementById('reader-document')?.checkVisibility());
  await quiet(page);
  if (width < 1100) await page.evaluate(() => window.rillOpenAskRill());
  else await page.locator('.reader-toolbar .pane-focus').click();
  await page.waitForFunction(() => document.querySelector('.story-pane').getBoundingClientRect().width === 0);
  await page.evaluate(() => document.activeElement.blur());
  await page.keyboard.press('/');
  await page.waitForFunction(() => document.activeElement.id === 'story_search');
  await context.close();
}

try {
  for (const width of [900, 1440]) {
    await foldedQueue(width);
    console.log(`${width}: folded queue passed`);
  }
  for (const width of [320, 390, 900, 1440]) {
    await search(width);
    console.log(`${width}: search passed`);
  }
  assert.deepEqual(errors, []);
} finally {
  await browser.close();
}
