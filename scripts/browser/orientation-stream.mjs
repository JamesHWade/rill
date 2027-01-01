// Reads one pick after another without going back to the page with all of them.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3898';
assert.ok(['localhost', '127.0.0.1'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/orientation-stream/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});

const after = '#stream-after';
const text = locator => locator.allInnerTexts().then(all => all.map(one => one.trim()));
const focused = (page, selector) => page.waitForFunction(
  selector => document.activeElement?.matches(selector), selector);
const inView = (page, selector) => page.waitForFunction(selector => {
  const pane = document.querySelector('.reader-scroll').getBoundingClientRect();
  const {top} = document.querySelector(selector).getBoundingClientRect();
  return top >= pane.top - 1 && top < pane.bottom - 40;
}, selector);
const shows = (page, title) => page.waitForFunction(
  title => document.getElementById('reader-document')?.dataset.title === title, title);

async function open(options) {
  const context = await browser.newContext({viewport: {width: 1440, height: 700}, ...options});
  const page = await context.newPage();
  page.setDefaultTimeout(15000);
  page.errors = [];
  page.on('pageerror', error => page.errors.push(error.message));
  await page.goto(url);
  await page.locator('#rill-orientation .stream.is-drawn').waitFor();
  return page;
}

async function audit(page) {
  await page.waitForFunction(() => !document.getAnimations()
    .some(animation => animation.playState === 'running'));
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run('.reader-surface',
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
  const wide = await page.evaluate(() => {
    const pane = document.querySelector('.reader-scroll');
    return pane.scrollWidth - pane.clientWidth;
  });
  assert.equal(wide, 0);
}

async function desktop(reducedMotion) {
  const page = await open({reducedMotion});
  const moves = reducedMotion === 'no-preference';
  const titles = await text(page.locator('.orientation-read'));
  await page.locator('.is-next .orientation-open').click();
  await shows(page, titles[0]);

  // The story has the page, and the stream under it has what's left.
  await page.locator(`${after} .stream.is-drawn`).waitFor();
  assert.equal(await page.locator('.reader-scroll h1:visible').count(), 1);
  assert.equal(await page.locator('.next-story').count(), 0);
  assert.deepEqual(await text(page.locator(`${after} h2`)), ['Next in the stream']);
  assert.deepEqual(await text(page.locator(`${after} h3`)), titles.slice(1));
  assert.match(await page.locator('.path-return').innerText(), /All picks/);

  // The otter waits at the top of the stream, then goes to the next pick.
  const swum = () => page.locator(`${after} .so-far`)
    .evaluate(path => parseFloat(path.style.strokeDasharray));
  assert.equal(await swum() === 0, moves);
  // The end of the article is the end of the reading, wherever the page ends.
  const ends = await page.evaluate(() => {
    const pane = document.querySelector('.reader-scroll');
    const article = document.getElementById('reader-document');
    pane.scrollTop = 0;
    const start = window.rillArticleProgress();
    pane.scrollTop += article.getBoundingClientRect().bottom - pane.getBoundingClientRect().bottom;
    return [start, window.rillArticleProgress(), pane.scrollTop < pane.scrollHeight - pane.clientHeight - 100];
  });
  assert.equal(ends[0], 0);
  assert.ok(ends[1] > 0.99 && ends[2], String(ends));
  await page.locator(`${after} .is-next`).scrollIntoViewIfNeeded();
  await page.waitForFunction(() => {
    const [otter, next] = ['.stream-otter', '.is-next']
      .map(one => document.querySelector(`#stream-after ${one}`).getBoundingClientRect());
    return Math.abs(otter.top + otter.height / 2 - next.top) < 90;
  });

  // Passing on a pick folds it here, and Undo brings it back.
  const place = () => page.locator('.reader-scroll').evaluate(pane => Math.round(pane.scrollTop));
  const last = page.locator(`${after} .orientation-step`).last();
  await last.scrollIntoViewIfNeeded();
  const before = await place();
  await last.getByRole('button', {name: /^Not for me/}).click();
  await focused(page, '.orientation-restore');
  assert.ok(Math.abs(await place() - before) < 250);
  await page.keyboard.press('Enter');
  await focused(page, '.orientation-dismiss');
  await audit(page);

  // The next pick opens from here, at its passage or at its top. The story that's
  // open can draw its notes once more before the next one arrives.
  await page.locator(`${after} .is-next .orientation-start`).evaluate(button => {
    button.click();
    window.rillUpdateNotes();
  });
  await shows(page, titles[1]);
  await focused(page, '#reader-document p');
  await inView(page, '#reader-document p:focus');
  await page.keyboard.press('k');
  await shows(page, titles[0]);
  await page.locator('#mark_unread').waitFor();
  await page.locator('.path-stone').nth(1).click();
  await shows(page, titles[1]);
  await page.locator('#mark_unread').click();
  await page.keyboard.press('k');
  await shows(page, titles[0]);
  await page.waitForFunction(title => document.querySelector('#stream-after .is-next h3')?.innerText.trim() === title, titles[1]);
  await page.locator(`${after} .is-next .orientation-open`).click();
  await shows(page, titles[1]);
  await focused(page, '.article-header h1');
  assert.equal(await place(), 0);
  await page.waitForFunction(title => document.querySelector('#stream-after h3')?.innerText.trim() === title, titles[2]);
  assert.deepEqual(await text(page.locator(`${after} h3`)), [titles[2]]);

  // K goes back a pick. J goes to the one that the stream shows next.
  await page.keyboard.press('k');
  await shows(page, titles[0]);
  await page.waitForFunction(() => document.querySelectorAll('#stream-after h3').length === 1);
  await page.keyboard.press('j');
  await shows(page, titles[2]);

  // After the last one, J goes to the end of this story.
  await page.locator(`${after} .lagoon`).waitFor();
  assert.equal(await page.locator(`${after} #stream-after-title`).innerText(), "That's all for now");
  assert.match(await page.locator(`${after} .orientation-lede`).first().innerText(), /You read all three/);
  assert.equal(await page.locator(`${after} [data-verdict]:not(.verdict-told)`).count(), 1);
  await page.keyboard.press('j');
  await focused(page, '#stream-after-title');
  await inView(page, '#stream-after-title');
  await shows(page, titles[2]);
  await audit(page);
  await page.screenshot({path: new URL(`finished-${reducedMotion}.png`, output).pathname});

  // The page with all of them opens at the one that was read.
  await page.locator('.path-return').click();
  await page.locator('#rill-orientation').waitFor();
  await focused(page, '.orientation-read');
  assert.equal(await page.evaluate(() => document.activeElement.innerText.trim()), titles[2]);
  await inView(page, '.orientation-step:focus-within');
  assert.deepEqual(page.errors, []);
  await page.context().close();
}

// What Rill finds meanwhile waits until the Reader asks, and then it takes the
// place of these picks without closing the story.
async function newPicks() {
  const page = await open({reducedMotion: 'reduce', colorScheme: 'dark'});
  const [title] = await text(page.locator('.orientation-read'));
  await page.locator('.is-next .orientation-open').click();
  await shows(page, title);
  await page.evaluate(() => window.Shiny.setInputValue('audit_verdict', 'waiting', {priority: 'event'}));
  const show = page.locator(after).getByRole('button', {name: 'Show the new picks'});
  await show.click();
  await page.locator(after).getByRole('heading', {name: 'New in the stream'}).waitFor();
  await focused(page, '#stream-after-title');
  await inView(page, '#stream-after-title');
  await shows(page, title);
  await audit(page);
  assert.deepEqual(page.errors, []);
  await page.context().close();
}

// A finger on the words of the stream, turning the page.
async function swipe(page, selector, dx) {
  const touch = await page.context().newCDPSession(page);
  const target = page.locator(selector);
  await target.scrollIntoViewIfNeeded();
  // The stream draws once more when the picks learn that the story was read.
  await page.evaluate(selector => new Promise(function (resolve) {
    let [drawn, still] = [null, 0];
    (function look() {
      const now = document.querySelector(selector);
      still = now && now === drawn && !document.documentElement.matches('.shiny-busy') ? still + 1 : 0;
      drawn = now;
      if (still > 18) resolve();
      else requestAnimationFrame(look);
    })();
  }), selector);
  const box = await target.boundingBox();
  const [x, y] = [page.viewportSize().width / 2 - dx / 2, box.y + box.height / 2];
  const send = (type, touchPoints) => touch.send('Input.dispatchTouchEvent', {type, touchPoints});
  await send('touchStart', [{x, y}]);
  for (let step = 1; step <= 6; step += 1) {
    await send('touchMove', [{x: x + dx * step / 6, y}]);
    await page.evaluate(() => new Promise(requestAnimationFrame));
  }
  await send('touchEnd', []);
}

async function phone(width) {
  const page = await open({viewport: {width, height: 760}, hasTouch: true, isMobile: true, reducedMotion: 'reduce'});
  const titles = await text(page.locator('.orientation-read'));
  await page.locator('.is-next .orientation-open').tap();
  await shows(page, titles[0]);
  await page.locator(`${after} .stream.is-drawn`).waitFor();
  assert.equal(await page.locator('.reader-path').isVisible(), false);
  const toolbar = await page.locator('.reader-toolbar').boundingBox();
  assert.ok(toolbar.height < 64, `${toolbar.height}`);
  await page.locator(`${after} .is-next`).scrollIntoViewIfNeeded();
  const small = await page.locator(`${after} button:visible`).evaluateAll(buttons => buttons
    .filter(button => !button.matches('.orientation-read') && button.getBoundingClientRect().height < 43.5)
    .map(button => button.innerText));
  assert.deepEqual(small, []);
  await audit(page);
  await page.screenshot({path: new URL(`phone-${width}.png`, output).pathname});
  await page.locator(`${after} .is-next .orientation-open`).tap();
  await shows(page, titles[1]);
  assert.equal(await page.locator('.reader-scroll').evaluate(pane => pane.scrollTop), 0);

  // A swipe in the stream opens the next pick. After the last, it goes back.
  await page.waitForFunction(() => document.querySelectorAll('#stream-after h3').length === 1);
  await swipe(page, `${after} .orientation-passage`, -150);
  await shows(page, titles[2]);
  await page.locator(`${after} .lagoon`).waitFor();
  await swipe(page, `${after} .orientation-lede`, -150);
  await page.locator('#rill-orientation').waitFor();
  assert.deepEqual(page.errors, []);
  await page.context().close();
}

const checks = {
  'one pick after another': () => desktop('no-preference'),
  'reduced motion': () => desktop('reduce'),
  'new picks under a story, dark': newPicks,
  'phone at 390': () => phone(390),
  'phone at 320': () => phone(320)
};
try {
  const failed = [];
  await Promise.all(Object.entries(checks).map(async ([name, check]) => {
    try {
      await check();
      console.log(`${name}: ok`);
    } catch (error) {
      failed.push(name);
      console.error(`${name}: ${error.stack}`);
    }
  }));
  assert.deepEqual(failed, []);
} finally {
  await browser.close();
}
