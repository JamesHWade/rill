import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const legacy = process.env.RILL_LEGACY_MEDIA_QUERIES === 'true';
const output = new URL('../../artifacts/pane-focus/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];

async function open(viewport, query = '') {
  const page = await browser.newPage({viewport, reducedMotion: 'reduce'});
  page.setDefaultTimeout(45000);
  page.on('pageerror', error => errors.push(error.message));
  if (legacy) {
    await page.addInitScript(() => {
      const matchMedia = window.matchMedia.bind(window);
      window.rillLegacyMediaQueries = 0;
      window.matchMedia = query => {
        const media = matchMedia(query);
        // Exercise Rill's fallback without changing third-party component APIs.
        if (/\/app\.js/.test(document.currentScript?.src)) {
          window.rillLegacyMediaQueries += 1;
          media.addEventListener = undefined;
          media.removeEventListener = undefined;
        }
        return media;
      };
    });
  }
  await page.goto(url + query);
  await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  return page;
}

async function openStory(page, index = 0) {
  await page.locator('.story-card').nth(index).click();
  await page.waitForSelector('#reader-document');
}

async function settled(page) {
  await page.waitForFunction(() => !document.querySelector('.transitioning'));
  await page.evaluate(() => new Promise(resolve =>
    requestAnimationFrame(() => requestAnimationFrame(resolve))));
}

// Which panes are open, and how much room the article has.
async function panes(page) {
  await settled(page);
  return page.evaluate(() => {
    const expanded = id => !document.getElementById(id).parentElement
      .classList.contains('sidebar-collapsed');
    return {
      library: expanded('navigation_sidebar'),
      stories: expanded('story_sidebar'),
      ask: expanded('reader_agent_sidebar'),
      article: Math.round(
        document.querySelector('.reader-surface').getBoundingClientRect().width)
    };
  });
}

const openPanes = ({library, stories, ask}) => ({library, stories, ask});
const focused = (page, selector) => page.waitForFunction(
  selector => document.activeElement?.matches(selector), selector);

// The first paragraph the Reader can see.
const place = page => page.evaluate(() => {
  const top = document.querySelector('.reader-scroll').getBoundingClientRect().top;
  return [...document.querySelectorAll('#reader-document p')]
    .findIndex(paragraph => paragraph.getBoundingClientRect().bottom > top + 2);
});

async function wide() {
  const page = await open({width: 1440, height: 900}, '?stress=1');
  await openStory(page);
  await page.evaluate(() => {
    document.querySelector('.reader-scroll').scrollTop = 2600;
    document.querySelector('.story-list').scrollTop = 900;
  });
  // Rill notes the reading place once scrolling stops.
  await page.waitForTimeout(300);
  const reading = await place(page);
  assert.ok(reading > 0);

  await page.locator('.reader-agent-trigger').click();
  await focused(page, '#reader-agent-title');
  let now = await panes(page);
  assert.deepEqual(openPanes(now), {library: false, stories: true, ask: true},
    'Ask Rill folds only the Library');
  assert.ok(now.article >= 560, 'The article stays readable beside Ask Rill');
  assert.equal(await place(page), reading, 'Opening Ask Rill keeps the reading place');
  await page.screenshot({path: new URL('1440-ask.png', output).pathname});

  await page.keyboard.press('Escape');
  await focused(page, '.reader-agent-trigger');
  assert.deepEqual(openPanes(await panes(page)), {library: true, stories: true, ask: false});
  assert.equal(await place(page), reading, 'Closing Ask Rill keeps the reading place');

  const focusReading = page.locator('.reader-toolbar .pane-focus');
  await focusReading.click();
  now = await panes(page);
  assert.deepEqual(now, {library: false, stories: false, ask: false, article: 1440});
  assert.equal(await focusReading.getAttribute('aria-label'), 'Restore layout');
  assert.equal(await place(page), reading, 'Focusing the article keeps the reading place');
  await focusReading.click();
  assert.deepEqual(openPanes(await panes(page)), {library: true, stories: true, ask: false});
  assert.equal(await page.locator('.story-list').evaluate(list => list.scrollTop), 900);

  await page.locator('.library-hide').click();
  await focused(page, '.library-toggle');
  assert.equal((await panes(page)).library, false);
  await page.locator('.library-toggle').click();
  await focused(page, '.library-hide');
  assert.equal((await panes(page)).library, true);
  await page.close();
}

async function medium() {
  const page = await open({width: 820, height: 1100});
  await openStory(page, 1);
  assert.deepEqual(openPanes(await panes(page)), {library: false, stories: true, ask: false});

  await page.locator('.reader-agent-trigger').click();
  let now = await panes(page);
  assert.deepEqual(openPanes(now), {library: false, stories: false, ask: true});
  assert.ok(now.article > 420, 'The article stays readable beside Ask Rill');
  await page.locator('.queue-return').click();
  assert.deepEqual(openPanes(await panes(page)), {library: false, stories: true, ask: false});

  await page.locator('.library-toggle').click();
  assert.deepEqual(openPanes(await panes(page)), {library: true, stories: true, ask: false});
  await page.screenshot({path: new URL('820-library.png', output).pathname});
  await page.keyboard.press('Escape');
  await focused(page, '.library-toggle');
  assert.equal((await panes(page)).library, false);
  assert.equal(await page.locator('#reader-document').count(), 1,
    'Escape closes the Library, not the story');
  await page.locator('.library-toggle').click();
  await settled(page);
  await page.getByRole('radio', {name: 'All stories', exact: true}).check();
  await page.waitForFunction(() => document.querySelector('.queue-batch')?.dataset.queueView === 'all');
  assert.equal((await panes(page)).library, false, 'The Library closes after a choice');

  await page.setViewportSize({width: 1300, height: 900});
  assert.deepEqual(openPanes(await panes(page)), {library: true, stories: true, ask: false},
    'A wide window shows the Library again');
  await page.setViewportSize({width: 390, height: 844});
  await settled(page);
  assert.equal(await page.evaluate(() => window.rillUiAudit().horizontalOverflow), false);
  await page.close();
}

// Each side of both breakpoints, and the widths where Ask Rill used to overlap.
async function breakpoints() {
  const page = await open({width: 1500, height: 900});
  await openStory(page);
  await page.locator('.reader-agent-trigger').click();
  await focused(page, '#reader-agent-title');
  for (const width of [1500, 1440, 1200, 1101, 1100, 1099, 1024, 769, 768, 767, 390, 320]) {
    await page.setViewportSize({width, height: 900});
    await settled(page);
    const found = await page.evaluate(() => {
      const box = selector => document.querySelector(selector).getBoundingClientRect();
      return {
        article: box('#reader-document').right,
        ask: box('#reader_agent_sidebar').left,
        askWidth: box('#reader_agent_sidebar').width,
        covered: document.querySelector('.reader-surface').closest('[inert]') !== null,
        overflow: window.rillUiAudit().horizontalOverflow
      };
    });
    assert.equal(found.overflow, false, `No sideways scrolling at ${width}px`);
    if (width >= 768) {
      assert.ok(found.article <= found.ask, `Ask Rill covers the article at ${width}px`);
      assert.equal(found.covered, false);
    } else {
      assert.equal(Math.round(found.askWidth), width, `Ask Rill fills ${width}px`);
      assert.equal(found.covered, true, 'The covered article leaves the focus order');
    }
  }

  // Losing room without crossing a breakpoint counts too.
  await page.keyboard.press('Escape');
  await page.setViewportSize({width: 1920, height: 900});
  await settled(page);
  await page.locator('.reader-agent-trigger').click();
  assert.deepEqual(openPanes(await panes(page)), {library: true, stories: true, ask: true});
  await page.setViewportSize({width: 1101, height: 900});
  const narrowed = await panes(page);
  assert.equal(narrowed.library, false);
  assert.ok(narrowed.article >= 560, `The article keeps ${narrowed.article}px of 1101px`);
  await page.close();
}

async function skipLinks() {
  const page = await open({width: 1440, height: 900});
  await page.keyboard.press('Tab');
  await focused(page, '[data-rill-skip="rill-primary-surface"]');
  await page.keyboard.press('Enter');
  await page.waitForFunction(() =>
    document.querySelector('.reader-surface').contains(document.activeElement));
  for (const [target, landed] of [
    ['story_sidebar', '.story-card'],
    ['navigation_sidebar', '.library-heading'],
  ]) {
    await page.locator(`[data-rill-skip="${target}"]`).focus();
    await page.keyboard.press('Enter');
    await focused(page, landed);
  }
  await page.close();
}

async function draftsAndWidths() {
  const page = await open({width: 1680, height: 1000});
  const widths = () => page.evaluate(() => [
    'navigation_sidebar', 'story_sidebar', 'reader_agent_sidebar',
  ].map(id => document.getElementById(id).parentElement
    .style.getPropertyValue('--_sidebar-width')));
  const askFillsWindow = () => page.waitForFunction(() => {
    const sidebar = document.getElementById('reader_agent_sidebar');
    return document.getElementById('rill-app').dataset.paneFocus === 'ask' &&
      !document.querySelector('.transitioning') &&
      sidebar.getBoundingClientRect().width >= innerWidth - 1;
  });

  await openStory(page);
  for (const id of ['navigation_sidebar', 'story_sidebar']) {
    await page.locator(
      `.bslib-sidebar-layout:has(> #${id}) > .bslib-sidebar-resize-handle`,
    ).press('Shift+ArrowRight');
  }
  await page.locator('.reader-agent-trigger').click();
  await settled(page);
  const before = {widths: await widths(), panes: await panes(page)};
  const focusAsk = page.locator('.reader-agent-heading .pane-focus');
  await focusAsk.click();
  await askFillsWindow();
  const composer = page.locator('.tiptap');
  const draft = 'A draft that survives pane focus.';
  await composer.fill(draft);
  await page.screenshot({path: new URL('1680-focused-ask.png', output).pathname});

  for (const width of [1024, 768, 1680]) {
    await page.setViewportSize({width, height: 1000});
    await askFillsWindow();
    assert.equal(await composer.innerText(), draft);
    assert.equal(await page.evaluate(() => window.rillUiAudit().horizontalOverflow), false);
    assert.equal(await composer.evaluate(
      element => document.activeElement === element,
    ), true, `Ask Rill composer keeps keyboard focus at ${width}px`);
  }

  await focusAsk.click();
  await page.waitForFunction(() =>
    !document.getElementById('rill-app').hasAttribute('data-pane-focus'));
  assert.deepEqual({widths: await widths(), panes: await panes(page)}, before);
  assert.equal(await composer.innerText(), draft);
  assert.equal(await focusAsk.evaluate(element => document.activeElement === element), true);

  await focusAsk.click();
  await askFillsWindow();
  await page.keyboard.press('Escape');
  await page.waitForFunction(() =>
    !document.getElementById('rill-app').hasAttribute('data-pane-focus'));
  assert.deepEqual({widths: await widths(), panes: await panes(page)}, before);

  const chatSize = () => page.evaluate(() => parseFloat(
    getComputedStyle(document.querySelector('shiny-chat-container')).fontSize));
  const usualSize = await chatSize();
  await page.evaluate(() => document.documentElement.style.fontSize = '200%');
  await settled(page);
  assert.equal(await chatSize(), usualSize * 2, 'Ask Rill follows the text size');
  await page.setViewportSize({width: 320, height: 700});
  await settled(page);
  assert.equal(await page.evaluate(() => window.rillUiAudit().horizontalOverflow), false);
  if (legacy) {
    assert.ok(await page.evaluate(() => window.rillLegacyMediaQueries >= 4));
  }
  await page.close();
}

try {
  await Promise.all([wide(), medium(), breakpoints(), skipLinks(), draftsAndWidths()]);
  assert.deepEqual(errors, []);
  console.log('Panes, breakpoints, reading place, Library drawer, skip links, drafts, widths, scalable text and narrow reflow passed');
} finally {
  await browser.close();
}
