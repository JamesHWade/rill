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
  // Orientation has the whole width until the Reader asks for the queue.
  if (viewport.width >= 768) await page.evaluate(() => window.rillOpenQueue());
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
  await page.locator('[data-rill-skip="story_sidebar"]').press('Enter');
  await focused(page, '.story-card');
  assert.equal(await page.locator('.story-list').evaluate(list => list.scrollTop), 900);
  await page.locator('[data-rill-skip="rill-primary-surface"]').press('Enter');
  await focused(page, '#rill-primary-surface');
  assert.equal(await place(page), reading);

  await page.locator('.reader-agent-trigger').click();
  await focused(page, '#reader-agent-title');
  await page.locator('.reader-agent-heading .pane-focus').click();
  await settled(page);
  await page.locator('.tiptap').fill('Keep this draft');
  await page.locator('[data-rill-skip="rill-primary-surface"]').press('Enter');
  await settled(page);
  assert.equal(await page.evaluate(() => document.activeElement.id), 'rill-primary-surface');
  assert.equal(await page.locator('.tiptap').textContent(), 'Keep this draft');
  await page.keyboard.press('Escape');
  await settled(page);
  assert.equal(await place(page), reading);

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

async function skipLinks(width) {
  const page = await open({width, height: 900}, '?stress=1');
  const compact = width < 768;
  const reading = 'rill-primary-surface';
  const library = 'navigation_sidebar';
  const stories = 'story_sidebar';
  const link = id => `[data-rill-skip="${id}"]`;
  async function skip(id, target) {
    await page.locator(link(id)).focus();
    await page.keyboard.press('Enter');
    await settled(page);
    await focused(page, target);
    const reached = await page.evaluate(() => {
      const el = document.activeElement;
      const box = el.getBoundingClientRect();
      const front = document.elementFromPoint(box.x + box.width / 2, box.y + 5);
      return !el.closest('[inert], [aria-hidden="true"]') &&
        el.matches(':focus-visible') && el.contains(front);
    });
    assert.ok(reached, `${id} receives visible, uncovered focus at ${width}px`);
  }

  for (const [key, id] of [
    ['Tab', reading], ['Tab', stories], ['Tab', library],
    ['Shift+Tab', stories], ['Shift+Tab', reading]
  ]) {
    await page.keyboard.press(key);
    await focused(page, link(id));
    await settled(page);
    assert.ok(await page.locator(link(id)).evaluate(el =>
      el.matches(':focus-visible') && el.getBoundingClientRect().top >= 0));
  }
  await skip(reading, compact ? '.story-card' : '#rill-primary-surface');
  await skip(library, '.library-heading');
  await page.getByRole('complementary', {name: 'Library'}).waitFor();
  await skip(stories, '.story-card');
  await page.getByRole('complementary', {name: 'Stories'}).waitFor();
  await page.keyboard.press('Tab');
  assert.ok(await page.evaluate(() => document.activeElement.closest('.story-row') !== null));
  await page.keyboard.press('Shift+Tab');
  await focused(page, '.story-card');
  await page.keyboard.press('Enter');
  const article = page.locator('#reader-document');
  await article.waitFor();
  const id = await article.getAttribute('data-document-id');
  await page.locator('.reader-agent-trigger').click();
  await focused(page, '#reader-agent-title');
  if (!compact) await page.locator('.reader-agent-heading .pane-focus').click();
  await page.locator('.tiptap').fill('An unsent draft');
  await skip(reading, '.reader-surface :focus');
  await page.getByRole('region', {name: 'Reading'}).waitFor();
  await skip(library, '.library-heading');
  await skip(stories, '.story-card');
  assert.equal(await article.getAttribute('data-document-id'), id);
  assert.equal(await page.locator('.tiptap').textContent(), 'An unsent draft');
  if (width === 1440) {
    const later = page.locator('.story-card').nth(22);
    const selected = await later.getAttribute('data-entry-id');
    await later.click();
    await page.waitForFunction(entry =>
      window.rillUiAudit().selectedEntryId === entry, selected);
    await settled(page);
    const list = page.locator('.story-list');
    await list.evaluate(el => el.scrollTop = 0);
    await skip(stories, '.story-card');
    assert.equal(await list.evaluate(el => el.scrollTop), 0);
    assert.equal(await article.getAttribute('data-entry-id'), selected);
  }
  await page.goto(url);
  await page.locator('#rill-orientation').waitFor();
  await skip(stories, '.story-card');
  await skip(reading, '#rill-orientation :focus');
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

// Ask Rill is about one story. Opening another one closes it, wherever that is.
async function anotherStory() {
  const title = page => page.locator('#reader-document').getAttribute('data-title');
  const another = (page, before) => page.waitForFunction(before => {
    const now = document.getElementById('reader-document')?.dataset.title;
    return now && now !== before;
  }, before);
  const ask = async page => {
    await page.locator('.reader-agent-trigger').click();
    await focused(page, '#reader-agent-title');
    assert.equal((await panes(page)).ask, true);
  };
  const closed = {library: true, stories: true, ask: false};

  const page = await open({width: 1440, height: 900});
  await openStory(page);
  await ask(page);
  assert.equal((await panes(page)).library, false);
  let before = await title(page);
  await page.locator('.story-card').nth(1).click();
  await another(page, before);
  assert.deepEqual(openPanes(await panes(page)), closed);
  await page.waitForTimeout(300);
  assert.equal(await page.evaluate(() => document.activeElement.matches('.reader-agent-trigger')), false,
    'Focus stays with the story that was opened');

  // The same story again, or a question about it, leaves the panel alone.
  await ask(page);
  await page.locator('.story-card').nth(1).click();
  await page.waitForTimeout(300);
  assert.equal((await panes(page)).ask, true);
  before = await title(page);
  await page.locator('#reader-agent-title').focus();
  await page.keyboard.press('j');
  await another(page, before);
  assert.deepEqual(openPanes(await panes(page)), closed);
  await focused(page, '.reader-agent-trigger');
  await page.close();

  // A pick keeps its panel while the Reader looks at the others.
  const picks = await open({width: 1440, height: 900});
  const back = async () => {
    await picks.locator('.path-return').click();
    await picks.locator('#rill-orientation .stream.is-drawn').waitFor();
  };
  await picks.evaluate(() => window.rillShowOrientation());
  await picks.locator('.is-next .orientation-open').click();
  await picks.waitForSelector('#reader-document');
  const first = await title(picks);
  await ask(picks);
  await back();
  await picks.locator('.orientation-read').filter({hasText: first}).click();
  await picks.waitForSelector('#reader-document');
  assert.equal(await title(picks), first);
  assert.equal((await panes(picks)).ask, true);
  await back();
  await picks.locator('.is-next .orientation-open').click();
  await picks.waitForSelector('#reader-document');
  assert.notEqual(await title(picks), first);
  assert.equal((await panes(picks)).ask, false);
  await focused(picks, '.article-header h1');

  // Under a story, the next pick closes it too.
  before = await title(picks);
  await ask(picks);
  await picks.locator('#stream-after .is-next .orientation-open').click();
  await another(picks, before);
  assert.equal((await panes(picks)).ask, false);
  await focused(picks, '.article-header h1');
  await picks.waitForTimeout(300);
  await focused(picks, '.article-header h1');
  await picks.close();
}

try {
  await Promise.all([wide(), medium(), breakpoints(), draftsAndWidths(), anotherStory()]);
  for (const width of [320, 390, 1024, 1440]) await skipLinks(width);
  assert.deepEqual(errors, []);
  console.log('Panes, breakpoints, reading place, another story, Library drawer, skip links, drafts, widths, scalable text and narrow reflow passed');
} finally {
  await browser.close();
}
