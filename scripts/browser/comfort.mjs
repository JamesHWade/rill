import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/comfort/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];
const results = [];

const quiet = page => page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false'
  && !document.documentElement.classList.contains('shiny-busy'));
const shown = page => page.evaluate(() => {
  const article = document.getElementById('reader-document');
  const visible = article?.checkVisibility({visibilityProperty: true, opacityProperty: true});
  return visible ? article.dataset.entryId : null;
});
const showsStory = (page, id) => page.waitForFunction(id => {
  const article = document.getElementById('reader-document');
  const visible = article?.checkVisibility({visibilityProperty: true, opacityProperty: true});
  return (visible ? article.dataset.entryId : null) === id;
}, id);
const address = page => page.evaluate(() => window.location.hash);

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run(document,
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
}

async function open(viewport, options = {}) {
  const context = await browser.newContext({viewport, reducedMotion: 'reduce', ...options});
  const page = await context.newPage();
  page.setDefaultTimeout(45000);
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  await quiet(page);
  return page;
}

async function toQueue(page) {
  if (page.viewportSize().width < 768) await page.evaluate(() => window.rillOpenQueue());
  await page.locator('.story-card').first().waitFor();
}

// Back leaves the story, Forward returns to it, and a reload keeps it.
async function history(width) {
  const page = await open({width, height: 900});
  await toQueue(page);
  const lengthBefore = await page.evaluate(() => window.history.length);
  await page.locator('.story-card').first().click();
  await page.waitForFunction(() => window.location.hash.startsWith('#story='));
  const first = await shown(page);
  assert.equal(await address(page), `#story=${first}`);
  await page.waitForFunction(() => document.title.endsWith(' \u00b7 Rill'));
  const title = await page.title();

  await page.keyboard.press('j');
  await page.waitForFunction(id => window.location.hash !== `#story=${id}`, first);
  const second = await page.evaluate(() => window.location.hash.slice('#story='.length));
  await showsStory(page, second);
  await page.waitForFunction(title => document.title !== title, title);
  assert.equal(await page.evaluate(() => window.history.length), lengthBefore + 1,
    'Moving between stories adds one step to go back, not many');

  await page.goBack();
  await showsStory(page, null);
  assert.equal(await address(page), '');
  assert.equal(await page.title(), 'Rill');
  assert.ok(await page.locator('.story-card').first().isVisible(), 'Back leads to the queue');
  await quiet(page);

  await page.goForward();
  await showsStory(page, second);
  assert.equal(await address(page), `#story=${second}`);
  await quiet(page);

  await page.reload();
  await quiet(page);
  await showsStory(page, second);
  assert.equal(await address(page), `#story=${second}`, 'A reload returns to the story');

  // Closing a story in the page goes back too, so Back never reopens it.
  if (width < 768) await page.locator('.queue-return').click();
  else await page.keyboard.press('Escape');
  await showsStory(page, null);
  await page.waitForFunction(() => window.location.hash === '');
  await page.close();

  // A bookmark has nothing of Rill's behind it.
  const bookmark = await open({width, height: 900});
  await bookmark.goto('about:blank');
  await bookmark.goto(`${url}/#story=${first}`);
  await quiet(bookmark);
  await showsStory(bookmark, first);
  if (width < 768) await bookmark.locator('.queue-return').click();
  else await bookmark.keyboard.press('Escape');
  await showsStory(bookmark, null);
  assert.equal(await address(bookmark), '');

  // An address for a story that isn't in the Library doesn't stick.
  await bookmark.goto('about:blank');
  await bookmark.goto(`${url}/#story=missing-story`);
  await quiet(bookmark);
  await bookmark.waitForFunction(() => window.location.hash === '');
  assert.equal(await shown(bookmark), null);
  await bookmark.close();
  results.push({history: width});
}

// A choice applies at once, survives a reload, and keeps the reading place.
async function textSettings(width) {
  const page = await open({width, height: 900});
  await toQueue(page);
  await page.locator('.story-card').first().click();
  await page.locator('#reader-document').waitFor();
  await quiet(page);
  const look = () => page.evaluate(() => {
    const paragraph = document.querySelector('#reader-document p');
    const style = getComputedStyle(paragraph);
    return {size: parseFloat(style.fontSize), face: style.fontFamily,
      width: document.getElementById('reader-document').getBoundingClientRect().width};
  });
  const choose = async name => {
    await page.getByRole('button', {name: 'Text settings', exact: true}).click();
    const choice = page.getByRole('radio', {name, exact: true});
    await choice.check();
    assert.equal(await choice.isChecked(), true);
    await page.keyboard.press('Escape');
    await page.waitForFunction(() => !document.querySelector('.text-settings.show'));
  };
  const before = await look();
  // The toolbar re-renders when a story's state changes. The menu stays open.
  await page.getByRole('button', {name: 'Text settings', exact: true}).click();
  await page.locator('.text-settings.show').waitFor();
  await page.getByRole('radio', {name: 'Medium', exact: true}).first().focus();
  await audit(page);
  await page.evaluate(() => window.Shiny.setInputValue('toggle_star', 1, {priority: 'event'}));
  await page.locator('#toggle_star[aria-pressed="true"]').waitFor();
  await page.waitForFunction(() => document.querySelector('.text-settings.show')
    && document.activeElement.id === 'rill_text_size-medium');
  await page.keyboard.press('Escape');
  await choose('Larger');
  const larger = await look();
  assert.ok(larger.size > before.size * 1.2, `${before.size} grows to ${larger.size}`);
  await choose('Sans');
  assert.notEqual((await look()).face, before.face);
  assert.ok(await shown(page), 'Escape closes the menu, not the story');
  assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth), false);
  assert.deepEqual(await page.evaluate(() => [...document.querySelectorAll('.reader-toolbar :is(button, a)')]
    .filter(control => control.checkVisibility() && (control.getBoundingClientRect().right > innerWidth ||
      control.scrollWidth > control.clientWidth + 1)).map(control => control.title)), [],
  'Every toolbar button fits');
  if (width >= 768) {
    await choose('Short');
    const short = await look();
    await choose('Long');
    assert.ok((await look()).width > short.width);
  } else {
    await page.getByRole('button', {name: 'Text settings', exact: true}).click();
    assert.equal(await page.locator('.text-width').isVisible(), false);
    await page.keyboard.press('Escape');
  }
  await page.screenshot({path: new URL(`${width}-larger.png`, output).pathname});
  await page.reload();
  await quiet(page);
  await page.locator('#reader-document').waitFor();
  assert.equal((await look()).size, larger.size);
  await page.getByRole('button', {name: 'Text settings', exact: true}).click();
  assert.equal(await page.getByRole('radio', {name: 'Larger', exact: true}).isChecked(), true);
  await page.context().close();
  results.push({textSettings: width});
}

async function shortcuts() {
  const page = await open({width: 1440, height: 900});
  await page.locator('.story-card').first().click();
  await page.locator('#reader-document').waitFor();
  await quiet(page);
  const id = await shown(page);
  const isUnread = unread => page.waitForFunction(unread => document.querySelector('.story-card')
    .classList.contains('is-read') !== unread, unread);
  await isUnread(false);

  await page.keyboard.press('?');
  const dialog = page.getByRole('dialog', {name: 'Keyboard shortcuts', exact: true});
  await dialog.waitFor();
  await audit(page);
  await page.screenshot({path: new URL('shortcuts.png', output).pathname});
  await page.keyboard.press('j');
  assert.equal(await shown(page), id, 'Shortcuts pause while the list is open');
  await page.keyboard.press('Escape');
  await dialog.waitFor({state: 'hidden'});
  assert.equal(await shown(page), id, 'Escape closes the list, not the story');

  await page.keyboard.press('m');
  await isUnread(true);
  await quiet(page);
  await page.keyboard.press('m');
  await isUnread(false);
  await quiet(page);

  // The open story can be missing from the queue, for example during a search.
  await page.keyboard.press('/');
  await page.keyboard.type('mouse');
  await page.waitForFunction(id =>
    !document.querySelector(`.story-row[data-entry-id="${id}"]`), id);
  await quiet(page);
  await page.evaluate(() => document.activeElement.blur());
  assert.equal(await shown(page), id);
  await page.keyboard.press('m');
  await page.locator('#mark_read').waitFor();
  await quiet(page);
  await page.keyboard.press('m');
  await page.locator('#mark_unread').waitFor();
  await quiet(page);

  await page.keyboard.press('a');
  await page.waitForFunction(() => document.querySelector('.reader-agent-trigger')
    ?.getAttribute('aria-expanded') === 'true' && document.activeElement?.matches('#reader_agent_sidebar [contenteditable="true"]'));
  await page.keyboard.type('jm?');
  assert.equal(await shown(page), id, 'Shortcuts pause while the Reader types');
  await page.close();
  results.push({shortcuts: true});
}

// Links within an article move the page and leave the address alone.
async function links() {
  const page = await open({width: 390, height: 844});
  await toQueue(page);
  await page.locator('.story-card').first().click();
  await page.locator('#reader-document').waitFor();
  await quiet(page);
  await page.evaluate(() => {
    const article = document.getElementById('reader-document');
    article.insertAdjacentHTML('afterbegin', '<p><a href="#note-1" id="ref-1">1</a></p>');
    article.insertAdjacentHTML('beforeend', '<div style="height:1500px"></div><p id="note-1">A note.</p>');
  });
  const before = await address(page);
  await page.locator('#ref-1').click();
  await page.waitForFunction(() => {
    const box = document.getElementById('note-1').getBoundingClientRect();
    return box.top >= 0 && box.bottom <= window.innerHeight;
  });
  assert.equal(await address(page), before);
  assert.equal(await page.evaluate(() => document.activeElement.id), 'note-1');
  await page.close();
  results.push({links: true});
}

try {
  await Promise.all([history(390), history(1440), textSettings(320), textSettings(390), textSettings(430), textSettings(1440), shortcuts(), links()]);
  assert.deepEqual(errors, []);
} finally {
  await fs.writeFile(new URL('results.json', output), JSON.stringify({results, errors}, null, 2));
  await browser.close();
}
console.log(JSON.stringify({results, errors}));
