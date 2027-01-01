import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/evidence/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];

const quiet = page => page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false'
  && !document.documentElement.classList.contains('shiny-busy'));
const composer = '#reader_chat [contenteditable]';

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run(document,
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
}

// The words that are lit in the answer and in the story.
const lit = page => page.evaluate(() => ['rill-claim', 'rill-passage'].map(name =>
  [...CSS.highlights.get(name) || []].map(range => range.toString().replace(/\s+/g, ' ')).join()));
const inView = page => page.evaluate(() => {
  const range = [...CSS.highlights.get('rill-passage')][0].getBoundingClientRect();
  const pane = document.querySelector('.reader-scroll').getBoundingClientRect();
  return range.top >= pane.top && range.bottom <= pane.bottom;
});
const top = page => page.locator('.reader-scroll').evaluate(pane => pane.scrollTop);
const focused = page => page.evaluate(() => document.activeElement.textContent.trim());

async function visit(width, scheme, story = 'other logbook') {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 700}, reducedMotion: 'reduce', colorScheme: scheme,
    hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  page.setDefaultTimeout(15000);
  page.on('pageerror', error => errors.push(error.message));
  page.shot = name => page.screenshot({path: new URL(`${name}-${width}-${scheme}.png`, output).pathname});
  await page.goto(story === 'other logbook'
    ? `${url}/?highlights=evidence-${width}-${scheme}-${process.pid}` : url);
  await quiet(page);
  await page.evaluate(() => window.rillQueueView('all'));
  await page.locator('.story-card', {hasText: story}).click();
  await page.locator('#story-highlights').waitFor({state: 'attached'});
  await quiet(page);
  await page.evaluate(() => window.rillOpenAskRill(null));
  await ask(page, 'Main points', 'Nobody has said what comes next.');
  return page;
}

async function ask(page, question, answer) {
  await page.locator(composer).fill(question);
  await page.keyboard.press('Enter');
  await page.locator('rill-answer').last().waitFor();
  await page.locator('.shiny-chat-messages').getByText(answer).last().waitFor();
  await page.waitForFunction(selector =>
    document.activeElement === document.querySelector(selector), composer);
  await quiet(page);
}

const numbers = page => page.locator('rill-passage button');
const card = page => page.locator('#passage-card:popover-open');
const quote = page => card(page).locator('mark').innerText();

// The story is beside the answer.
async function beside(width, scheme) {
  const page = await visit(width, scheme);
  // In reading order, whatever the model called them.
  assert.deepEqual(await numbers(page).allInnerTexts(), ['1', '2', '3', '4', '1']);
  const margin = page.locator('#passage-margin button');
  assert.deepEqual((await margin.allInnerTexts()).sort(), ['1', '2', '3', '4']);
  await page.shot('answer');
  await audit(page);

  // Pointing at a number lights its claim, and moves nothing.
  await numbers(page).nth(2).hover();
  assert.equal((await lit(page))[0], 'One point comes from the middle.');
  assert.equal(await top(page), 0);
  assert.deepEqual(await page.locator('#passage-margin .is-lit').allInnerTexts(), ['3']);
  await page.mouse.move(5, 5);
  assert.deepEqual(await lit(page), ['', '']);

  // Opening one takes the story there, and closing it goes back.
  await numbers(page).first().focus();
  await page.keyboard.press('Enter');
  await card(page).waitFor();
  const first = await quote(page);
  assert.deepEqual(await lit(page), ['The story opens with this.', first]);
  assert.ok(await inView(page));
  const away = await top(page);
  assert.ok(away > 0, 'The passage is further down');
  await page.shot('card');
  await audit(page);
  await page.keyboard.press('ArrowRight');
  assert.notEqual(await quote(page), first);
  assert.equal((await lit(page))[0], 'It ends somewhere else.');
  assert.ok(await inView(page));
  await page.keyboard.press('ArrowLeft');
  await page.keyboard.press('Escape');
  assert.equal(await card(page).count(), 0);
  assert.equal(await top(page), 0);
  assert.equal(await focused(page), '1');
  assert.ok(await page.locator('#reader_agent_sidebar').isVisible());

  // Tab past the last action closes it, too.
  await page.keyboard.press('Enter');
  await page.keyboard.press('Shift+Tab');
  assert.equal(await card(page).count(), 0);
  assert.equal(await focused(page), '1');

  // A Reader who scrolls the story stays where they are.
  await numbers(page).first().click();
  await page.locator('.reader-scroll').hover({position: {x: 200, y: 300}});
  await page.mouse.wheel(0, 120);
  await page.waitForFunction(was => document.querySelector('.reader-scroll').scrollTop > was, away);
  const stayed = await top(page);
  await card(page).getByRole('button', {name: 'Close'}).click();
  assert.equal(await top(page), stayed);

  // So does one who reads on from the passage.
  await page.locator('.reader-scroll').evaluate(pane => { pane.scrollTop = 0; });
  await numbers(page).first().click();
  await card(page).getByRole('button', {name: 'Read from here'}).click();
  assert.equal(await top(page), away);
  assert.ok(await page.evaluate(() => Boolean(document.activeElement.closest('#reader-document'))));

  // A passage can become the Reader's own highlight.
  await numbers(page).nth(3).click();
  await card(page).getByRole('button', {name: 'Highlight', exact: true}).click();
  assert.ok(await card(page).getByRole('button', {name: 'Highlighted'}).isDisabled());
  const marked = await quote(page);
  await page.keyboard.press('Escape');
  await page.locator('.my-highlight', {hasText: marked.slice(0, 40)}).waitFor({state: 'attached'});
  await quiet(page);
  await numbers(page).nth(3).click();
  assert.ok(await card(page).getByRole('button', {name: 'Highlighted'}).isDisabled());

  // A mark in the margin goes to its claim.
  await page.keyboard.press('Escape');
  await page.locator('.reader-scroll').evaluate(pane => { pane.scrollTop = 0; });
  const mark = margin.first();
  const number = await mark.innerText();
  await mark.click();
  assert.equal(await focused(page), number);

  // The marks leave with the panel, and with the story.
  await page.evaluate(() => window.rillCloseAskRill());
  await page.waitForFunction(() => !document.querySelector('#passage-margin button'));
  await page.evaluate(() => window.rillOpenAskRill(null));
  await margin.first().waitFor();
  await page.context().close();
}

// An answer from elsewhere lists its sources, and leaves the margin alone.
async function elsewhere(width, scheme) {
  const page = await visit(width, scheme, 'Welcome to Rill');
  await ask(page, 'What else', 'The plan agrees.');
  await page.getByRole('button', {name: '2 sources'}).waitFor();
  // A claim lights up whole when it has a link in it.
  await numbers(page).last().hover();
  assert.equal((await lit(page))[0], 'The plan agrees.');
  await page.mouse.move(5, 5);
  assert.equal(await page.locator('rill-answer').first().getByText(/source/).isVisible(), false);
  await page.getByRole('button', {name: '2 sources'}).click();
  const sources = page.locator('#answer-sources');
  await sources.getByRole('button').first().waitFor();
  assert.deepEqual(await sources.locator('.answer-source-title').allInnerTexts(),
    ['Read faster with the keyboard', 'The harbor plan']);
  await page.shot('sources');
  await audit(page);
  await sources.getByRole('button', {name: /Read faster/}).click();
  await card(page).getByText('Quoted from another story').waitFor();
  assert.ok(await card(page).getByRole('button', {name: 'Open story'}).isVisible());
  assert.equal(await card(page).getByRole('button', {name: /Highlight/}).count(), 0);
  assert.equal(await page.locator('#passage-margin .is-lit').count(), 0);
  await page.shot('elsewhere');

  // That story has a conversation of its own.
  await card(page).getByRole('button', {name: 'Open story'}).click();
  await page.waitForFunction(() =>
    document.getElementById('reader-document')?.dataset.title === 'Read faster with the keyboard');
  await page.locator('#reader_agent_sidebar').waitFor({state: 'hidden'});
  await page.context().close();
}

// Ask Rill covers the story on a phone.
async function over(width, scheme) {
  const page = await visit(width, scheme);
  assert.equal(await page.locator('#passage-margin button').count(), 0);
  // No number starts a line.
  const alone = await numbers(page).evaluateAll(found => found.filter(button => {
    const range = document.createRange();
    range.selectNodeContents(button.parentElement.previousSibling);
    const before = Array.from(range.getClientRects()).pop();
    return before.bottom < button.getBoundingClientRect().top;
  }).length);
  assert.equal(alone, 0);
  await page.shot('answer');
  await audit(page);

  await numbers(page).nth(1).tap();
  const sheet = await card(page).boundingBox();
  assert.ok(sheet.x === 0 && sheet.width === width && Math.round(sheet.y + sheet.height) === 700);
  await page.shot('card');
  await audit(page);

  // A press above the sheet only closes it.
  await page.touchscreen.tap(width - 24, 24);
  assert.equal(await card(page).count(), 0);
  assert.ok(await page.locator('#reader_agent_sidebar').isVisible());

  // The story shows the passage, and the way back leads to its number.
  await numbers(page).nth(1).tap();
  const cited = await quote(page);
  await card(page).getByRole('button', {name: 'Show in story'}).tap();
  const back = page.getByRole('button', {name: 'Back to the answer'});
  await back.waitFor();
  await page.waitForFunction(() => CSS.highlights.has('rill-passage'));
  assert.equal((await lit(page))[1], cited);
  assert.ok(await inView(page));
  await page.waitForTimeout(400);
  await page.shot('story');
  await audit(page);
  await back.tap();
  await page.waitForFunction(() => document.activeElement.matches('.passage-number'));
  assert.equal(await focused(page), '2');
  assert.ok(await back.isHidden());
  await page.context().close();
}

try {
  const only = process.env.WIDTHS?.split(',').map(Number);
  const runs = [[1440, 'light', beside], [1440, 'dark', beside], [1024, 'light', beside],
    [1440, 'light', elsewhere], [390, 'light', elsewhere],
    [390, 'light', over], [390, 'dark', over], [320, 'light', over]]
    .filter(([width]) => !only || only.includes(width));
  await Promise.all(runs.map(([width, scheme, check]) => check(width, scheme)));
  assert.deepEqual(errors, []);
} finally {
  await browser.close();
}
