import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/passages/', import.meta.url);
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

const select = (page, paragraph) => page.evaluate(paragraph => {
  const range = document.createRange();
  range.selectNodeContents(document.querySelectorAll('#reader-document p')[paragraph]);
  getSelection().removeAllRanges();
  getSelection().addRange(range);
  return getSelection().toString();
}, paragraph);

const only = process.env.WIDTHS?.split(',').map(Number);
async function passages(width) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 900}, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch,
    permissions: ['clipboard-read', 'clipboard-write']
  });
  const page = await context.newPage();
  page.setDefaultTimeout(45000);
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  await quiet(page);
  await page.evaluate(() => window.rillOpenQueue());
  await page.locator('.story-card').first().click();
  await page.locator('#reader-document p').first().waitFor();
  await quiet(page);
  const actions = page.locator('#passage-actions');
  assert.ok(await actions.isHidden());

  // The actions sit by the selection, inside the article, and leave with it.
  const passage = await select(page, 1);
  await actions.waitFor();
  const [bar, article] = [await actions.boundingBox(),
    await page.locator('.reader-scroll').boundingBox()];
  assert.ok(bar.x >= article.x && bar.x + bar.width <= article.x + article.width,
    `The actions fit at ${width}px`);
  await audit(page);
  await page.screenshot({path: new URL(`select-${width}.png`, output).pathname});
  await page.evaluate(() => getSelection().removeAllRanges());
  await actions.waitFor({state: 'hidden'});

  // Explain asks at once, and the answer cites the story.
  await select(page, 1);
  await actions.getByRole('button', {name: 'Explain'}).click();
  const answer = page.locator('.shiny-chat-messages');
  await answer.getByText('This answer is a fixture.').waitFor();
  assert.match(await page.locator('.shiny-chat-user-message').innerText(),
    new RegExp(`${passage.slice(0, 20)}[^]*What does this passage mean`));
  const citation = answer.locator('rill-passage button').first();
  await answer.getByText('No passage cited', {exact: true}).first().waitFor();
  await citation.focus();
  await page.keyboard.press('Enter');
  const card = page.getByRole('dialog', {name: 'Quoted from the story'});
  await card.waitFor();
  await page.screenshot({path: new URL(`citation-${width}.png`, output).pathname});
  await audit(page);

  // The story marks the exact words, where the Reader can see them, unless it's
  // another copy.
  const cited = await page.locator('rill-passage').getAttribute('data-quote');
  const copy = await page.locator('#reader-document').getAttribute('data-document-id');
  assert.ok(copy);
  assert.equal(await page.locator('rill-passage').getAttribute('data-document-id'), copy);
  const show = card.getByRole('button', {name: touch ? 'Show in story' : 'Read from here'});
  await show.waitFor();
  await page.locator('#reader-document').evaluate(node => node.dataset.documentId = 'replacement');
  await page.keyboard.press('Escape');
  await page.keyboard.press('Enter');
  await card.waitFor();
  assert.equal(await page.evaluate(() => CSS.highlights.has('rill-passage')), false);
  assert.ok(await show.isHidden());
  await page.keyboard.press('Escape');
  await page.locator('#reader-document').evaluate((node, id) => node.dataset.documentId = id, copy);
  await page.keyboard.press('Enter');
  await show.click();
  await page.waitForFunction(() => CSS.highlights.has('rill-passage'));
  await page.waitForFunction(() => document.activeElement.closest('#reader-document'));
  const mark = await page.evaluate(() => {
    const range = [...CSS.highlights.get('rill-passage')][0];
    const {top, bottom, left, width} = range.getBoundingClientRect();
    const pane = document.querySelector('.reader-scroll').getBoundingClientRect();
    const seen = document.elementFromPoint(left + width / 2, top + 8);
    return {
      text: range.toString().replace(/\s+/g, ' '),
      inView: top >= pane.top && bottom <= pane.bottom && Boolean(seen.closest('#reader-document')),
      focused: document.activeElement.contains(range.startContainer)
    };
  });
  assert.deepEqual(mark, {text: cited, inView: true, focused: true});
  await page.screenshot({path: new URL(`passage-${width}.png`, output).pathname});

  // Ask about this keeps the draft, and so does the A key.
  if (touch) await page.locator('.reader-agent-trigger').click();
  await page.locator(composer).click();
  await page.keyboard.type('Is that all?');
  if (touch) await page.evaluate(() => window.rillCloseAskRill());
  else await page.locator('#reader-document p').nth(2).click();
  const second = await select(page, 2);
  if (touch) await actions.getByRole('button', {name: /Ask about this/}).click();
  else await page.keyboard.press('a');
  const chip = page.getByRole('group', {name: 'Asking about a passage'});
  const ready = () => page.waitForFunction(composer =>
    document.activeElement === document.querySelector(composer), composer);
  await chip.getByText(second).waitFor();
  await ready();
  assert.equal(await page.locator(composer).innerText(), 'Is that all?');
  await audit(page);
  await page.screenshot({path: new URL(`quote-${width}.png`, output).pathname});
  await page.keyboard.press('Enter');
  await page.waitForFunction(() => document.querySelectorAll('.shiny-chat-user-message').length === 2);
  await chip.waitFor({state: 'hidden'});
  assert.equal((await page.locator(composer).innerText()).trim(), '');
  const asked = page.locator('.shiny-chat-user-message').last();
  assert.equal(await asked.locator('blockquote').innerText(), second);
  assert.match(await asked.innerText(), /Is that all\?$/);
  // Shiny can be idle between chunks. Wait for the final, verified citation
  // before starting a new selection while the composer regains focus.
  await answer.locator('rill-passage').nth(1).waitFor();
  await quiet(page);

  // Edit puts a question back with its passage, and leaves the answer alone.
  await asked.getByRole('button', {name: 'Change this question'}).click();
  await chip.getByText(second).waitFor();
  await ready();
  assert.equal(await page.locator(composer).innerText(), 'Is that all?');
  await chip.getByRole('button', {name: 'Ask without this passage'}).click();
  await chip.waitFor({state: 'hidden'});
  await ready();
  await page.keyboard.press('ControlOrMeta+a');
  await page.keyboard.press('Backspace');
  await page.waitForFunction(composer =>
    !document.querySelector(composer).innerText.trim(), composer);

  // A passage can be asked about without writing anything.
  if (touch) await page.evaluate(() => window.rillCloseAskRill());
  else await page.locator('#reader-document p').nth(2).click();
  await select(page, 2);
  await actions.getByRole('button', {name: /Ask about this/}).click();
  await chip.getByText(second).waitFor();
  await ready();
  await page.keyboard.press('Enter');
  assert.equal(await page.locator('.shiny-chat-user-message').count(), 2);
  await chip.getByRole('button', {name: 'Find more'}).click();
  await asked.getByText('What else have I read about this?').waitFor();
  await page.waitForFunction(() => document.querySelectorAll('rill-answer').length === 3);
  await quiet(page);

  // Each answer keeps its own actions, with the newest like the rest.
  const copyOf = async button => {
    await button.click();
    await button.getByText('Copied').waitFor();
    return page.evaluate(() => navigator.clipboard.readText());
  };
  const copyButton = answer.locator('[data-answer-action="copy"]');
  assert.equal(await copyOf(copyButton.first()), 'The story says so near its end.\n\nThis answer is a fixture. [No passage cited]');

  // The model can cite a genuine passage for an invented price. The sentence
  // stays, with a note after it.
  await page.locator(composer).fill('Check the fare');
  await page.keyboard.press('Enter');
  await answer.getByText('Number not in the source', {exact: true}).waitFor();
  // The note arrives before shinychat finishes the stream and
  // restores the composer. Wait for that handoff before testing Copy.
  await page.waitForFunction(selector =>
    document.activeElement === document.querySelector(selector), composer);
  await quiet(page);
  assert.match(await answer.innerText(), /83009/);
  assert.equal(await answer.locator('rill-passage').count(), 4);
  assert.equal(await copyOf(copyButton.last()), 'The story says the fare is $83009. [Number not in the source]');

  await page.locator(composer).fill('Cut short');
  await page.keyboard.press('Enter');
  await answer.getByText('Partial answer', {exact: true}).waitFor();
  await page.waitForFunction(selector =>
    document.activeElement === document.querySelector(selector), composer);
  await quiet(page);
  assert.equal(await copyOf(copyButton.last()), 'Partial answer\n\nThe missing number is');

  // Closing Ask Rill puts the keyboard back in the story, and A does too.
  const reading = () => page.waitForFunction(() =>
    document.activeElement.matches('.reader-agent-trigger'));
  await page.evaluate(() => window.rillCloseAskRill());
  await reading();
  await page.evaluate(() => document.activeElement.blur());
  await select(page, 2);
  await actions.getByRole('button', {name: /Ask about this/}).click();
  await page.waitForFunction(composer =>
    document.querySelector(composer) === document.activeElement, composer);
  await page.evaluate(() => window.rillCloseAskRill());
  await reading();
  await page.locator('.reader-agent-trigger').click();
  await page.waitForFunction(() => document.activeElement.id === 'reader-agent-title');
  await page.keyboard.press('a');
  await reading();

  if (!touch) {
    // The Reader can move focus back to the story while Ask Rill is open.
    await page.locator('.reader-agent-trigger').click();
    await page.waitForFunction(() => document.activeElement.id === 'reader-agent-title');
    await page.locator('#rill-primary-surface').focus();
    await page.keyboard.press('a');
    await reading();
  }

  await page.locator('.reader-agent-trigger').click();
  const clear = page.locator('#delete_questions');
  const choose = async () => {
    await page.locator('#ask_rill_menu').click();
    await clear.click();
  };
  await choose();
  const dialog = page.locator('.modal.show');
  await dialog.getByText('Delete questions about this copy?').waitFor();
  assert.match(await dialog.innerText(), /5 attempts/);
  assert.match(await dialog.innerText(), /saved ratings keep their own copies/);
  await page.screenshot({path: new URL(`deletion-${width}.png`, output).pathname});
  await dialog.getByRole('button', {name: 'Cancel'}).click();
  await dialog.waitFor({state: 'hidden'});
  assert.equal(await answer.locator('.shiny-chat-user-message').count(), 5);
  await choose();
  await dialog.getByRole('button', {name: 'Delete questions', exact: true}).click();
  await dialog.waitFor({state: 'hidden'});
  await clear.waitFor({state: 'hidden'});
  await page.waitForFunction(() => !document.querySelector('.shiny-chat-user-message'));
  assert.doesNotMatch(await answer.innerText(), /fixture|missing number/);
  assert.equal(await page.locator('rill-answer').count(), 0);
  await context.close();
}

// An answer that also quotes another story and a web page.
async function elsewhere(width) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 900}, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  page.setDefaultTimeout(45000);
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  await quiet(page);
  await page.evaluate(() => window.rillOpenQueue());
  await page.locator('.story-card').first().click();
  await page.locator('#reader-document p').first().waitFor();
  await quiet(page);
  const copy = () => page.locator('#reader-document').getAttribute('data-document-id');
  const opened = await copy();
  await page.locator('.reader-agent-trigger').click();
  await page.locator(composer).fill('What else');
  await page.keyboard.press('Enter');

  // The panel says what Rill is doing while the Reader waits.
  const progress = page.locator('rill-progress');
  await progress.getByText('Searching your Library for “harbor”…').waitFor();
  await page.screenshot({path: new URL(`looking-${width}.png`, output).pathname});
  const answer = page.locator('.shiny-chat-messages');
  const pills = answer.locator('rill-passage button');
  await pills.nth(1).waitFor();
  await page.waitForFunction(selector =>
    document.activeElement === document.querySelector(selector), composer);
  await quiet(page);

  // Only addresses that Rill has seen are links, however they are written.
  const links = await answer.locator('a').evaluateAll(found => found.map(a => a.href));
  assert.ok(links.includes('https://harbor.example/plan'));
  assert.deepEqual(links.filter(link => link !== 'https://harbor.example/plan'), []);
  assert.match(await answer.innerText(), /evil\.example/);

  // A web page has a link, and no button that would look for it in Rill.
  await pills.nth(1).focus();
  await page.keyboard.press('Enter');
  const web = page.getByRole('dialog', {name: 'Quoted from the web'});
  await web.getByText('The harbor plan (harbor.example)').waitFor();
  const source = web.getByRole('link', {name: 'Open page'});
  assert.equal(await source.getAttribute('href'), 'https://harbor.example/plan');
  assert.equal(await web.getByRole('button', {name: /story/i}).count(), 0);
  await audit(page);
  await page.screenshot({path: new URL(`web-${width}.png`, output).pathname});
  await page.keyboard.press('Escape');

  // The answer becomes a note, once the Reader has seen it.
  const save = page.getByRole('button', {name: 'Save as note'});
  await save.click();
  const dialog = page.locator('.modal.show');
  await dialog.getByLabel('Title').waitFor();
  assert.equal(await dialog.getByLabel('Title').inputValue(), 'Welcome to Rill');
  assert.match(await dialog.getByLabel('Note', {exact: true}).inputValue(), /^Another story says so\. \[\^1\]/);
  await quiet(page);
  await audit(page);
  await page.screenshot({path: new URL(`note-${width}.png`, output).pathname});
  await dialog.getByLabel('Title').fill(`Harbor: a note at ${width}`);
  await dialog.getByRole('button', {name: 'Save note'}).click();
  await dialog.waitFor({state: 'hidden'});
  await page.getByText(`Harbor - a note at ${width}`).waitFor();
  await page.screenshot({path: new URL(`saved-${width}.png`, output).pathname});
  await quiet(page);

  // Another story opens at the passage.
  await pills.nth(0).focus();
  await page.keyboard.press('Enter');
  await page.getByRole('dialog', {name: 'Quoted from another story'}).waitFor();
  const open = page.getByRole('button', {name: 'Open story'});
  const passage = answer.locator('rill-passage').first();
  const [cited, target] = [await passage.getAttribute('data-quote'),
    await passage.getAttribute('data-document-id')];
  assert.notEqual(target, opened);
  await audit(page);
  await page.screenshot({path: new URL(`other-${width}.png`, output).pathname});
  await open.click();
  await page.waitForFunction(id =>
    document.querySelector('#reader-document')?.dataset.documentId === id, target);
  await page.waitForFunction(() => CSS.highlights.has('rill-passage'));
  assert.equal(await page.evaluate(() => [...CSS.highlights.get('rill-passage')][0]
    .toString().replace(/\s+/g, ' ')), cited);
  await quiet(page);
  await page.screenshot({path: new URL(`opened-${width}.png`, output).pathname});
  await context.close();
}

try {
  for (const width of only || [320, 390, 900, 1440]) {
    // One Reader can have only one question at a time.
    await passages(width);
    await elsewhere(width);
    console.log(`${width}: passages passed`);
  }
  assert.deepEqual(errors, []);
} finally {
  await browser.close();
}
