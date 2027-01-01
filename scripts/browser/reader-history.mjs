import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/reader-history/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run('#reader_agent_sidebar',
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
}

async function check(width) {
  const phone = width < 768;
  const page = await browser.newPage({
    viewport: {width, height: 900}, hasTouch: phone, isMobile: phone, reducedMotion: 'reduce'
  });
  page.setDefaultTimeout(12000);
  page.on('pageerror', error => errors.push(error.message));
  const button = name => page.getByRole('button', {name});
  const activate = target => phone ? target.tap() : target.press('Enter');
  const log = page.locator('#reader_chat [role=log]');
  const composer = page.locator('#reader_chat [contenteditable]');
  const list = page.getByRole('dialog', {name: 'Past conversations'});
  const history = async () => {
    await activate(button('Past conversations'));
    await list.locator('.conversation').first().waitFor();
  };
  const closed = async () => {
    await list.waitFor({state: 'hidden'});
    assert.ok(await page.evaluate(() => document.activeElement.matches('.reader-agent-history')));
  };
  const ask = async question => {
    await composer.fill(question);
    await page.keyboard.press('Enter');
    await log.getByText(question, {exact: true}).waitFor();
  };
  const conversation = name => list.locator('.conversation', {hasText: name});
  const first = conversation('First question').locator('.conversation-open');
  const second = conversation('Second question').locator('.conversation-open');
  // The mouse finds these by pointing at the row.
  const act = async (row, name) => {
    if (!phone) await row.hover();
    await row.getByRole('button', {name, exact: true}).click();
  };
  const startOver = async old => {
    await activate(button('New conversation'));
    await log.getByText(old).waitFor({state: 'hidden'});
  };
  const finished = async () => {
    await log.locator('rill-passage button').waitFor();
    await page.waitForFunction(() => document.activeElement?.matches('#reader_chat [contenteditable]'));
  };
  try {
    await page.goto(url);
    await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
    await page.evaluate(() => window.rillOpenQueue());
    await page.locator('.story-card').first().click();
    await page.locator('#reader-document p').first().waitFor();
    await page.evaluate(() => window.rillOpenAskRill());
    await ask('First question?');
    await finished();
    await history();
    assert.equal(await page.locator('#reader_chat').isVisible(), false);
    assert.equal(await first.getAttribute('aria-current'), 'true');
    assert.equal(await list.getByRole('searchbox').isVisible(), false);
    await page.screenshot({path: new URL(`one-${width}.png`, output).pathname});
    await page.keyboard.press('Escape');
    await closed();

    // Starting over leaves the list, too.
    await history();
    await startOver('First question?');
    assert.ok(await list.isHidden());
    await ask('Second question?');
    await finished();
    await history();
    await activate(first);
    await closed();
    await log.getByText('First question?').waitFor();
    assert.doesNotMatch(await log.innerText(), /Second question/);

    // An answer on its way carries on behind another conversation.
    await ask('Slowly');
    await log.getByText(/Part 1\./).waitFor();
    await startOver('Slowly');
    await activate(button('Return to answer'));
    await log.getByText(/Part 1\./).waitFor();
    await history();
    await act(conversation('Second question'), 'Delete');
    await conversation('Second question').getByRole('button', {name: 'Delete', exact: true}).click();
    await page.getByText(/still answering a question about this story/).waitFor();
    await activate(second);
    await closed();
    await log.getByText('Second question?').waitFor();
    const stop = page.locator('#stop_other_answer');
    await activate(stop);
    await stop.waitFor({state: 'hidden'});
    assert.doesNotMatch(await log.innerText(), /First question|Slowly|Part 1\./);
    assert.equal(await log.locator('rill-passage button').count(), 1);
    await history();
    await activate(first);
    await log.locator('rill-outcome').getByRole('button', {name: 'Ask again'}).waitFor();
    assert.doesNotMatch(await log.innerText(), /Second question|Part 1\./);
    assert.equal(await log.locator('rill-passage button').count(), 1);

    // A longer list can be searched, and the search outlasts a change.
    let last = 'First question?';
    for (const name of ['Third', 'Fourth', 'Fifth', 'Sixth', 'Seventh']) {
      await startOver(last);
      await ask(last = `${name} question?`);
      await finished();
    }
    await history();
    await list.locator('.conversation').nth(6).waitFor();
    await page.screenshot({path: new URL(`seven-${width}.png`, output).pathname});
    await list.getByRole('searchbox').fill('s');
    await page.waitForFunction(() => document.querySelectorAll('.conversation:not([hidden])').length === 7);
    await list.getByRole('searchbox').fill('fi');
    await conversation('Third question').waitFor({state: 'hidden'});
    await act(conversation('First question'), 'Rename');
    const name = list.getByRole('textbox', {name: 'New name'});
    assert.equal(await name.inputValue(), 'First question?');
    await name.fill('Never mind');
    await page.keyboard.press('Escape');
    await name.waitFor({state: 'detached'});
    await first.waitFor();
    await act(conversation('First question'), 'Rename');
    await name.fill('The first one');
    await page.screenshot({path: new URL(`rename-${width}.png`, output).pathname});
    await page.keyboard.press('Enter');
    await conversation('The first one').waitFor();
    assert.ok(await conversation('Third question').isHidden());
    await act(conversation('The first one'), 'Delete');
    await page.screenshot({path: new URL(`delete-${width}.png`, output).pathname});
    await audit(page);
    await conversation('The first one').getByRole('button', {name: 'Keep'}).click();
    await act(conversation('The first one'), 'Delete');
    await conversation('The first one').getByRole('button', {name: 'Delete', exact: true}).click();
    await conversation('The first one').waitFor({state: 'detached'});

    // Deleting the one on screen leaves the latest of the others.
    await list.getByRole('searchbox').fill('');
    await act(conversation('Seventh question'), 'Delete');
    await conversation('Seventh question').getByRole('button', {name: 'Delete', exact: true}).click();
    await conversation('Seventh question').waitFor({state: 'detached'});
    assert.equal(await conversation('Sixth question').locator('[aria-current]').count(), 1);
    await page.keyboard.press('Escape');
    await closed();
    await log.getByText('Sixth question?').waitFor();
    console.log(width + ': switching, Stop, search, rename and delete passed');
  } catch (e) {
    console.error((await page.locator('#reader_agent_sidebar').ariaSnapshot()).slice(-1700));
    throw e;
  } finally {
    await page.close();
  }
}

try {
  for (const width of (process.env.WIDTHS || '320,390,900,1440').split(',').map(Number)) await check(width);
  assert.deepEqual(errors, []);
} finally {
  await browser.close();
}
