import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];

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
  const history = () => activate(button('Conversation history'));
  // Closing hands focus back a moment later, which would take the next key.
  const closed = () => page.waitForFunction(() =>
    document.activeElement?.matches('.shiny-chat-history-trigger'));
  const ask = async question => {
    await composer.fill(question);
    await page.keyboard.press('Enter');
    await log.getByText(question, {exact: true}).waitFor();
  };
  const first = button(/^First question/);
  const second = button(/^Second question/);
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
    await first.waitFor();
    await activate(page.locator('.shiny-chat-history-new'));
    await log.getByText('First question?').waitFor({state: 'hidden'});
    await ask('Second question?');
    await finished();
    await history();
    await second.waitFor();
    await page.getByRole('textbox', {name: 'Search conversations'}).fill('First');
    await second.waitFor({state: 'hidden'});
    await activate(first);
    await log.getByText('First question?').waitFor();
    assert.doesNotMatch(await log.innerText(), /Second question/);
    await ask('Slowly');
    await log.getByText(/Part 1\./).waitFor();
    await history();
    assert.ok(await second.isDisabled());
    await activate(button('Close history'));
    await closed();
    await activate(page.locator('.reader-agent-new'));
    await activate(button('Return to answer'));
    await log.getByText(/Part 1\./).waitFor();
    await activate(page.locator('.reader-agent-new'));
    await button('Return to answer').waitFor();
    await history();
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
    console.log(width + ': switching, search, Stop and reopen passed');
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
