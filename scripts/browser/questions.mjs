import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/questions/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];

const quiet = page => page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false'
  && !document.documentElement.classList.contains('shiny-busy'));
const composer = '#reader_chat [contenteditable]';
const inComposer = page => page.waitForFunction(
  selector => document.activeElement?.matches(selector), composer);

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run(document,
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
}

for (const width of [390, 1440]) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 900}, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  page.setDefaultTimeout(45000);
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(`${url}?questions=ask`);
  await quiet(page);
  await page.evaluate(() => window.rillOpenQueue());
  await page.locator('.story-card').first().click();
  await page.locator('#reader-document p').first().waitFor();
  await quiet(page);
  await page.evaluate(() => window.rillOpenAskRill());
  await page.locator(composer).waitFor();
  await page.locator(composer).focus();

  // "Not now" keeps the question and sends nothing.
  const dialog = page.getByRole('dialog', {name: /^Send questions to/});
  await page.keyboard.type('What changed?');
  await page.keyboard.press('Enter');
  await dialog.waitFor();
  await page.waitForFunction(() => document.querySelector('.modal.show')?.contains(document.activeElement));
  await audit(page);
  await page.screenshot({path: new URL(`dialog-${width}.png`, output).pathname});
  await page.keyboard.press('Escape');
  await dialog.waitFor({state: 'hidden'});
  await inComposer(page);
  assert.equal((await page.locator(composer).innerText()).trim(), 'What changed?');
  assert.equal(await page.locator('#reader_chat .shiny-chat-message').count(), 0);

  // The question the Reader ends up with is the one that is sent.
  await page.keyboard.press('End');
  await page.keyboard.type(' [And why](https://example.com/why)?');
  await page.keyboard.press('Enter');
  await dialog.waitFor();
  await page.waitForFunction(() => document.querySelector('.modal.show')?.contains(document.activeElement));
  const agree = dialog.getByRole('button', {name: /^Send questions to/});
  await agree.focus();
  await page.keyboard.press('Enter');
  await dialog.waitFor({state: 'hidden'});
  await page.getByText('This answer is a fixture.').waitFor();
  await page.getByText('What changed? And why?').waitFor();
  assert.equal((await page.locator(composer).innerText()).trim(), '');
  await quiet(page);
  await page.waitForFunction(() => !document.activeElement || document.activeElement === document.body
    || document.activeElement.closest('#reader_agent_sidebar'));

  // The pencil puts the question back as it was written.
  if (!touch) await page.locator('.shiny-chat-user-message').hover();
  await page.getByRole('button', {name: 'Change this question'}).click();
  await page.waitForFunction(([selector, text]) =>
    document.querySelector(selector).innerText.trim() === text,
  [composer, 'What changed? [And why](https://example.com/why)?']);
  await page.keyboard.press('ControlOrMeta+A');
  await page.keyboard.press('Backspace');

  // Settings turns questions off, and the panel says so.
  if (touch) {
    await page.evaluate(() => window.rillOpenLibrary());
    await page.waitForFunction(() => document.activeElement.matches('.library-heading'));
  } else await page.evaluate(() => window.rillCloseAskRill());
  await page.getByRole('button', {name: 'Settings', exact: true}).press('Enter');
  const setting = page.locator('.data-destination-settings[data-purpose="questions"]');
  await setting.locator('summary').press('Enter');
  await page.screenshot({path: new URL(`settings-${width}.png`, output).pathname});
  await setting.getByRole('button', {name: 'Turn off questions'}).press('Enter');
  await setting.getByText('Questions off').waitFor();
  const onSwitch = () => page.waitForFunction(() => document.activeElement?.matches('[data-purpose="questions"] summary'));
  await onSwitch();
  await audit(page);

  // Turning them on asks again, and closing the dialog returns to the switch.
  await page.keyboard.press('Enter');
  await setting.getByRole('button', {name: 'Turn on questions'}).press('Enter');
  await dialog.waitFor();
  await page.waitForFunction(() => document.querySelector('.modal.show')?.contains(document.activeElement));
  await page.keyboard.press('Escape');
  await dialog.waitFor({state: 'hidden'});
  await page.waitForFunction(() => document.activeElement?.matches('[data-purpose="questions"] summary, .settings-trigger'));
  await page.keyboard.press('Escape');
  if (touch) {
    await page.evaluate(() => window.rillOpenQueue());
    await page.locator('.story-card').first().click();
    await page.locator('#reader-document p').first().waitFor();
    await quiet(page);
  }
  await page.evaluate(() => window.rillOpenAskRill());
  await page.getByText('Questions are off. Ask one to turn them back on.').waitFor();
  await page.screenshot({path: new URL(`off-${width}.png`, output).pathname});
  await context.close();
  console.log(`${width}: questions passed`);
}

assert.deepEqual(errors, []);
await browser.close();
