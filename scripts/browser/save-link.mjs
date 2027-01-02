// Saves links from Manage feeds and reads them, at phone and desktop widths. The
// pages come from the fixture, so nothing leaves this computer.
import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/save-link/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});

async function saveLinks(width, height, colorScheme) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height}, colorScheme, reducedMotion: 'reduce', hasTouch: touch, isMobile: touch
  });
  const page = await context.newPage();
  page.setDefaultTimeout(20000);
  const problems = [];
  page.on('pageerror', error => problems.push(error.message));
  await page.goto(url);
  await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  await page.locator('.story-row').first().waitFor({state: 'attached'});
  const shot = name => page.screenshot({path: new URL(`${name}-${width}.png`, output).pathname});
  const check = async scope => {
    await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
    const found = await page.evaluate(async scope => (await axe.run(scope,
      {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]), scope);
    assert.deepEqual(found, []);
    assert.equal(await page.evaluate(() => window.rillUiAudit().horizontalOverflow), false);
  };
  const address = page.locator('#new_link_url');
  const notice = text => page.locator('.shiny-notification').getByText(text);
  const manage = async () => {
    if (touch) await page.evaluate(() => window.rillOpenLibrary());
    await page.locator('#manage_feeds').click();
    await address.waitFor();
  };
  const save = async text => {
    await address.fill(text);
    await address.press('Enter');
  };
  const read = async title => {
    await page.keyboard.press('Escape');
    await address.waitFor({state: 'detached'});
    await page.evaluate(() => window.rillOpenQueue());
    await page.locator('.story-card', {hasText: title}).first().click();
    await page.locator('#reader_header').getByRole('heading', {level: 1}).waitFor();
  };

  // An address that can't be a page says so beside the field.
  await manage();
  await save('news');
  await page.locator('#new_link_url-feedback').getByText('Enter the address of a page').waitFor();
  assert.equal(await address.getAttribute('aria-invalid'), 'true');
  await check('.modal');
  await shot('form');

  // The link is there before its text, and its screen turns into the story.
  await save(`journal${width}.example/ledger`);
  await notice('Saved to Rill').waitFor();
  await page.waitForFunction(() => document.querySelector('#new_link_url').value === '');
  assert.equal(await address.getAttribute('aria-invalid'), null);
  await read(/ledger/);
  await page.locator('#reader-document').getByText('The ledger records').first().waitFor();
  await page.locator('#reader_header').getByText('Captured copy').first().waitFor();

  await manage();
  await save(`https://journal${width}.example/ledger?utm_source=mail`);
  await notice('Already in your Library: The harbor ledger').waitFor();

  // An open link to a story the Library has gives way to that story.
  await save('example.com/saved-before');
  await notice('Saved to Rill').waitFor();
  await page.locator('.story-card', {hasText: 'saved-before'}).waitFor({state: 'detached'});
  await save(`short${width}.example/1`);
  await read(`short${width}.example/1`);
  await page.locator('#reader_header').getByText('getting the text').waitFor();
  await page.locator('#reader-document').getByText('The ledger records').first().waitFor();
  assert.equal(await page.locator('.story-card', {hasText: `short${width}`}).count(), 0);
  await manage();

  // A page that wants a sign-in stays a link, and says so.
  await save(`members${width}.example/essay`);
  await notice('Saved to Rill').waitFor();
  await read(`members${width}.example/essay`);
  const header = page.locator('#reader_header');
  await header.getByText('It may want you to sign in.').waitFor();
  assert.equal(await header.getByRole('link', {name: 'Open original'}).getAttribute('href'), `https://members${width}.example/essay`);
  await check('#reader_header');
  await shot('no-text');

  // Trying again takes a moment, and ends in the same place.
  await header.getByRole('button', {name: 'Try again'}).click();
  await header.getByText('getting the text').waitFor();
  await shot('trying');
  await header.getByText('It may want you to sign in.').waitFor();

  // Deleting it asks first.
  await header.getByRole('button', {name: 'Delete'}).click();
  await page.getByRole('dialog').getByText('Delete this link?').waitFor();
  await page.getByRole('button', {name: 'Delete link'}).click();
  await page.locator('.story-card', {hasText: `members${width}.example`}).waitFor({state: 'detached'});

  assert.deepEqual(problems, []);
  await context.close();
}

try {
  await saveLinks(1280, 860, 'light');
  await saveLinks(390, 844, 'dark');
  await saveLinks(320, 640, 'light');
  console.log('Every step passed. Screenshots are in artifacts/save-link/.');
} finally {
  await browser.close();
}
