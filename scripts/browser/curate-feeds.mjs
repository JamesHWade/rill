import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3899';
assert.ok(['localhost', '127.0.0.1'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});
const output = new URL('../../artifacts/curate-feeds/', import.meta.url);
await fs.mkdir(output, {recursive: true});

try {
  for (const [width, doubled] of [[1440, false], [390, false], [320, true]]) {
    const page = await browser.newPage({viewport: {width, height: 900}, reducedMotion: 'reduce'});
    page.setDefaultTimeout(15000);
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    await page.goto(`${url}?curation=fixture`);
    await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
    if (doubled) await page.evaluate(() => { document.documentElement.style.fontSize = '200%'; });
    await page.locator('[data-rill-skip="navigation_sidebar"]').press('Enter');
    await page.waitForFunction(() => document.activeElement.matches('.library-heading'));
    await page.locator('#manage_feeds').press('Enter');

    // The list is there when the dialog opens, with a reason for each feed.
    const review = page.locator('.feed-review');
    await review.waitFor();
    const rows = review.locator('li');
    assert.deepEqual(await rows.locator('strong').allTextContents(), [
      'Every Gadget Daily', 'The Slow Kitchen', 'Old Maps Weekly', 'Harbor Lights'
    ]);
    const text = await rows.allInnerTexts();
    assert.match(text[0], /31 new stories in the last three months, none opened/);
    assert.match(text[1], /You last opened one in/);
    assert.match(text[2], /gone for good/);
    assert.match(text[3], /Nothing new since/);
    assert.equal(await page.locator('.modal-body').evaluate(body => body.scrollWidth <= body.clientWidth), true);
    await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
    const audit = await page.evaluate(() => axe.run('.feed-review', {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']}));
    assert.deepEqual(audit.violations.map(({id}) => id), []);
    await page.screenshot({path: new URL(`${width}-review.png`, output).pathname});

    // Each choice is taken back where it was made, without losing the place.
    const focused = name => page.waitForFunction(name =>
      document.activeElement.innerText.replace(/\s+/g, ' ').trim() === name, name);
    await rows.nth(0).getByRole('button', {name: /^Archive/}).press('Enter');
    await rows.nth(0).getByText('Archived.').waitFor();
    await focused('Undo Every Gadget Daily');
    await rows.nth(1).getByRole('button', {name: /^Keep/}).press('Enter');
    await rows.nth(1).getByText(/six months/).waitFor();
    await focused('Undo The Slow Kitchen');
    await page.keyboard.press('Enter');
    await rows.nth(1).getByRole('button', {name: /^Archive/}).waitFor();
    await focused('Archive The Slow Kitchen');
    await review.getByRole('button', {name: 'Archive all 3', exact: true}).press('Enter');
    await page.waitForFunction(() => document.querySelectorAll('.feed-review li.is-settled').length === 4);
    await page.screenshot({path: new URL(`${width}-settled.png`, output).pathname});

    // Archived feeds leave the Library, apart from what was opened.
    await page.keyboard.press('Escape');
    await page.locator('.modal').waitFor({state: 'hidden'});
    await page.waitForFunction(() => document.querySelectorAll('#feed_nav .feed-folder .feed-link').length > 0);
    const nav = await page.locator('#feed_nav').innerHTML();
    assert.doesNotMatch(nav, /Every Gadget Daily|Harbor Lights/);
    assert.match(nav, /Tidewater Notebook/);
    assert.deepEqual(errors, []);
    await page.close();
    console.log(`Curating feeds passed at ${width}px${doubled ? ', text 200%' : ''}`);
  }
} finally {
  await browser.close();
}
