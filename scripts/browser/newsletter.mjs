import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {createRequire} from 'node:module';
import path from 'node:path';
import {chromium} from 'playwright';

const require = createRequire(import.meta.url);
const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3898';
assert.ok(['localhost', '127.0.0.1'].includes(new URL(url).hostname));
const output = path.resolve(process.env.RILL_BROWSER_OUTPUT || '../../artifacts/newsletter');
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});

async function open(state, width) {
  const page = await browser.newPage({
    viewport: {width, height: width < 768 ? 844 : 900}, reducedMotion: 'reduce'
  });
  page.setDefaultTimeout(15000);
  page.problems = [];
  page.on('pageerror', error => page.problems.push(error.message));
  await page.goto(`${url}?newsletter=${state}`);
  await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  return page;
}

async function audit(page, name) {
  for (const colorScheme of ['light', 'dark']) {
    await page.emulateMedia({colorScheme, reducedMotion: 'reduce'});
    await page.waitForFunction(theme => document.documentElement.dataset.bsTheme === theme, colorScheme);
    await page.evaluate(() => Promise.all(document.getAnimations().map(({finished}) => finished.catch(() => {}))));
    await page.screenshot({path: path.join(output, `${name}-${colorScheme}.png`)});
    if (colorScheme === 'light') await page.addScriptTag({path: require.resolve('axe-core/axe.min.js')});
    const violations = await page.evaluate(async () => (await axe.run(document, {
      runOnly: {type: 'tag', values: ['wcag2a', 'wcag2aa', 'wcag21aa']}
    })).violations.map(({id, nodes}) => ({id, targets: nodes.map(node => node.target)})));
    assert.deepEqual(violations, [], `${name} ${colorScheme}`);
  }
  await page.emulateMedia({colorScheme: 'light', reducedMotion: 'reduce'});
  assert.equal(await page.evaluate(() => window.rillUiAudit().horizontalOverflow), false, name);
}

// One tap or key press saves a choice, and another takes it back.
async function rate(page, phone) {
  const rating = page.locator('.newsletter-issue .pick-rating');
  const choice = name => rating.getByRole('button', {name});
  const pressed = async name => await choice(name).getAttribute('aria-pressed');
  const press = async (button, key) => {
    if (phone) return button.click();
    await button.focus();
    await page.keyboard.press(key);
  };
  const effect = () => rating.getByRole('status').innerText();
  await rating.scrollIntoViewIfNeeded();
  assert.equal(await rating.getByText('Saved privately.').isVisible(), false);
  const before = await effect();

  await press(choice('More like this'), 'Enter');
  assert.equal(await pressed('More like this'), 'true');
  assert.match(await effect(), /^Saved privately\. /);
  const more = await effect();
  await press(choice('Less like this'), 'Space');
  assert.equal(await pressed('More like this'), 'false');
  assert.equal(await pressed('Less like this'), 'true');
  assert.match(await effect(), /^Saved privately\. /);
  for (const button of await rating.getByRole('button').all()) {
    const {width, height} = await button.boundingBox();
    assert.ok(Math.min(width, height) >= 24, `Too small to tap: ${width} by ${height}.`);
  }

  await press(choice('Undo'), 'Enter');
  assert.equal(await effect(), before);
  assert.equal(await choice('More like this').evaluate(node => node === document.activeElement), true);
  await press(choice('More like this'), 'Enter');
  assert.equal(await effect(), more);
}

async function check(width) {
  const phone = width < 768;
  const invited = await open('offer', width);
  await invited.evaluate(() => window.rillShowNewsletter());
  await invited.getByRole('button', {name: /^Turn on with/}).waitFor();
  await audit(invited, `${width}-offer`);
  assert.deepEqual(invited.problems, []);
  await invited.close();

  const page = await open('issues', width);
  const go = name => page.getByRole('button', {name}).filter({visible: true}).first().click();
  const badge = page.locator('.newsletter-badge');
  const issue = page.locator('#rill-newsletter');
  const scroll = () => page.evaluate(() => document.querySelector('.reader-scroll').scrollTop);
  await badge.first().waitFor({state: 'attached'});
  if (phone) {
    // The issue arrives while the queue covers it, so it's still new.
    await page.evaluate(() => {
      window.rillShowNewsletter();
      window.rillOpenQueue();
    });
    await issue.waitFor({state: 'attached'});
    await page.waitForFunction(() => window.rillUiAudit().appBusy === 'false');
    await page.waitForTimeout(500);
    assert.equal(await issue.isVisible(), false);
    assert.ok(await badge.count(), 'An issue behind the queue is still new.');
  }
  await go(/^Newsletter/);
  await issue.waitFor();
  await page.waitForFunction(() => !document.querySelector('.newsletter-badge'));
  await audit(page, `${width}-issue`);
  await rate(page, phone);
  await audit(page, `${width}-rated`);

  // Back from a story, the issue is where the Reader left it.
  const link = page.locator('.newsletter-body a').nth(3);
  await link.scrollIntoViewIfNeeded();
  const place = await scroll();
  await link.click();
  const story = page.locator('#reader-document');
  await story.waitFor();
  assert.equal(await story.getAttribute('data-selection-surface'), 'newsletter');
  if (phone) await page.goBack();
  else await page.keyboard.press('Escape');
  await issue.waitFor();
  await page.waitForFunction(() => document.activeElement.matches('.newsletter-body a'));
  assert.equal(await link.evaluate(node => node === document.activeElement), true);
  assert.ok(Math.abs(await scroll() - place) < 3, `Left at ${place}, back at ${await scroll()}.`);

  await page.getByRole('button', {name: /The week before/}).click();
  await page.locator('#rill-newsletter[data-issue-id="older-issue"]').waitFor();
  await page.waitForFunction(() => document.querySelector('.reader-scroll').scrollTop === 0);
  await page.locator('.pick-rating[data-rating=""]').waitFor();
  const changed = page.locator('.newsletter-body a').first();
  const used = await changed.getAttribute('data-document-id');
  await changed.click();
  await page.locator(`#reader-document[data-document-id="${used}"]`).waitFor();
  assert.equal(await story.getByText('Corrected on Monday.').count(), 0);
  await audit(page, `${width}-older-copy`);
  await page.getByRole('button', {name: 'Read the current copy'}).click();
  await story.getByText('Corrected on Monday.').waitFor();
  await page.getByText('The copy the newsletter used').waitFor({state: 'detached'});
  await page.waitForFunction(() => document.activeElement !== document.body);
  await page.locator('.path-return').click();
  await page.locator('#rill-newsletter[data-issue-id="older-issue"]').waitFor();

  // The choice is still there when the Reader comes back to the issue.
  await page.locator('.newsletter-archive button').first().click();
  await page.locator('#rill-newsletter:not([data-issue-id="older-issue"])').waitFor();
  await page.locator('.pick-rating[data-rating="helpful"]').waitFor();

  await go(/^Orientation/);
  await issue.waitFor({state: 'detached'});
  await page.locator('#rill-orientation').waitFor();
  assert.deepEqual(page.problems, []);
  await page.close();
  console.log(`${width}: ok`);
}

try {
  await Promise.all([320, 390, 1440].map(check));
} finally {
  await browser.close();
}
