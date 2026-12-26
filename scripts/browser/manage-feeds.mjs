import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});

async function manage(width, doubled) {
  const page = await browser.newPage({
    viewport: {width, height: 900}, reducedMotion: 'reduce'
  });
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  page.setDefaultTimeout(15000);
  await page.goto(url + '?stress=management');
  await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  if (doubled) await page.evaluate(() => document.documentElement.style.fontSize = '200%');
  await page.locator('[data-rill-skip="navigation_sidebar"]').press('Enter');
  await page.waitForFunction(() => document.activeElement.matches('.library-heading'));
  const links = page.locator('.feed-list .feed-link-title');
  assert.equal(await links.getByText('Zinnia field notes').count(), 2);
  await page.locator('#manage_feeds').press('Enter');
  await page.waitForFunction(() => document.querySelector('.modal.show')?.contains(document.activeElement));

  const picker = page.locator('#managed_feed-selectized');
  const options = page.locator('.rename-feed-tools .selectize-dropdown .option:visible');
  for (let i = 0; i < 20; i++) {
    if (await picker.evaluate(el => el === document.activeElement)) break;
    await page.keyboard.press('Tab');
  }
  assert.equal(await picker.evaluate(el => el === document.activeElement), true);
  if (await picker.getAttribute('aria-expanded') !== 'true') await page.keyboard.press('ArrowDown');
  await options.first().waitFor();
  const labels = await options.allTextContents();
  assert.equal(labels.length, 116);
  assert.equal(labels.filter(label => label.includes('Zinnia')).length, 1);
  assert.ok(labels.slice(0, 2).every(label => label.startsWith('Needs attention')));
  assert.match(labels[0], /116 · Ungrouped/);
  assert.match(labels[1], /Zinnia field notes · About Rill, Community/);
  assert.match(labels.at(-1), /Unsubscribed .*114/);
  assert.ok(await options.first().evaluate(el => {
    const body = el.closest('.modal-body');
    const bounds = body.getBoundingClientRect();
    const box = el.getBoundingClientRect();
    return box.top >= bounds.top && box.top < bounds.bottom &&
      body.scrollWidth <= body.clientWidth && el.scrollWidth <= el.clientWidth;
  }), 'The list and long names fit inside the dialog');

  await page.keyboard.type('no such feed');
  await page.locator('#feed-matches').getByText('No matching feeds.').waitFor();
  assert.equal(await page.locator('#managed_feed').inputValue(), '');
  const address = page.locator('#new_feed_url');
  await address.fill('refresh.example.com');
  await address.press('Enter');
  await page.locator('#cancel_feed_search').waitFor();
  await picker.fill('needs attention');
  await page.waitForFunction(() => Object.keys(
    document.getElementById('managed_feed').selectize.options
  ).length === 117);
  await page.waitForFunction(() => document.activeElement.id === 'managed_feed-selectized');
  assert.equal(await picker.inputValue(), 'needs attention');
  await options.first().waitFor();
  assert.equal(await options.count(), 2);
  await picker.fill('unsubscribed');
  await options.first().waitFor();
  assert.equal(await options.count(), 1);
  await page.keyboard.press('Enter');
  await page.locator('#restore_feed').waitFor();
  await picker.focus();
  await picker.fill('community');
  await options.first().waitFor();
  assert.equal(await options.count(), 1);
  await page.keyboard.press('Enter');
  await page.getByText(/The last check failed/).waitFor();
  const name = page.locator('#feed_title');
  assert.equal(await name.inputValue(), 'Zinnia field notes');

  // A background addition refreshes the choices while the Reader is editing.
  await address.fill('another.example.com');
  await address.press('Enter');
  await page.locator('#cancel_feed_search').waitFor();
  await name.fill('Draft name');
  await page.waitForFunction(() => Object.keys(
    document.getElementById('managed_feed').selectize.options
  ).length === 118);
  assert.equal(await name.inputValue(), 'Draft name');
  assert.equal(await page.locator('#managed_feed').inputValue(), 'audit-feed-115');
  assert.equal(await name.evaluate(el => el === document.activeElement), true);
  await page.keyboard.press('Escape');
  await page.waitForFunction(() => document.activeElement.id === 'manage_feeds');
  assert.deepEqual(errors, []);
  await page.close();
  console.log(`Manage feeds passed at ${width}px, text ${doubled ? '200%' : '100%'}`);
}

try {
  for (const width of [320, 390, 1440]) await manage(width, false);
  await manage(320, true);
} finally {
  await browser.close();
}
