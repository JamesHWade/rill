import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3898';
assert.ok(['localhost', '127.0.0.1'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});
try {
  for (const reducedMotion of ['no-preference', 'reduce']) {
    const moves = reducedMotion === 'no-preference';
    const page = await browser.newPage({viewport: {width: 1440, height: 1000}, reducedMotion});
    page.setDefaultTimeout(15000);
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    await page.goto(url);
    await page.locator('.stream.is-drawn').waitFor();
    const otter = page.locator('.stream-otter');
    const beside = async pick => {
      const [river, card] = [await otter.boundingBox(), await pick.boundingBox()];
      return Math.abs(river.y + river.height / 2 - card.y) < 90;
    };

    // Everything that moves by itself stops within five seconds.
    assert.equal(await page.locator('.stream.is-arriving').count(), moves ? 1 : 0);
    await page.waitForFunction(() => !document.getAnimations()
      .some(animation => animation.playState === 'running'), null, {timeout: 6000});
    assert.ok(await beside(page.locator('.is-next')));

    await otter.click({force: true});
    assert.equal(await page.locator('.stream-otter.is-rolling').count(), moves ? 1 : 0);
    await page.waitForFunction(() => !document.querySelector('.is-rolling'));

    // The stone goes, and focus and text don't wait for it.
    const passed = page.locator('.orientation-step').first();
    await passed.getByRole('button', {name: /^Not for me/}).click();
    await page.waitForFunction(() => document.activeElement.classList.contains('orientation-restore'));
    assert.equal(await page.locator('.stone.is-skipping').count(), moves ? 1 : 0);
    await page.waitForFunction(() => !document.querySelector('.is-skipping, .ring'));
    assert.ok(await beside(page.locator('.is-next')));
    assert.match(await page.locator('.is-next').getAttribute('data-state'), /open/);

    // The title lands where the story puts it.
    const next = page.locator('.is-next .orientation-read');
    const title = (await next.innerText()).trim();
    await next.click();
    await page.locator('#reader-document').waitFor();
    assert.equal(await page.locator('.reader-scroll.is-opening').count(), moves ? 1 : 0);
    await page.waitForFunction(() => !document.querySelector('.is-opening'));
    const heading = page.locator('.article-header h1');
    assert.equal((await heading.innerText()).trim(), title);
    assert.equal(await heading.evaluate(node => getComputedStyle(node).transform), 'none');
    assert.equal(await page.locator('#reader-document').evaluate(node => getComputedStyle(node).opacity), '1');

    assert.deepEqual(errors, []);
    await page.close();
    console.log(`${reducedMotion}: ok`);
  }
} finally {
  await browser.close();
}
