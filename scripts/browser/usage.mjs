import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});

try {
  for (const phone of [false, true]) {
    const page = await browser.newPage({
      viewport: {width: phone ? 390 : 1400, height: 880},
      hasTouch: phone
    });
    await page.addInitScript(hidden => {
      window.opens = [];
      window.visibility = state => {
        Object.defineProperty(document, 'visibilityState', {configurable: true, value: state});
        document.dispatchEvent(new Event('visibilitychange'));
      };
      if (hidden) window.visibility('hidden');
      document.addEventListener('DOMContentLoaded', () => {
        // Observe the input locally. The bundled demo never exports anything.
        document.getElementById('rill-app').dataset.usage = 'on';
        window.jQuery(document).on('shiny:inputchanged', event => {
          if (event.name !== 'app_opened') return;
          event.preventDefault();
          window.opens.push(event.value);
        });
      });
    }, phone);
    await page.goto(url);
    const pick = page.locator('#rill-orientation .orientation-step.is-next');
    await pick.waitFor();
    await page.waitForFunction(() => window.rillUiAudit().appBusy === 'false');
    if (!phone) await page.waitForFunction(() => window.opens.length === 1);
    assert.equal(await page.evaluate(() => window.opens.length), phone ? 0 : 1);
    const opens = await page.evaluate(() => {
      visibility('visible');
      visibility('visible');
      visibility('hidden');
      visibility('visible');
      visibility('hidden');
      const now = Date.now;
      Date.now = () => now() + 300000;
      visibility('visible');
      Date.now = now;
      delete document.getElementById('rill-app').dataset.usage;
      visibility('hidden');
      visibility('visible');
      return window.opens;
    });
    assert.equal(opens.length, 3);
    assert.equal(opens[0].device, phone ? 'phone' : 'computer');
    assert.equal(opens[0].pick, await pick.getAttribute('data-card-id'));
    assert.match(opens[0].visit, /^[0-9a-f]{8}$/);
    assert.equal(opens[0].visit, opens[1].visit);
    assert.notEqual(opens[1].visit, opens[2].visit);
    assert.equal(new Set(opens.map(open => open.id)).size, 3);
    await page.close();
  }
  console.log('Foreground opens, visible picks and visit rotation passed.');
} finally {
  await browser.close();
}
