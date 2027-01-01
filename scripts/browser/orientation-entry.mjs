import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3894';
assert.ok(['localhost', '127.0.0.1'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});
const output = new URL('../../artifacts/orientation-entry/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const results = [];
let page;
try {
  for (const width of [1440, 390]) {
    page = await browser.newPage({viewport: {width, height: 900}, reducedMotion: 'reduce'});
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    page.setDefaultTimeout(15000);
    let holdDestinations = false;
    let replies = [];
    await page.routeWebSocket('**/*', socket => {
      const server = socket.connectToServer();
      server.onMessage(message => {
        let packet;
        try { packet = JSON.parse(message.toString()); } catch { socket.send(message); return; }
        const reply = packet.custom?.['rill-reader-destination'];
        if (!holdDestinations || !reply) { socket.send(message); return; }
        replies.push({reply, release(ok) {
          reply.ok = ok;
          socket.send(JSON.stringify(packet));
        }});
      });
    });
    async function repeatedDestination(inputName, button) {
      replies = [];
      holdDestinations = true;
      await page.evaluate(inputName => {
        const original = window.Shiny.setInputValue;
        window.destinationRequests = [];
        window.Shiny.setInputValue = function (name, value, options) {
          if (name === inputName) window.destinationRequests.push({name, value, options});
          else return original.call(this, name, value, options);
        };
        window.releaseDestinationRequest = index => {
          window.Shiny.setInputValue = original;
          const request = window.destinationRequests[index];
          original.call(window.Shiny, request.name, request.value, request.options);
        };
      }, inputName);
      await button.click();
      await button.click();
      const requests = await page.evaluate(() => window.destinationRequests);
      assert.equal(requests.length, 2);
      assert.equal(typeof requests[0].value.request_id, 'string');
      assert.notEqual(requests[0].value.request_id, requests[1].value.request_id);
      for (let index = 0; index < 2; index++) {
        await page.evaluate(index => window.releaseDestinationRequest(index), index);
        const deadline = Date.now() + 15000;
        while (replies.length <= index && Date.now() < deadline) {
          await new Promise(resolve => setTimeout(resolve, 25));
        }
        assert.equal(replies.length, index + 1);
        assert.equal(replies[index].reply.request_id, requests[index].value.request_id);
        replies[index].release(index === 1);
      }
      holdDestinations = false;
    }
    async function audit() {
      // Panes fade and slide for a moment after a resize or a button.
      await page.waitForFunction(() => !document.querySelector('.bslib-sidebar-layout.transitioning')
        && document.getAnimations().every(animation => animation.playState !== 'running'
          || !Number.isFinite(animation.effect.getComputedTiming().endTime)));
      await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
      const result = await page.evaluate(() => axe.run(document, {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']}));
      assert.deepEqual(result.violations.map(v => ({id: v.id, impact: v.impact})), []);
      assert.equal(await page.evaluate(() => document.documentElement.scrollWidth > innerWidth), false);
    }
    // Orientation has one place: the Library, or the tab bar on a phone.
    const orientationLink = width < 768
      ? page.locator('[data-rill-nav="orientation"]')
      : page.locator('.library-views').getByRole('button', {name: 'Orientation', exact: true});
    async function leaveArticle() {
      if (width < 768) await page.locator('.queue-return').click();
    }
    // Orientation has the whole width until the Reader asks for the queue, which
    // stays beside a story opened from it.
    async function openQueue() {
      await page.locator('.story-pane').waitFor({state: 'hidden'});
      await page.locator('.orientation-browse').click();
      await page.locator('.story-pane').waitFor();
      await page.waitForTimeout(300);
    }
    await page.goto(`${url}?feedback=fixture&resume=1`);
    await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
    assert.equal(await page.locator('#reader-document').count(), 0,
      'A fresh visit does not reopen the article from an old completed answer');
    await page.locator('#rill-orientation').waitFor();
    await openQueue();
    await orientationLink.waitFor();
    if (width < 768) assert.ok((await orientationLink.boundingBox()).height >= 44);
    // Safari wraps the names of the views unless each has the whole row.
    assert.deepEqual(await page.locator('.library-views .nav-choice').evaluateAll(names => names
      .filter(name => {
        const row = name.closest('label');
        const space = getComputedStyle(row);
        return row.clientWidth - parseFloat(space.paddingLeft) - parseFloat(space.paddingRight) -
          name.getBoundingClientRect().width > 1;
      })
      .map(name => name.textContent.trim())), []);
    await audit();
    await page.screenshot({path: new URL(`${width}-queue.png`, output).pathname});
    await orientationLink.click();
    await page.locator('#rill-orientation').waitFor();
    await openQueue();
    await page.locator('.story-card').first().click();
    await page.locator('#reader-document').waitFor();
    await audit();
    await page.screenshot({path: new URL(`${width}-article.png`, output).pathname});
    await leaveArticle();
    await orientationLink.click();
    await page.locator('#rill-orientation').waitFor();
    assert.equal(await page.locator('#reader-document').count(), 0);
    await openQueue();
    await page.locator('.story-card').first().click();
    await page.locator('#reader-document').waitFor();
    await page.evaluate(() => {
      const original = window.Shiny.setInputValue;
      window.Shiny.setInputValue = function (name, ...args) {
        if (name === 'show_orientation') {
          window.releaseOrientation = () => original.call(this, name, ...args);
          window.Shiny.setInputValue = original;
        } else return original.call(this, name, ...args);
      };
    });
    await leaveArticle();
    await orientationLink.click();
    if (width < 768) await page.evaluate(() => window.rillOpenQueue());
    else await page.getByRole('radio', {name: 'All stories', exact: true}).check();
    await page.evaluate(() => window.releaseOrientation());
    await page.locator('#reader-document').waitFor({state: 'detached'});
    await page.evaluate(() => new Promise(resolve => requestAnimationFrame(() => requestAnimationFrame(resolve))));
    assert.equal(await page.locator('.story-pane').isVisible(), true, 'Returning to the queue wins over a late Orientation response');
    assert.equal(await page.locator('.reader-pane').isVisible(), width >= 768);
    if (width < 768) await page.locator('[data-rill-nav="library"]').click();
    await page.getByRole('button', {name: 'Reopen last answer', exact: true}).click();
    await page.locator('#reader-document').waitFor();
    await page.getByRole('button', {name: 'Close Ask Rill', exact: true}).waitFor();
    await page.locator('.reader-agent-sidebar').getByRole('heading', {name: 'Source boundary', exact: true}).waitFor();
    await page.getByRole('button', {name: 'Close Ask Rill', exact: true}).click();
    await leaveArticle();
    await orientationLink.click();
    await page.locator('#rill-orientation').waitFor();
    await page.reload();
    await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
    assert.equal(await page.locator('#reader-document').count(), 0, 'Reload keeps the old answer opt-in');
    if (width < 768) {
      await page.evaluate(() => { window.rillBrowseQueue(); window.rillOpenLibrary(); });
      await page.locator('.app-shell.orientation-queue-visible').waitFor();
      assert.equal(await page.locator('.app-shell').getAttribute('data-compact-surface'), 'library',
        'The Library stays open when the queue is ready later');
      await orientationLink.click();
      await page.locator('#rill-orientation').waitFor();
    }
    await openQueue();
    await page.locator('.story-card').first().click();
    await page.locator('#reader-document').waitFor();
    await page.evaluate(() => window.rillOpenQueue());
    await repeatedDestination('show_orientation', orientationLink);
    await page.waitForFunction(() => {
      const orientation = document.getElementById('rill-orientation');
      return orientation?.getClientRects().length > 0;
    });
    await page.evaluate(() => window.rillOpenLibrary());
    await repeatedDestination('reopen_last_answer', page.getByRole('button', {name: 'Reopen last answer', exact: true}));
    await page.getByRole('button', {name: 'Close Ask Rill', exact: true}).waitFor();
    assert.equal(await page.locator('.reader-pane').isVisible(), true,
      'An old failure does not suppress the newer answer transition');
    await audit();
    for (const newer of ['failed', 'cancelled', 'orientation']) {
      await page.goto(`${url}?feedback=fixture&resume=${newer}`);
      await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
      await page.evaluate(() => window.rillOpenLibrary());
      await page.getByRole('button', {name: 'Reopen last answer', exact: true}).click();
      await page.getByRole('button', {name: 'Close Ask Rill', exact: true}).waitFor();
      await page.getByText('Interpretation: keep source material separate from generated explanation.', {exact: false}).waitFor();
      assert.equal(await page.locator('.reader-pane').isVisible(), true,
        `The earlier completed answer opens after a newer ${newer} run`);
    }
    assert.deepEqual(errors, []);
    results.push({width, noAutomaticArticle: true, orientationLink: true, lastAnswerAvailable: true,
      repeatedDestinationReplies: true, independentAnswerRecovery: true, violations: 0, errors});
    await page.close();
  }
  await fs.writeFile(new URL('results.json', output), JSON.stringify(results, null, 2) + '\n');
  console.log(JSON.stringify(results));
} catch (error) {
  console.log(await page.evaluate(() => ({ui: window.rillUiAudit(),
    header: document.getElementById('reader_header')?.innerText.slice(0, 180),
    orientation: Array.from(document.querySelectorAll('#rill-orientation')).map(el => ({parent: el.parentElement.id,
      visible: !!el.getClientRects().length, tag: el.tagName})),
    notifications: Array.from(document.querySelectorAll('.shiny-notification')).map(el => el.innerText)})));
  await page.screenshot({path: new URL('failure.png', output).pathname});
  throw error;
} finally {
  await browser.close();
}
