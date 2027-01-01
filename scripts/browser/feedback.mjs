import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {createRequire} from 'node:module';
import {chromium} from 'playwright';

const require = createRequire(import.meta.url);
const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname), 'Use a local fixture');
const output = path.resolve(process.env.RILL_BROWSER_OUTPUT || '../../artifacts/ui-followups-feedback');
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const results = [];
try {
  for (const width of [320, 390, 1440]) {
    const page = await browser.newPage({viewport: {width, height: 900}, reducedMotion: 'reduce'});
    page.setDefaultTimeout(20000);
    const errors = [];
    page.on('pageerror', error => errors.push(error.message));
    async function audit(state, dialog = true) {
      if (dialog) await page.getByRole('dialog').waitFor();
      await page.evaluate(async () => {
        await Promise.all(document.getAnimations().filter(a => Number.isFinite(a.effect.getComputedTiming().iterations)).map(a => a.finished.catch(() => {})));
      });
      await page.addScriptTag({path: require.resolve('axe-core/axe.min.js')});
      const result = await page.evaluate(async () => ({
        ui: window.rillUiAudit(),
        violations: (await axe.run(document, {runOnly: {type: 'tag', values: ['wcag2a', 'wcag2aa', 'wcag21aa']}})).violations.map(v => ({id: v.id, impact: v.impact, targets: v.nodes.map(n => n.target)}))
      }));
      results.push({width, state, ...result});
      await page.screenshot({path: path.join(output, `${width}-${state}.png`)});
      assert.equal(result.ui.horizontalOverflow, false, `${state}: horizontal overflow`);
      assert.deepEqual(result.violations, [], `${state}: accessibility violations`);
      assert.deepEqual(errors, [], `${state}: browser errors`);
      console.log(`${width}: ${state} passed`);
    }
    const menu = async name => {
      await page.locator('#ask_rill_menu').click();
      await page.getByRole('button', {name, exact: true}).click();
    };
    await page.goto(`${url}?feedback=fixture`);
    await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
    const verdict = page.locator('.verdict');
    await verdict.waitFor();
    await audit('orientation-ready', false);
    await verdict.locator('[data-question="stories"][value="some"]').click();
    await verdict.locator('.verdict-missed button').first().click();
    await verdict.locator('textarea').fill('The source boundary is clear.');
    await verdict.getByRole('button', {name: 'Save', exact: true}).click();
    await verdict.locator('.verdict-said').getByText('The source boundary is clear.', {exact: true}).waitFor();
    await page.locator('.orientation-read').first().click();
    await page.getByRole('button', {name: 'Ask Rill', exact: true}).click();
    await menu('Rate an earlier answer');
    await page.getByRole('button', {name: 'Review this answer', exact: true}).click();
    await page.locator('.feedback-answer').getByText('Interpretation: keep source material separate from generated explanation.', {exact: true}).waitFor();
    await page.getByRole('radio', {name: 'Helpful', exact: true}).check();
    assert.equal(await page.locator('.feedback-answer .action-button').count(), 0);
    assert.equal(await page.locator('.feedback-answer [id]').count(), 0);
    await page.getByText('Original answer text', {exact: true}).click();
    await page.context().grantPermissions(['clipboard-read', 'clipboard-write']);
    await page.getByRole('button', {name: 'Copy original answer', exact: true}).click();
    await page.getByRole('status').filter({hasText: 'Copied.'}).waitFor();
    const originalAnswer = await page.locator('.feedback-original').textContent();
    assert.ok(originalAnswer.startsWith('\n\n## Source boundary'));
    assert.equal(await page.evaluate(() => navigator.clipboard.readText()), originalAnswer);
    await page.getByText('Original answer text', {exact: true}).click();
    await audit('response-rating');
    if (width === 1440) {
      await page.evaluate(() => document.documentElement.style.fontSize = '200%');
      await audit('response-rating-enlarged-text');
      await page.evaluate(() => document.documentElement.style.fontSize = '');
    }
    await page.getByRole('button', {name: 'Save rating', exact: true}).click();
    await page.getByRole('dialog').waitFor({state: 'hidden'});
    await page.waitForFunction(() => document.activeElement?.id === 'ask_rill_menu');
    await menu('Your ratings');
    await audit('saved-ratings');
    await page.getByRole('radio', {name: /Orientation · Stories: some/}).check();
    await page.getByRole('button', {name: 'Review rating', exact: true}).click();
    const dialog = page.getByRole('dialog');
    await dialog.getByRole('heading', {name: 'What you said about this Orientation'}).waitFor();
    await dialog.locator('.verdict-said').getByText('The source boundary is clear.', {exact: true}).waitFor();
    assert.equal(await dialog.locator('.verdict-missed [aria-pressed="true"]').count(), 1);
    await dialog.locator('[data-question="notes"][value="no"]').click();
    await dialog.getByRole('status').filter({hasText: 'Saved until the demo restarts.'}).waitFor();
    await dialog.getByText('Review the Orientation it is about', {exact: true}).click();
    await dialog.getByText('Source Document', {exact: true}).first().waitFor();
    await audit('orientation-verdict');
    await dialog.getByRole('button', {name: 'Close', exact: true}).last().click();
    await page.getByRole('dialog').waitFor({state: 'hidden'});
    await menu('Your ratings');
    assert.equal(await page.getByRole('radio', {name: /Orientation · Stories: some · Notes: no/}).isChecked(), true);

    const [download] = await Promise.all([
      page.waitForEvent('download'),
      page.getByRole('link', {name: /Download my ratings/}).click()
    ]);
    const downloaded = await fs.readFile(await download.path(), 'utf8');
    const records = Object.values(JSON.parse(downloaded));
    assert.equal(records.length, 2);
    const judged = records.find(r => r.snapshot.kind === 'orientation');
    assert.deepEqual(judged.answers, {stories: 'some', notes: 'no'});
    assert.deepEqual(judged.missed, [judged.snapshot.output.cards[0].document_id]);
    assert.equal(judged.comment, 'The source boundary is clear.');
    assert.equal(records.find(r => r.snapshot.kind === 'question').snapshot.provenance.model, 'fixture-model');
    assert.ok(!downloaded.includes('PRIVATE_OTHER_READER_OUTPUT'));
    await page.getByRole('radio', {name: /Explain the source boundary.*Ask Rill/}).check();
    await page.getByRole('button', {name: 'Review rating', exact: true}).click();
    await page.getByRole('button', {name: 'Cancel', exact: true}).click();
    await page.getByRole('dialog').waitFor({state: 'hidden'});
    await page.waitForFunction(() => document.activeElement?.id === 'ask_rill_menu');
    await menu('Your ratings');
    await page.getByRole('radio', {name: /Explain the source boundary.*Ask Rill/}).check();
    await page.getByRole('button', {name: 'Review rating', exact: true}).click();
    await page.getByRole('button', {name: 'Withdraw rating', exact: true}).click();
    await page.getByRole('dialog').waitFor({state: 'hidden'});
    await menu('Your ratings');
    const [remainingDownload] = await Promise.all([
      page.waitForEvent('download'), page.getByRole('link', {name: /Download my ratings/}).click()
    ]);
    const remaining = Object.values(JSON.parse(await fs.readFile(await remainingDownload.path(), 'utf8')));
    assert.equal(remaining.length, 1);
    assert.equal(remaining[0].snapshot.kind, 'orientation');
    await page.goto(`${url}?feedback=fixture&resume=1`);
    await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
    if (width < 768) {
      await page.locator('.orientation-browse').click();
      await page.locator('[data-rill-nav="library"]').click();
    }
    await page.getByRole('button', {name: 'Reopen last answer', exact: true}).click();
    const more = page.getByRole('button', {name: 'More for this answer', exact: true});
    await more.click();
    await page.getByRole('button', {name: 'Rate this answer', exact: true}).click();
    await page.getByRole('dialog').waitFor();
    await page.getByRole('dialog').locator('.feedback-answer').getByText('Interpretation: keep source material separate from generated explanation.', {exact: true}).waitFor();
    await audit('current-response-rating');
    await page.getByRole('button', {name: 'Cancel', exact: true}).click();
    await page.getByRole('dialog').waitFor({state: 'hidden'});
    await page.waitForFunction(() => document.activeElement?.title === 'More for this answer');
    await page.close();
  }
} finally {
  await fs.writeFile(path.join(output, 'results.json'), JSON.stringify(results, null, 2) + '\n');
  await browser.close();
}
