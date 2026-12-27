import assert from 'node:assert/strict';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3898';
assert.ok(['localhost', '127.0.0.1'].includes(new URL(url).hostname));
const browser = await chromium.launch({channel: 'chrome', headless: true});
try {
  const page = await browser.newPage({viewport: {width: 1760, height: 900}, reducedMotion: 'reduce'});
  page.setDefaultTimeout(15000);
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  const passage = page.getByRole('button', {name: 'Start from this passage'}).first();
  await passage.waitFor();

  // Rill turns the story down. The next one still gets focus on its title.
  await passage.evaluate(button => window.rillStartAtPassage(button, () => {}));
  assert.equal(await page.evaluate(() => window.rillOpensAtPassage()), true);
  await page.evaluate(() => window.Shiny.shinyapp.dispatchMessage(JSON.stringify({
    custom: {'rill-orientation-action-rejected': {action: 'select'}}
  })));
  assert.equal(await page.evaluate(() => window.rillOpensAtPassage()), false);

  await passage.click();
  await page.locator('.reader-scroll.notes-beside .story-note').first().waitFor();
  await page.waitForFunction(() => !window.rillOpensAtPassage());

  // A picture that loads late takes the notes below it down with the text.
  const last = page.locator('#reader-document .story-note').last();
  const before = (await last.boundingBox()).y;
  await page.evaluate(() => {
    const picture = document.createElement('img');
    picture.id = 'late-picture';
    picture.style.display = 'block';
    document.querySelector('.reader-document').prepend(picture);
  });
  await page.waitForTimeout(200);
  await page.locator('#late-picture').evaluate(picture => {
    picture.src = 'data:image/svg+xml,' + encodeURIComponent(
      '<svg xmlns="http://www.w3.org/2000/svg" width="300" height="400"/>'
    );
    return picture.decode();
  });
  await page.waitForTimeout(200);
  const after = (await last.boundingBox()).y;
  assert.ok(after - before >= 390, `The last note moved ${after - before}px.`);

  assert.deepEqual(errors, []);
  console.log('story notes: ok');
} finally {
  await browser.close();
}
