import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import path from 'node:path';
import {createRequire} from 'node:module';
import {chromium} from 'playwright';

const require = createRequire(import.meta.url);
const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname), 'Use a local fixture');
const output = path.resolve(process.env.RILL_BROWSER_OUTPUT || '../../artifacts/orientation-verdict');
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const words = 'Fewer product launches. More on how things get built.';
const sends = 'The demo keeps your answers until it restarts, and sends nothing.';
const saved = 'Saved until the demo restarts. Nothing is sent.';
const unsaved = 'Choose Save to keep what you wrote.';

// Each part gets its own store, so they can run at the same time.
async function open(name, {width = 1440, colorScheme = 'light', reducedMotion = 'reduce'} = {}) {
  const context = await browser.newContext({viewport: {width, height: 900}, colorScheme, reducedMotion});
  const page = await context.newPage();
  page.setDefaultTimeout(9000);
  const errors = [];
  page.on('pageerror', error => errors.push(error.message));
  const panel = page.locator('.verdict');
  const told = page.locator('.verdict-told');
  const ask = {
    page, panel, told, errors,
    box: panel.locator('textarea'),
    answer: (question, value) => panel.getByRole('group', {name: question, exact: true})
      .getByRole('button', {name: value, exact: true}),
    button: name => panel.getByRole('button', {name, exact: true}),
    status: (text, where = panel) => where.getByRole('status').filter({hasText: text}).waitFor(),
    pressed: () => panel.locator('[aria-pressed="true"]').evaluateAll(all => all.map(el => el.textContent)),
    fixture: what => page.evaluate(what =>
      window.Shiny.setInputValue('audit_verdict', what, {priority: 'event'}), what),
    focused: () => page.evaluate(() => document.activeElement.textContent.trim()),
    async load() {
      await page.goto(`${url}?verdict=${name}`);
      await page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
      await panel.waitFor({state: 'attached'});
      // With nothing picked, a phone starts on the list of stories.
      if (!await panel.isVisible()) await page.locator('[data-rill-nav="orientation"]').click();
      await panel.waitFor();
    },
    async audit(state) {
      await page.addScriptTag({path: require.resolve('axe-core/axe.min.js')});
      const result = await page.evaluate(async () => ({
        overflow: document.documentElement.scrollWidth > innerWidth,
        small: Array.from(document.querySelectorAll(':is(.verdict, .verdict-told) button'))
          .filter(el => el.offsetParent && el.getBoundingClientRect().height < 24).map(el => el.textContent),
        violations: (await axe.run(document, {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa', 'wcag22aa']})).violations
          .map(v => ({id: v.id, targets: v.nodes.map(n => n.target)}))
      }));
      await page.screenshot({path: path.join(output, `${width}-${colorScheme}-${state}.png`)});
      assert.deepEqual(result, {overflow: false, small: [], violations: []}, `${name}: ${state}`);
    },
    async finishPicks() {
      for (let left = await page.locator('.orientation-dismiss').count(); left; left--) {
        await page.locator('.orientation-dismiss').first().click();
        await page.waitForFunction(left => document.querySelectorAll('.orientation-dismiss').length < left, left);
      }
      await page.locator('.orientation-rest').waitFor();
    }
  };
  await ask.load();
  return ask;
}
const stories = 'Were these the right stories?', notes = "Did Rill's notes help?";

// Every answer and the Reader's words last through a reload.
async function answers(name, options) {
  const {page, panel, box, answer, button, status, pressed, focused, load, audit, finishPicks, errors} = await open(name, options);
  assert.equal(await page.getByText('Rate this Orientation').count(), 0);
  assert.equal(await box.getAttribute('placeholder'), 'Tell Rill what you want more or less of');
  await status(sends);
  await box.scrollIntoViewIfNeeded();
  await audit('open');

  await answer(stories, 'Yes').click();
  await status(saved);
  assert.equal(await box.getAttribute('placeholder'), 'Anything Rill should keep doing?');
  await load();
  assert.deepEqual(await pressed(), ['Yes']);
  // What was crossed out comes back with "Some", but not after a Clear.
  await answer(stories, 'Some').click();
  await button('Keep your Library').click();
  await answer(stories, 'Yes').click();
  assert.deepEqual(await pressed(), ['Yes']);
  await answer(stories, 'Some').click();
  assert.deepEqual(await pressed(), ['Some', 'Keep your Library']);
  await button('Clear').click();
  await status('Cleared.');
  await answer(stories, 'Some').click();
  assert.deepEqual(await pressed(), ['Some']);
  await answer(stories, 'Yes').click();
  await status(saved);
  await answer(stories, 'Yes').click();
  await status(sends);
  await load();
  assert.deepEqual(await pressed(), []);

  await answer(stories, 'Some').click();
  await button('Welcome to Rill').click();
  await answer(notes, 'No').click();
  await status(saved);
  assert.equal(await box.getAttribute('placeholder'), 'What should Rill do differently?');
  assert.equal(await box.getAttribute('aria-label'), 'What should Rill do differently?');
  await box.pressSequentially('Fewer launches.');
  await page.keyboard.press('Shift+Enter');
  await page.keyboard.type('More craft.');
  await status(`Your answers are saved. ${unsaved}`);
  await box.scrollIntoViewIfNeeded();
  await audit('typing');
  await load();
  assert.deepEqual(await pressed(), ['Some', 'Welcome to Rill', 'No']);
  assert.equal(await box.inputValue(), 'Fewer launches.\nMore craft.');

  await box.focus();
  await page.keyboard.press('Enter');
  await panel.locator('.verdict-said').waitFor();
  await status(saved);
  await load();
  assert.equal(await panel.locator('.verdict-said > span').textContent(), 'Fewer launches.\nMore craft.');
  assert.equal(await box.isVisible(), false);
  await audit('saved');

  // Edit starts with what was said, and Escape leaves it alone.
  const edit = button('Edit what you told Rill');
  await edit.click();
  assert.equal(await box.inputValue(), 'Fewer launches.\nMore craft.');
  await box.fill('Something else');
  await page.keyboard.press('Escape');
  assert.match(await focused(), /^Edit/);
  assert.equal(await panel.locator('.verdict-said > span').textContent(), 'Fewer launches.\nMore craft.');
  await edit.click();
  await box.fill(words);
  await load();
  assert.equal(await box.inputValue(), words);
  await status('Choose Save to keep your change.');
  await button('Save').click();
  await panel.getByText(words, {exact: true}).waitFor();
  await status(saved);

  // Taking all the words out is a change like any other, and Undo works on it.
  await edit.click();
  await box.fill('');
  await load();
  assert.equal(await box.inputValue(), '');
  await status('Choose Save to keep your change.');
  await button('Save').click();
  await status('Cleared.');
  assert.equal(await focused(), 'Undo');
  assert.deepEqual(await pressed(), ['Some', 'Welcome to Rill', 'No']);
  await page.keyboard.press('Enter');
  await panel.getByText(words, {exact: true}).waitFor();
  await status(saved);

  await button('Clear').click();
  await status('Cleared.');
  assert.deepEqual(await pressed(), []);
  assert.equal(await focused(), 'Undo');
  await page.keyboard.press('Enter');
  await status(saved);
  assert.deepEqual(await pressed(), ['Some', 'Welcome to Rill', 'No']);
  await load();
  assert.equal(await panel.locator('.verdict-said > span').textContent(), words);

  // The same answers wait on the page that says the picks are finished.
  await finishPicks();
  assert.deepEqual(await pressed(), ['Some', 'Welcome to Rill', 'No']);
  await audit('rest');
  await button('Clear').click();
  await status('Cleared.');
  await load();
  assert.deepEqual(await pressed(), []);
  assert.deepEqual(errors, []);
}

// What can't be saved goes back, or stays in the box.
async function failures(name) {
  const {page, panel, box, answer, button, status, pressed, fixture, load, audit, errors} = await open(name);
  await answer(stories, 'No').click();
  await status(saved);
  await fixture('down');
  await answer(stories, 'Yes').click();
  await status('Not saved. It’s back to what Rill had.');
  assert.deepEqual(await pressed(), ['No']);
  await box.fill(words);
  await button('Save').click();
  await status('Not saved. Your words are still here.');
  assert.equal(await box.inputValue(), words);
  await audit('not-saved');
  await fixture('up');
  await button('Try again').click();
  await panel.getByText(words, {exact: true}).waitFor();
  assert.deepEqual(await pressed(), ['No']);

  // An answer given while the words are on their way keeps them both.
  await button('Clear').click();
  await status('Cleared.');
  await box.fill(words);
  await panel.evaluate(panel => {
    panel.querySelector('.verdict-save').click();
    panel.querySelector('[data-question="notes"][value="some"]').click();
  });
  await panel.getByText(words, {exact: true}).waitFor();
  await status(saved);
  await load();
  assert.deepEqual(await pressed(), ['Some']);
  assert.equal(await panel.locator('.verdict-said > span').textContent(), words);

  // Words started while a Clear is failing stay in the box.
  await fixture('down');
  await panel.evaluate(panel => {
    panel.querySelector('[data-verdict-do="clear"]').click();
    const field = panel.querySelector('textarea');
    field.focus();
    field.value = 'Other words.';
    field.dispatchEvent(new Event('input', {bubbles: true}));
  });
  await status('Not saved. It’s back to what Rill had.');
  assert.equal(await box.isVisible(), true);
  assert.equal(await box.inputValue(), 'Other words.');
  await box.press('Escape');
  await panel.getByText(words, {exact: true}).waitFor();
  await fixture('up');

  // Nothing is lost when the connection drops.
  await button('Clear').click();
  await status('Cleared.');
  await box.fill(words);
  await page.evaluate(() => Shiny.setInputValue('audit_disconnect', Date.now()));
  await page.waitForFunction(() => window.rillUiAudit().connectionState !== 'connected');
  await button('Save').click();
  await status('Not saved. Your words are still here.');
  await load();
  assert.equal(await box.inputValue(), words);
  assert.deepEqual(errors, []);
}

// Other picks can replace the ones the Reader is writing about.
async function newPicks(name, options) {
  const {page, panel, told, box, answer, button, status, pressed, fixture, load, audit, focused, errors} = await open(name, options);
  const nextPicks = async heading => {
    const about = await panel.getAttribute('data-verdict');
    await fixture(heading === 'Nothing stands out' ? 'nothing' : 'next');
    await page.waitForFunction(about => document.querySelector('.verdict')?.dataset.verdict !== about, about);
  };
  const next = 'What should a new reader try next?';
  await answer(stories, 'No').click();
  await status(saved);
  await box.fill(words);
  await box.evaluate(el => el.setSelectionRange(5, 5));
  await nextPicks(next);
  const late = 'You were writing this about the picks before these.';
  await told.getByText(late).waitFor();
  assert.deepEqual(await pressed(), []);
  assert.equal(await box.inputValue(), '');
  const lateBox = told.locator('textarea');
  assert.equal(await lateBox.inputValue(), words);
  assert.deepEqual(
    await lateBox.evaluate(el => [document.activeElement === el, el.selectionStart]), [true, 5]
  );
  await audit('late');
  await page.keyboard.press('Enter');
  await told.getByRole('button', {name: `“${words}”`}).waitFor();
  await status(saved, told);

  // The next picks show the latest words, not the ones saved here before them.
  await page.waitForTimeout(1100);
  await box.fill('Newer words.');
  await box.press('Enter');
  await panel.getByText('Newer words.', {exact: true}).waitFor();
  await nextPicks(next);
  await told.getByRole('button', {name: '“Newer words.”'}).waitFor();
  assert.equal(await told.getByRole('status').textContent(), '');
  await page.locator('.reader-scroll').first().evaluate(el => el.scrollTo(0, 0));
  await audit('told');

  // An unfinished edit outlasts new picks, even with newer words to show.
  await page.waitForTimeout(1100);
  await box.fill('Newest words.');
  await box.press('Enter');
  await panel.getByText('Newest words.', {exact: true}).waitFor();
  await told.getByRole('button', {name: '“Newer words.”'}).click();
  await lateBox.fill('Half an edit');
  await status('Choose Save to keep your change.', told);
  assert.equal(await told.getByText(late).isVisible(), false);
  await nextPicks(next);
  await told.getByText(late).waitFor();
  assert.equal(await lateBox.inputValue(), 'Half an edit');

  // The cursor stays with the words it was in, not in the other box.
  const cursor = () => page.evaluate(() => {
    const {value, selectionStart} = document.activeElement;
    return [value, selectionStart];
  });
  await box.fill('About these picks');
  await box.evaluate(el => el.setSelectionRange(5, 5));
  await panel.evaluate(el => { el.wasHere = true; });
  await fixture('again');
  await page.waitForFunction(() => document.querySelector('.verdict')?.wasHere === undefined);
  assert.deepEqual(await cursor(), ['About these picks', 5]);
  assert.equal(await lateBox.inputValue(), 'Half an edit');
  await nextPicks(next);
  assert.deepEqual(await cursor(), ['About these picks', 5]);
  assert.equal(await lateBox.inputValue(), 'About these picks');
  await told.getByRole('button', {name: 'Cancel', exact: true}).click();
  assert.equal(await lateBox.inputValue(), 'Half an edit');
  await told.getByRole('button', {name: 'Cancel', exact: true}).click();
  await told.getByRole('button', {name: '“Newest words.”'}).click();
  assert.equal(await lateBox.inputValue(), 'Newest words.');
  await lateBox.fill('More craft.');
  await told.getByRole('button', {name: 'Save', exact: true}).click();
  await told.getByRole('button', {name: '“More craft.”'}).waitFor();
  await status(saved, told);
  await told.getByRole('button', {name: '“More craft.”'}).click();
  await told.getByRole('button', {name: 'Delete', exact: true}).click();
  await status('Deleted.', told);
  assert.equal(await focused(), 'Undo');
  await page.keyboard.press('Enter');
  await told.getByRole('button', {name: '“More craft.”'}).waitFor();
  // These picks came before that change, so a reload shows what they were given.
  await load();
  await told.getByRole('button', {name: '“Newer words.”'}).waitFor();
  await nextPicks(next);
  for (const said of ['More craft.', 'Newer words.', words]) {
    await told.getByRole('button', {name: `“${said}”`}).click();
    await told.getByRole('button', {name: 'Delete', exact: true}).click();
    await status('Deleted.', told);
    await load();
  }
  assert.equal(await told.isVisible(), false);

  // Words that weren't saved before a reload go with the picks on the page.
  await box.fill(words);
  await page.goto('about:blank');
  const other = await page.context().newPage();
  await other.goto(`${url}?verdict=${name}`);
  await other.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false');
  await other.evaluate(() => Shiny.setInputValue('audit_verdict', 'nothing', {priority: 'event'}));
  await other.getByText('Is that right?').waitFor({state: 'attached'});
  await other.close();
  await load();
  assert.equal(await panel.locator('.verdict-row').count(), 1);
  assert.equal(await box.inputValue(), words);

  // Words wait while the box has others, and then go in it.
  const draft = () => page.evaluate(() => JSON.parse(sessionStorage.getItem('rill-orientation-words')));
  await page.evaluate(() => {
    const kept = JSON.parse(sessionStorage.getItem('rill-orientation-words'));
    kept.words['an-earlier-orientation'] = 'Older words.';
    sessionStorage.setItem('rill-orientation-words', JSON.stringify(kept));
  });
  await load();
  assert.equal(await box.inputValue(), words);
  assert.equal((await draft()).words['an-earlier-orientation'], 'Older words.');
  await box.fill('');
  await load();
  assert.equal(await box.inputValue(), 'Older words.');

  // Someone else who signs in to this tab doesn't get them.
  await page.evaluate(() => {
    const kept = JSON.parse(sessionStorage.getItem('rill-orientation-words'));
    sessionStorage.setItem('rill-orientation-words', JSON.stringify({...kept, reader: 'someone-else'}));
  });
  await load();
  assert.equal(await box.inputValue(), '');
  assert.equal(await draft(), null);
  await panel.getByRole('button', {name: 'No', exact: true}).click();
  await status(saved);
  assert.equal(await box.getAttribute('placeholder'), 'What did Rill miss?');
  await audit('nothing');
  assert.deepEqual(errors, []);
}

// Look again sends what's in the box, and the keyboard reaches everything.
async function keyboard(name) {
  const {page, panel, box, answer, status, pressed, load, finishPicks, errors} = await open(name, {reducedMotion: 'no-preference'});
  await finishPicks();
  await answer(stories, 'Yes').focus();
  await page.keyboard.press('Tab');
  await page.keyboard.press('Space');
  await panel.locator('.is-new').waitFor();
  await status(saved);
  await panel.locator('.is-new').waitFor({state: 'detached'});
  assert.deepEqual(await pressed(), ['Some']);
  await page.keyboard.press('Tab');
  await page.keyboard.press('Tab');
  await page.keyboard.press('Enter');
  await status(saved);
  assert.deepEqual(await pressed(), ['Some', 'Welcome to Rill']);
  for (let i = 0; i < 6; i++) await page.keyboard.press('Tab');
  await page.keyboard.type(words);
  assert.equal(await box.inputValue(), words);
  // The demo has no Look again, so this stands in for it.
  await page.evaluate(() => {
    const again = Object.assign(document.createElement('button'), {textContent: 'Look again'});
    again.dataset.renewsOrientation = '';
    document.querySelector('.orientation-rest').append(again);
    again.click();
  });
  await panel.getByText(words, {exact: true}).waitFor();
  await load();
  assert.equal(await panel.locator('.verdict-said > span').textContent(), words);
  assert.deepEqual(errors, []);
}

try {
  const runs = {
    'answers at 1440': () => answers('wide', {}),
    'answers at 390, dark': () => answers('phone', {width: 390, colorScheme: 'dark'}),
    'answers at 320': () => answers('small', {width: 320}),
    'failures': () => failures('failures'),
    'new picks at 1440, dark': () => newPicks('new-wide', {colorScheme: 'dark'}),
    'new picks at 390': () => newPicks('new-phone', {width: 390}),
    'keyboard': () => keyboard('keyboard')
  };
  const only = process.env.ONLY;
  const problems = [];
  await Promise.all(Object.entries(runs).filter(([name]) => !only || name.includes(only)).map(async ([name, run]) => {
    try {
      await run();
      console.log(`${name}: passed`);
    } catch (error) {
      problems.push(name);
      console.log(`${name}: ${error.stack}`);
    }
  }));
  assert.deepEqual(problems, []);
} finally {
  await browser.close();
}
