import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
const output = new URL('../../artifacts/highlights/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];
const quiet = page => page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false'
  && !document.documentElement.classList.contains('shiny-busy'));

async function visit(width, store, scheme = 'light') {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 900}, hasTouch: touch, isMobile: touch, colorScheme: scheme,
    reducedMotion: 'reduce', acceptDownloads: true
  });
  const page = await context.newPage();
  page.setDefaultTimeout(Number(process.env.RILL_BROWSER_TIMEOUT || 15000));
  page.on('pageerror', error => errors.push(error.message));
  page.shot = name => page.screenshot({path: new URL(`${name}-${width}.png`, output).pathname});
  await page.goto(`${url}/?highlights=${width}-${process.pid}${store}`);
  await quiet(page);
  return page;
}

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run(document,
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
}

async function showHighlights(page) {
  if (await page.evaluate(() => matchMedia('(max-width: 767px)').matches)) {
    // A story covers the tab bar.
    if (await page.locator('#reader-document').isVisible()) {
      await page.evaluate(() => window.rillOpenLibrary());
    } else await page.locator('[data-rill-nav="library"]').click();
  }
  await page.locator('[data-rill-page="highlights"]').click();
  await page.locator('#rill-highlights').waitFor();
  await quiet(page);
}

const passages = page => page.locator('.highlight-row-passage:visible').allInnerTexts();
const titles = page => page.locator('.highlighted-story:visible h2').allInnerTexts();
const focused = (page, text) => page.waitForFunction(text =>
  document.activeElement.innerText === text, text);
const scrolled = page => page.locator('.reader-scroll').evaluate(pane => pane.scrollTop);
// Clicks, and says how far down the page was then.
async function clickFrom(page, button) {
  await page.evaluate(() => document.addEventListener('click', () => {
    window.leftAt = document.querySelector('.reader-scroll').scrollTop;
  }, {capture: true, once: true}));
  await button.click();
  return page.evaluate(() => window.leftAt);
}
const notice = page => page.locator('#reader-notice');
const undo = page => notice(page).getByRole('button', {name: 'Undo'}).click();
const database = (page, state) => page.evaluate(state =>
  window.Shiny.setInputValue('audit_highlights', state, {priority: 'event'}), state)
  .then(() => page.waitForTimeout(150));
const only = process.env.WIDTHS?.split(',').map(Number);

async function check(width) {
  const page = await visit(width, '&highlighted=yes', width === 1440 ? 'dark' : 'light');
  await showHighlights(page);
  const count = page.locator('#highlights_count');
  const search = page.getByRole('searchbox', {name: 'Search highlights and notes'});
  const row = text => page.locator('.highlight-row', {hasText: text});

  // The story marked last comes first.
  await page.getByText('18 passages from 3 stories', {exact: true}).waitFor();
  assert.deepEqual(await titles(page),
    ['What the recipe cards left out', 'Say what it does next', "The ferry's other logbook"]);
  assert.equal(await page.locator('#rill-app').evaluate(app => app.dataset.page), 'highlights');
  // It says who sees them, and keeps up with the setting.
  const uses = page.getByText('They go to OpenAI when you ask about their story.', {exact: true});
  await uses.waitFor();
  await page.evaluate(() => Shiny.setInputValue('questions_disable', 1, {priority: 'event'}));
  await uses.waitFor({state: 'detached'});
  await page.evaluate(() => Shiny.setInputValue('questions_confirm', 1, {priority: 'event'}));
  await uses.waitFor();
  assert.equal(await page.locator('.reader-scroll').evaluate(pane =>
    pane.scrollWidth <= pane.clientWidth), true, `The page fits at ${width}px`);
  await page.shot('page');
  await audit(page);

  // Writing, changing and removing from the list.
  await row('I crossed out').getByRole('button', {name: 'Add a note'}).click();
  await page.keyboard.type('<b>Twice</b>, in fact.');
  await page.shot('page-note');
  await audit(page);
  await page.keyboard.press('ControlOrMeta+Enter');
  await row('I crossed out').getByText('<b>Twice</b>, in fact.', {exact: true}).waitFor();
  await quiet(page);
  await focused(page, 'I crossed out the weight and left the rest.');
  await row('I crossed out').getByRole('button', {name: 'Edit note'}).click();
  await page.keyboard.press('Escape');
  await row('I crossed out').getByText('<b>Twice</b>, in fact.', {exact: true}).waitFor();
  await row('A prediction costs').getByRole('button', {name: 'Remove'}).click();
  await notice(page).getByText('Highlight removed.').waitFor();
  await page.getByText('17 passages from 2 stories', {exact: true}).waitFor();
  await focused(page, 'writes the depth of the water in a ledger');
  assert.equal((await titles(page)).length, 2);
  await undo(page);
  await page.getByText('18 passages from 3 stories', {exact: true}).waitFor();

  // Search takes words from the passage, the note, or the title.
  for (const [query, found, text] of [
    ['DUMPLING', 0, '0 of 18 passages'],
    ['twice', 1, '1 of 18 passages'],
    ['recipe flour', 1, '1 of 18 passages'],
    ["ferry's", 15, '15 of 18 passages']
  ]) {
    await search.fill(query);
    await page.getByText(text, {exact: true}).waitFor();
    assert.equal((await passages(page)).length, found);
    assert.equal(await search.evaluate(field => field === document.activeElement), true);
  }
  await search.fill('nothing like it');
  await page.getByText('None of your highlights match.').waitFor();
  assert.equal(await page.locator('#download_highlights').isVisible(), false);
  await audit(page);

  // The file has what's listed.
  await search.fill('real record');
  await page.getByText('1 of 18 passages', {exact: true}).waitFor();
  const saving = page.waitForEvent('download');
  await page.getByRole('link', {name: 'Download'}).click();
  const download = await saving;
  assert.match(download.suggestedFilename(), /^rill-highlights-\d{4}-\d\d-\d\d\.md$/);
  const file = await fs.readFile(await download.path(), 'utf8');
  assert.match(file, /^# Highlights\n\nSaved from Rill on .*match “real record”\.\n/);
  assert.ok(file.endsWith('\n\n> writes the depth of the water in a ledger\n\n' +
    'The margins are the \\*real\\* record.  \n\\<b>Not\\</b> the numbers.\n'), file);
  await search.fill('');
  await count.getByText('18 passages from 3 stories').waitFor();

  // A passage opens its story there, and going back returns to the same place.
  const far = page.locator('.highlight-row-passage', {hasText: 'On crossing 12 she'});
  await far.scrollIntoViewIfNeeded();
  const top = await clickFrom(page, far);
  assert.ok(top > 0);
  await page.locator('#reader-document').waitFor();
  await page.waitForFunction(() => {
    const pane = document.querySelector('.reader-scroll').getBoundingClientRect();
    return [...(CSS.highlights.get('my-highlight') || [])].some(piece =>
      piece.toString() === 'On crossing 12 she' &&
      piece.getBoundingClientRect().top >= pane.top &&
      piece.getBoundingClientRect().bottom <= pane.bottom);
  });
  await quiet(page);
  await page.shot('page-story');
  await page.getByRole('button', {name: 'Highlights', exact: true}).first().click();
  await page.locator('.highlight-row').first().waitFor();
  await page.waitForFunction(top =>
    Math.abs(document.querySelector('.reader-scroll').scrollTop - top) < 2, top);
  await focused(page, 'On crossing 12 she');

  // The list has the cursor again, not the story that was open.
  await row('On crossing 12 she').getByRole('button', {name: 'Add a note'}).click();
  await page.keyboard.type('Never mind.');
  await page.keyboard.press('Escape');
  await notice(page).getByText('Note discarded.').waitFor();
  await focused(page, 'On crossing 12 she');
  await undo(page);
  assert.equal(await page.locator('.my-note-editor textarea').inputValue(), 'Never mind.');

  // A new list gives the cursor back before the next key.
  assert.equal(await page.evaluate(() => new Promise(resolve => {
    const list = document.getElementById('highlights_list');
    new MutationObserver((_changes, observer) => {
      if (!list.querySelector('[data-row]')) return;
      observer.disconnect();
      setTimeout(() => resolve(document.activeElement.tagName), 0);
    }).observe(list, {childList: true, subtree: true});
    window.Shiny.setInputValue('retry_highlights', Math.random(), {priority: 'event'});
  })), 'TEXTAREA');
  await page.getByRole('button', {name: 'Cancel'}).click();

  // Removing one in the middle of the list leaves the page where it is.
  const before = await clickFrom(page,
    row('On crossing 4 she').getByRole('button', {name: 'Remove'}));
  await page.getByText('17 passages from 3 stories', {exact: true}).waitFor();
  await quiet(page);
  await focused(page, 'On crossing 5 she');
  // The page is that much shorter, which shows at its end.
  assert.equal(await scrolled(page), Math.min(before, await page.locator('.reader-scroll')
    .evaluate(pane => pane.scrollHeight - pane.clientHeight)));
  await undo(page);
  await page.getByText('18 passages from 3 stories', {exact: true}).waitFor();

  // The search is still there after a story, and gone after another page.
  await search.fill('flour');
  await page.getByText('1 of 18 passages', {exact: true}).waitFor();
  await page.locator('.highlighted-story h2 button').click();
  await page.locator('.article-header').getByText('What the recipe cards left out').waitFor();
  await quiet(page);
  assert.equal(await scrolled(page), 0);
  await page.keyboard.press('Escape');
  await page.getByText('1 of 18 passages', {exact: true}).waitFor();
  assert.equal(await search.inputValue(), 'flour');
  await page.evaluate(() => window.rillShowNewsletter());
  await page.locator('#rill-newsletter').waitFor();
  await quiet(page);
  await showHighlights(page);
  await page.getByText('18 passages from 3 stories', {exact: true}).waitFor();
  assert.equal(await search.inputValue(), '');

  // A story whose text has changed opens in the copy that has the passage.
  await page.evaluate(() =>
    window.Shiny.setInputValue('audit_highlights', 'changed', {priority: 'event'}));
  await page.waitForTimeout(150);
  await row('writes the depth').locator('.highlight-row-passage').click();
  await page.getByText('The copy you highlighted', {exact: true}).waitFor();
  await page.locator('.my-note').getByText('The margins are the *real* record.').waitFor();

  // A highlight that's removed on another device comes back with the note that's
  // being written on it here.
  await page.getByRole('button', {name: 'Highlights', exact: true}).first().click();
  await page.locator('.highlight-row').first().waitFor();
  await quiet(page);
  await row('On crossing 7 she').getByRole('button', {name: 'Add a note'}).click();
  await page.keyboard.type('Still mine.');
  const removeElsewhere = async text => {
    const other = await visit(width, '&highlighted=yes');
    await showHighlights(other);
    await other.locator('.highlight-row', {hasText: text})
      .getByRole('button', {name: 'Remove'}).click();
    await other.getByText('17 passages from 3 stories', {exact: true}).waitFor();
    await other.context().close();
  };
  await removeElsewhere('On crossing 7 she');
  await page.keyboard.press('ControlOrMeta+Enter');
  await row('On crossing 7 she').getByText('Still mine.', {exact: true}).waitFor();
  await page.getByText('18 passages from 3 stories', {exact: true}).waitFor();
  await quiet(page);

  // The same, but Rill can't save it. It has a place on the page until it can.
  const unsaved = page.locator('.unsaved-note');
  const field = unsaved.locator('textarea');
  await row('On crossing 8 she').getByRole('button', {name: 'Add a note'}).click();
  await page.keyboard.type('Mine as well.');
  await removeElsewhere('On crossing 8 she');
  await database(page, 'down');
  await page.keyboard.press('ControlOrMeta+Enter');
  await unsaved.getByText("Not saved. Rill couldn't reach its database. Your text is still here.").waitFor();
  await page.getByText('17 passages from 3 stories', {exact: true}).waitFor();
  assert.equal(await row('On crossing 8 she').count(), 0);
  assert.equal(await field.inputValue(), 'Mine as well.');
  assert.equal(await field.evaluate(node => node === document.activeElement), true);
  await page.waitForFunction(() => {
    const card = document.querySelector('.unsaved-note').getBoundingClientRect();
    const pane = document.querySelector('.reader-scroll').getBoundingClientRect();
    return card.top >= pane.top && card.bottom <= pane.bottom;
  });
  await page.shot('page-unsaved');
  await audit(page);

  // It's still there after a reload, and in its story.
  await database(page, 'up');
  await page.reload();
  await quiet(page);
  await showHighlights(page);
  await unsaved.waitFor();
  assert.equal(await field.inputValue(), 'Mine as well.');
  await row('On crossing 9 she').locator('.highlight-row-passage').click();
  await page.locator('#reader-document .my-note-editor').waitFor();
  assert.equal(await page.locator('#reader-document .my-note-editor textarea').inputValue(), 'Mine as well.');
  await page.getByRole('button', {name: 'Highlights', exact: true}).first().click();
  await unsaved.waitFor();
  await quiet(page);
  await field.press('ControlOrMeta+Enter');
  await row('On crossing 8 she').getByText('Mine as well.', {exact: true}).waitFor();
  await page.getByText('18 passages from 3 stories', {exact: true}).waitFor();
  await unsaved.waitFor({state: 'detached'});
  await focused(page, 'On crossing 8 she');

  // A box whose row the search leaves out moves there too, and back.
  await row('A prediction costs').getByRole('button', {name: 'Add a note'}).click();
  await page.keyboard.type('Half a thought');
  await search.fill('flour');
  await page.getByText('1 of 18 passages', {exact: true}).waitFor();
  assert.equal(await field.inputValue(), 'Half a thought');
  await search.fill('');
  await row('A prediction costs').locator('.my-note-editor').waitFor();
  assert.equal(await unsaved.count(), 0);
  await row('A prediction costs').getByRole('button', {name: 'Cancel'}).click();

  // Nothing is lost while the database is away.
  await database(page, 'down');
  await row('A prediction costs').getByRole('button', {name: 'Add a note'}).click();
  await page.keyboard.type('Say it out loud.');
  await page.keyboard.press('ControlOrMeta+Enter');
  await page.getByText("Not saved. Rill couldn't reach its database. Your text is still here.").waitFor();
  await page.context().close();

  const empty = await visit(width, 'none');
  await showHighlights(empty);
  await empty.getByRole('heading', {name: 'Nothing highlighted yet'}).waitFor();
  await empty.shot('page-empty');
  await audit(empty);

  // A note that's being written in a story keeps its box here, and there again.
  const box = empty.locator('.my-note-editor');
  await empty.evaluate(() => window.rillQueueView('all'));
  await empty.locator('.story-card', {hasText: 'other logbook'}).click();
  await empty.locator('#story-highlights').waitFor({state: 'attached'});
  await quiet(empty);
  await empty.evaluate(() => {
    const walker = document.createTreeWalker(
      document.getElementById('reader-document'), NodeFilter.SHOW_TEXT);
    while (!walker.nextNode().data.includes('On crossing 3 she'));
    const at = walker.currentNode.data.indexOf('On crossing 3 she');
    getSelection().setBaseAndExtent(walker.currentNode, at, walker.currentNode, at + 17);
  });
  await empty.locator('#passage-actions').getByRole('button', {name: 'Add a note'}).click();
  await empty.keyboard.type('Not yet.');
  await showHighlights(empty);
  await empty.locator('.unsaved-note .my-note-editor').waitFor();
  assert.equal(await box.locator('textarea').inputValue(), 'Not yet.');
  assert.deepEqual(await passages(empty), ['On crossing 3 she']);
  await empty.shot('page-unsaved-only');
  await audit(empty);
  await empty.evaluate(() => window.rillQueueView('all'));
  await empty.locator('.story-card', {hasText: 'other logbook'}).click();
  await empty.locator('#reader-document .my-note-editor').waitFor();
  await showHighlights(empty);
  await box.getByRole('button', {name: 'Save'}).click();
  await empty.locator('.highlight-row').getByText('Not yet.', {exact: true}).waitFor();
  await empty.getByText('1 passage from 1 story', {exact: true}).waitFor();
  assert.equal(await box.count(), 0);
  await empty.context().close();
  console.log(`${width}: ok`);
}

async function sharing() {
  const page = await visit(1440, '-consent&newsletter=issues#question');
  const panel = page.locator('.reading-question');
  const text = panel.locator('textarea');
  const share = panel.locator('[name="newsletter"]');
  const save = panel.locator('.question-save');
  await text.fill('What did the captain record?');
  await share.waitFor();
  assert.equal(await share.isChecked(), false);
  await share.check();
  await save.click();
  await panel.getByText('Edit or stop following').click();
  assert.equal(await share.isChecked(), true);
  await text.fill('What was missing from the ledger?');
  assert.equal(await share.isChecked(), false, 'new words need a fresh choice');
  await save.click();
  await panel.getByRole('heading', {name: 'What was missing from the ledger?'}).waitFor();
  await panel.getByText('Edit or stop following').click();
  assert.equal(await share.isChecked(), false);
  await page.context().close();
  console.log('sharing stays with the original question: ok');
}

async function question(width) {
  const page = await visit(width,'-question&highlighted=yes#question',width===320?'dark':'light');
  const panel = page.locator('.reading-question');
  const text = panel.locator('textarea');
  await text.waitFor();
  assert.equal(page.url().includes('#question'), false);
  assert.equal(await panel.locator('input[type=checkbox]').count(),0,'demo stays local');
  assert.equal(await text.getAttribute('placeholder'), 'Paste your question');
  assert.equal(await panel.locator('summary').count(), 1);
  await page.shot('paste-question');
  await audit(page);
  const words='Who owns the ferry ledger?';
  await text.fill(words);
  await panel.locator('.question-save').click();
  await panel.getByRole('heading',{name:words}).waitFor();
  await panel.locator('.question-hit').first().waitFor();
  assert.equal(await panel.evaluate(el=>el.scrollWidth<=el.clientWidth),true);
  await page.shot('question');
  await audit(page);
  const match = panel.locator('.question-hit').first();
  const title = await match.locator('strong').innerText();
  const entry = await match.getAttribute('data-entry-id');
  const top = await clickFrom(page, match);
  const story = page.locator('#reader-document');
  await story.waitFor();
  assert.equal(await story.getAttribute('data-entry-id'), entry);
  assert.equal(await story.getAttribute('data-selection-surface'), 'highlights');
  await page.waitForURL(/#story=/);
  await page.goBack();
  await panel.getByRole('heading',{name:words}).waitFor();
  await page.waitForFunction(title =>
    document.activeElement.matches('.question-hit') &&
    document.activeElement.querySelector('strong').innerText === title, title);
  assert.ok(Math.abs(await scrolled(page) - top) < 2);
  await panel.getByText('Edit or stop following').click();
  await panel.getByRole('button',{name:'Stop following'}).click();
  await panel.getByText('Follow a question').waitFor();
  await page.context().close();
  console.log('reading question at '+width+': ok');
}
try {
  await sharing();
  for (const width of only || [320, 1440]) await question(width);
  if (!process.env.QUESTIONS_ONLY) {
    for (const width of only || [390, 1440, 320]) await check(width);
  }
  assert.deepEqual(errors, []);
  console.log('highlights-page: ok');
} finally {
  await browser.close();
}
