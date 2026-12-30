import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import {chromium} from 'playwright';

const url = process.env.RILL_BROWSER_URL || 'http://127.0.0.1:3876';
assert.ok(['127.0.0.1', 'localhost'].includes(new URL(url).hostname));
// Scrolls the story, and nothing around it, to an element.
const reveal = `window.reveal = element => {
  const pane = document.querySelector('.reader-scroll');
  pane.scrollTop += element.getBoundingClientRect().top - pane.getBoundingClientRect().top -
    pane.clientHeight / 2;
}`;
const output = new URL(process.env.RILL_HIGHLIGHTS_OUTPUT || '../../artifacts/highlights/', import.meta.url);
await fs.mkdir(output, {recursive: true});
const browser = await chromium.launch({channel: 'chrome', headless: true});
const errors = [];
let stores = 0;

// With a `store`, this is another device of the same Reader.
async function visit(width, scheme = 'light', store = null) {
  const touch = width < 768;
  const context = await browser.newContext({
    viewport: {width, height: 900}, hasTouch: touch, isMobile: touch, colorScheme: scheme,
    reducedMotion: 'reduce', permissions: ['clipboard-read', 'clipboard-write']
  });
  const page = await context.newPage();
  page.setDefaultTimeout(Number(process.env.RILL_BROWSER_TIMEOUT || 15000));
  page.on('pageerror', error => errors.push(error.message));
  await page.addInitScript(reveal);
  page.store = store || `${width}-${process.pid}-${stores += 1}`;
  page.shot = name => page.screenshot({path: new URL(`${name}-${width}.png`, output).pathname});
  await open(page);
  return page;
}

const quiet = page => page.waitForFunction(() => window.rillUiAudit?.().appBusy === 'false'
  && !document.documentElement.classList.contains('shiny-busy'));

// Loads the page again and opens the story. The store is the same one.
async function open(page) {
  await page.goto(`${url}/?highlights=${page.store}`);
  await quiet(page);
  await page.evaluate(() => window.rillQueueView('all'));
  await page.locator('.story-card', {hasText: 'other logbook'}).click();
  await page.locator('#story-highlights').waitFor({state: 'attached'});
  await quiet(page);
}

// Selects from the start of one text to the end of another, by mouse where there
// is one. `nth` picks among places that say the same thing.
async function select(page, from, {to = from, nth = 0, mouse = true} = {}) {
  const box = await page.evaluate(([from, to, nth]) => {
    const texts = [];
    const walker = document.createTreeWalker(
      document.getElementById('reader-document'), NodeFilter.SHOW_TEXT);
    for (let node = walker.nextNode(); node; node = walker.nextNode()) {
      if (!node.parentElement.closest('.story-note, .my-highlight')) texts.push(node);
    }
    const find = text => texts.filter(node => node.data.includes(text))[text === from ? nth : 0];
    const range = document.createRange();
    range.setStart(find(from), find(from).data.indexOf(from));
    range.setEnd(find(to), find(to).data.indexOf(to) + to.length);
    window.reveal(range.startContainer.parentElement);
    window.wanted = range;
    const lines = Array.from(range.getClientRects()).filter(line => line.width > 1);
    const [first, last] = [lines[0], lines.at(-1)];
    return {x: first.left + 1, y: first.top + first.height / 2,
      toX: last.right - 1, toY: last.top + last.height / 2};
  }, [from, to, nth]);
  if (mouse) {
    await page.mouse.move(box.x, box.y);
    await page.mouse.down();
    await page.mouse.move(box.toX, box.toY, {steps: 8});
    await page.mouse.up();
  } else {
    await page.evaluate(() => {
      getSelection().removeAllRanges();
      getSelection().addRange(window.wanted);
    });
  }
  await page.locator('#passage-actions').waitFor();
}

// What is yellow, and how many of the story's characters stand before it.
const marked = page => page.evaluate(() => {
  const pieces = [...(CSS.highlights.get('my-highlight') || [])];
  const before = document.createRange();
  before.setStart(document.getElementById('reader-document'), 0);
  return {
    text: pieces.map(piece => piece.toString()).join(' ').replace(/\s+/g, ' ').trim(),
    before: pieces.length ? (before.setEnd(pieces[0].startContainer, pieces[0].startOffset),
      before.toString().replace(/\s/g, '').length) : null
  };
});
const yellow = async (page, text) => {
  await page.waitForFunction(text => [...(CSS.highlights.get('my-highlight') || [])]
    .map(piece => piece.toString()).join(' ').replace(/\s+/g, ' ').trim() === text, text)
    .catch(async () => assert.equal((await marked(page)).text, text));
};
const choose = (page, name) => page.locator('.passage-actions:visible')
  .getByRole('button', {name}).click();
async function press(page, text) {
  const at = await page.evaluate(text => {
    const piece = [...CSS.highlights.get('my-highlight')].find(one => one.toString().includes(text));
    window.reveal(piece.startContainer.parentElement);
    const line = piece.getClientRects()[0];
    return {x: line.left + line.width / 2, y: line.top + line.height / 2};
  }, text);
  if (await page.evaluate(() => matchMedia('(hover: hover)').matches)) await page.mouse.click(at.x, at.y);
  else await page.touchscreen.tap(at.x, at.y);
  await page.locator('#highlight-actions').waitFor();
}
const notice = page => page.locator('#reader-notice');
const undo = async page => {
  await notice(page).getByRole('button', {name: 'Undo'}).click();
  await notice(page).waitFor({state: 'hidden'});
};
const say = (page, what) => page.evaluate(what =>
  window.Shiny.setInputValue('audit_highlights', what, {priority: 'event'}), what)
  .then(() => page.waitForTimeout(150));

async function audit(page) {
  await page.addScriptTag({path: new URL('./node_modules/axe-core/axe.min.js', import.meta.url).pathname});
  const found = await page.evaluate(async () => (await axe.run(document,
    {runOnly: ['wcag2a', 'wcag2aa', 'wcag21aa']})).violations.map(v => [v.id, ...v.nodes.map(n => n.target.join(' '))]));
  assert.deepEqual(found, []);
}

const late = 'Nobody aboard minds when the ferry is late.';
const depth = 'writes the depth of the water in a';
const only = process.env.WIDTHS?.split(',').map(Number);

async function highlights(width) {
  const page = await visit(width, width === 1440 ? 'dark' : 'light');
  const touch = width < 768;
  const editor = page.locator('.my-note-editor');
  const note = page.locator('.my-note');

  // The story says this twice. The selected one is marked, and still is after a
  // reload.
  await select(page, late, {nth: 1, mouse: !touch});
  const bar = await page.locator('#passage-actions').boundingBox();
  const pane = await page.locator('.reader-scroll').boundingBox();
  assert.ok(bar.x >= pane.x && bar.x + bar.width <= pane.x + pane.width, `The menu fits at ${width}px`);
  assert.deepEqual(await page.locator('#passage-actions button').evaluateAll(all =>
    all.map(one => one.getAttribute('aria-label'))),
  ['Highlight', 'Add a note', 'Explain', 'Ask about this…']);
  await page.shot('menu');
  if (touch) await choose(page, 'Highlight');
  else await page.keyboard.press('h');
  await yellow(page, late);
  await page.locator('#passage-actions').waitFor({state: 'hidden'});
  const place = await marked(page);
  await quiet(page);
  await open(page);
  await yellow(page, late);
  assert.deepEqual(await marked(page), place);
  assert.equal(await page.locator('#toggle_star').getAttribute('aria-pressed'), 'false');

  // Cancel leaves the story as it was. Undo gets the words back.
  await select(page, depth, {mouse: !touch});
  await choose(page, 'Add a note');
  await yellow(page, `${depth} ${late}`);
  assert.equal(await page.evaluate(() => document.activeElement.closest('.my-note-editor') !== null), true);
  await page.keyboard.press('Escape');
  await yellow(page, late);
  assert.equal(await editor.count(), 0);
  await select(page, depth, {mouse: !touch});
  await choose(page, 'Add a note');
  await page.keyboard.type('A ledger that is also a diary.');
  await editor.getByRole('button', {name: 'Cancel'}).click();
  await yellow(page, late);
  await notice(page).getByText('Note discarded.').waitFor();
  await undo(page);

  // A note is text, whatever is in it.
  await page.keyboard.press('End');
  await page.keyboard.type('\n<img src=x onerror="window.hacked = true"> **Look**');
  await page.shot('editor');
  await audit(page);
  await page.keyboard.press('ControlOrMeta+Enter');
  await note.waitFor();
  const words = 'A ledger that is also a diary.\n<img src=x onerror="window.hacked = true"> **Look**';
  assert.equal(await note.locator('.story-note-text').textContent(), words);
  assert.equal(await page.evaluate(() => window.hacked), undefined);
  assert.equal(await page.evaluate(() => document.activeElement.classList.contains('my-note')), true);
  await audit(page);

  // Edit, delete, and take both back.
  await note.getByRole('button', {name: 'Edit'}).click();
  await editor.locator('textarea').fill('A diary.');
  await editor.getByRole('button', {name: 'Save'}).click();
  await note.getByText('A diary.', {exact: true}).waitFor();
  await note.getByRole('button', {name: 'Delete'}).click();
  await note.waitFor({state: 'detached'});
  await yellow(page, `${depth} ${late}`);
  await undo(page);
  await note.getByText('A diary.', {exact: true}).waitFor();

  // The menu on a highlight.
  await press(page, 'the depth');
  await page.shot('highlight-menu');
  await choose(page, 'Copy');
  await notice(page).getByText('Copied.').waitFor();
  assert.equal(await page.evaluate(() => navigator.clipboard.readText()), depth);
  await press(page, 'the depth');
  await choose(page, 'Edit note');
  assert.equal(await editor.locator('textarea').inputValue(), 'A diary.');
  await page.keyboard.press('Escape');
  await press(page, 'the depth');
  await choose(page, 'Remove');
  await notice(page).getByText('Highlight and note removed.').waitFor();
  await yellow(page, late);
  await undo(page);
  await note.getByText('A diary.', {exact: true}).waitFor();

  // Marking across it, bold words, a link and a list joins the two.
  await select(page, 'morning crossing', {to: 'one passenger asleep.', mouse: false});
  await choose(page, 'Add a note');
  await page.keyboard.type('All of it.');
  await page.keyboard.press('ControlOrMeta+Enter');
  await notice(page).getByText('Joined with a highlight you already had.').waitFor();
  await note.getByText('A diary.\n\nAll of it.', {exact: true}).waitFor();
  const long = 'morning crossing , Ines Vale writes the depth of the water in a ledger that her ' +
    'grandfather began. The numbers are for the harbor office, but the margins are hers. ' +
    'What the margins say Fog until nine, and one passenger asleep.';
  await yellow(page, `${long} ${late}`);
  await undo(page);
  await yellow(page, `${depth} ${late}`);
  await note.getByText('A diary.', {exact: true}).waitFor();

  // N finds the note, and the Notes button hides everything until the next one.
  await page.locator('.reader-scroll').evaluate(scroll => { scroll.scrollTop = 0; });
  await page.keyboard.press('n');
  assert.equal(await page.evaluate(() => document.activeElement.classList.contains('my-note')), true);
  const toggle = page.locator('.story-notes-toggle');
  await toggle.click();
  await yellow(page, '');
  assert.equal(await note.isVisible(), false);
  await page.shot('hidden');
  await select(page, 'three crates of pears'.replace('t', 'T'), {mouse: !touch});
  await choose(page, 'Highlight');
  await yellow(page, `${depth} Three crates of pears ${late}`);
  assert.equal(await toggle.getAttribute('aria-pressed'), 'true');
  assert.equal(await page.locator('.reader-toolbar').evaluate(bar =>
    bar.scrollWidth <= bar.clientWidth), true, `The toolbar fits at ${width}px`);
  await page.shot('reading');

  // From the keyboard, each highlight is a button that opens the menu.
  const handle = page.getByRole('button', {name: 'Your highlight: “Three crates of pears”'});
  await handle.focus();
  await page.keyboard.press('Enter');
  await page.locator('#highlight-actions').waitFor();
  assert.equal(await page.evaluate(() => document.activeElement.ariaLabel), 'Add a note');
  await page.keyboard.press('Escape');
  assert.equal(await handle.evaluate(node => node === document.activeElement), true);
  await page.keyboard.press('Enter');
  await page.keyboard.press('Tab');
  await page.keyboard.press('Tab');
  assert.equal(await page.evaluate(() => document.activeElement.dataset.highlight), 'link');
  await page.keyboard.press('Tab');
  await page.keyboard.press('Enter');
  await yellow(page, `${depth} ${late}`);
  await notice(page).getByText('Highlight removed.').waitFor();

  // Nothing is lost while the database is away.
  await say(page, 'down');
  await select(page, 'The numbers are for the harbor office', {mouse: false});
  await choose(page, 'Highlight');
  await notice(page).getByText("Rill couldn't save that highlight. Try again.").waitFor();
  await yellow(page, `${depth} ${late}`);
  await select(page, 'The numbers are for the harbor office', {mouse: false});
  await choose(page, 'Add a note');
  await page.keyboard.type('Two readers.');
  await page.keyboard.press('ControlOrMeta+Enter');
  await editor.getByText("Not saved. Rill couldn't reach its database. Your text is still here.").waitFor();
  assert.equal(await editor.locator('textarea').inputValue(), 'Two readers.');
  await page.shot('not-saved');
  await audit(page);
  await say(page, 'up');
  await editor.getByRole('button', {name: 'Try again'}).click();
  await note.getByText('Two readers.', {exact: true}).waitFor();

  // Nor when the connection drops while the Reader is writing.
  await select(page, 'On crossing 3 she counted', {mouse: false});
  await choose(page, 'Add a note');
  await page.keyboard.type('She counts, too.');
  await page.evaluate(() => window.Shiny.setInputValue('audit_disconnect', Math.random()));
  await page.waitForFunction(() => window.rillUiAudit().connectionState !== 'connected');
  await page.keyboard.press('ControlOrMeta+Enter');
  await editor.getByText(/Rill isn't connected\. Your text is still here/).waitFor();
  await open(page);
  await editor.waitFor();
  assert.equal(await editor.locator('textarea').inputValue(), 'She counts, too.');
  await editor.getByRole('button', {name: 'Save'}).click();
  await note.getByText('She counts, too.', {exact: true}).waitFor();

  // A correction dropped one paragraph. The rest stay where they are.
  await say(page, 'changed');
  await open(page);
  await yellow(page, `${late} On crossing 3 she counted`);
  const changed = page.locator('.changed-highlights');
  assert.match(await changed.innerText(),
    /This story has changed\. 2 of your highlights aren't in the new text\. Show the copy you highlighted/);
  await page.shot('changed');
  await audit(page);
  await changed.getByRole('button').click();
  await page.getByText('The copy you highlighted', {exact: true}).waitFor();
  await yellow(page, `${depth} The numbers are for the harbor office ${late} On crossing 3 she counted`);
  await page.waitForFunction(() => document.activeElement.closest('#reader-document'));
  assert.equal(await changed.count(), 0);
  await page.shot('older-copy');
  await page.getByRole('button', {name: 'Read the current copy'}).click();
  await changed.waitFor();

  await page.context().close();
  console.log(`${width}: ok`);
}

// What the Reader wrote stays, whatever happens to its highlight.
async function keepsWords(width) {
  const page = await visit(width);
  const editor = page.locator('.my-note-editor');
  const field = editor.locator('textarea');
  const saved = async text => {
    await page.waitForFunction(text => {
      const all = document.getElementById('story-highlights')?.children || [];
      return all.length === 1 && all[0].dataset.note === text;
    }, text);
    await page.locator('.my-note').getByText(text, {exact: true}).waitFor();
    assert.equal(await editor.count(), 0);
  };
  const saves = async text => {
    await editor.getByRole('button', {name: 'Save'}).click();
    await saved(text);
  };
  const loseAnswers = () => page.evaluate(() =>
    window.Shiny.addCustomMessageHandler('rill-highlight-result', _answer => {}));
  const edit = async text => {
    await press(page, 'The numbers are');
    await choose(page, 'Edit note');
    await field.fill(text);
  };

  // Rill saves the note, but the tab reloads before its answer gets there. The
  // next try doesn't get there at all.
  await select(page, 'The numbers are for the harbor office', {mouse: false});
  await choose(page, 'Add a note');
  await loseAnswers();
  await field.fill('First try.');
  await editor.getByRole('button', {name: 'Save'}).click();
  await page.locator('#story-highlights [data-note="First try."]').waitFor({state: 'attached'});
  await open(page);
  assert.equal(await field.inputValue(), 'First try.');
  await say(page, 'down');
  await field.fill('A try that got lost.');
  await editor.getByRole('button', {name: 'Save'}).click();
  await editor.getByText("Not saved. Rill couldn't reach its database.").waitFor();
  await say(page, 'up');
  await field.fill('Second try.');
  await editor.getByRole('button', {name: 'Try again'}).click();
  await saved('Second try.');

  // Going back to the first words counts, when Rill may have saved the others.
  await edit('A change of mind.');
  await loseAnswers();
  await editor.getByRole('button', {name: 'Save'}).click();
  await page.locator('#story-highlights [data-note="A change of mind."]').waitFor({state: 'attached'});
  await page.evaluate(() => window.jQuery(document).trigger('shiny:disconnected.rillHighlights'));
  await editor.getByText(/Your text is still here/).waitFor();
  await field.fill('Second try.');
  await open(page);
  assert.equal(await field.inputValue(), 'Second try.');
  await saves('Second try.');

  // Another highlight takes this one in while its note is open.
  await edit('Third try.');
  await select(page, 'harbor office', {to: 'margins are hers', mouse: false});
  await choose(page, 'Highlight');
  await notice(page).getByText('Joined with a highlight you already had.').waitFor();
  await yellow(page, 'The numbers are for the harbor office, but the margins are hers');
  await quiet(page);
  assert.equal(await field.inputValue(), 'Third try.');
  await saves('Third try.');

  // Taking the join back after another change would lose that one.
  await edit('A newer note.');
  await saves('A newer note.');
  await notice(page).getByRole('button', {name: 'Undo'}).click();
  await notice(page).getByText('Not undone, because that highlight has changed since.').waitFor();
  await page.locator('.my-note').getByText('A newer note.', {exact: true}).waitFor();

  // Removing a highlight can be undone, and so can losing what's in its box.
  await edit('Fourth try.');
  await page.locator('.my-highlight').press('Enter');
  await choose(page, 'Remove');
  await editor.waitFor({state: 'detached'});
  await undo(page);
  assert.equal(await field.inputValue(), 'Fourth try.');
  await saves('Fourth try.');

  // Another device changes the same note while this one does.
  await edit('Fifth try.');
  const other = await visit(width, 'light', page.store);
  await press(other, 'The numbers are');
  await choose(other, 'Edit note');
  await other.locator('.my-note-editor textarea').fill('From my phone.');
  await other.locator('.my-note-editor').getByRole('button', {name: 'Save'}).click();
  await other.locator('.my-note').getByText('From my phone.', {exact: true}).waitFor();
  await other.context().close();
  await saves('From my phone.\n\nFifth try.');
  await edit('Fourth try.');
  await saves('Fourth try.');

  // Joined notes can be longer than one alone, and can still be changed.
  const [one, two] = ['a'.repeat(4000), 'b'.repeat(4000)];
  await edit(one);
  await saves(one);
  await select(page, 'margins are hers', {to: 'What the margins say', mouse: false});
  await choose(page, 'Add a note');
  await field.fill(two);
  await saves(`${one}\n\n${two}`);
  await edit(`${one}\n\n${two} And more.`);
  await editor.getByRole('button', {name: 'Save'}).click();
  await editor.getByText('This note can have 8,002 characters. It has 8,012.').waitFor();
  await field.fill(`${one}\n\nShorter.`);
  await editor.getByRole('button', {name: 'Try again'}).click();
  await saved(`${one}\n\nShorter.`);
  await page.context().close();
  console.log(`${width}: keeps words`);
}

// Rill's own marks look different, and the Reader can mark across them.
async function besideRill() {
  const page = await browser.newPage({viewport: {width: 1760, height: 900}, reducedMotion: 'reduce'});
  page.setDefaultTimeout(Number(process.env.RILL_BROWSER_TIMEOUT || 15000));
  page.on('pageerror', error => errors.push(error.message));
  await page.goto(url);
  await page.getByRole('button', {name: 'Start from this passage'}).first().click();
  await page.locator('.notes-beside .story-note').first().waitFor();
  await quiet(page);
  const [passage, count] = await page.evaluate(() => {
    const range = [...CSS.highlights.get('rill-note')][0];
    const all = document.createRange();
    all.selectNodeContents(range.startContainer.parentElement.closest('p, li'));
    getSelection().removeAllRanges();
    getSelection().addRange(all);
    return [all.toString().replace(/\s+/g, ' ').trim(), CSS.highlights.get('rill-note').size];
  });
  await page.locator('#passage-actions').waitFor();
  await choose(page, 'Add a note');
  await page.keyboard.type('Mine, not the otter\'s.');
  await page.keyboard.press('ControlOrMeta+Enter');
  await page.locator('.my-note').waitFor();
  await yellow(page, passage);
  assert.equal(await page.evaluate(() => CSS.highlights.get('rill-note').size), count);
  // The notes share the margin without covering each other.
  const boxes = await page.locator('.story-note').evaluateAll(notes => notes
    .map(note => note.getBoundingClientRect()).map(({top, bottom}) => [top, bottom])
    .sort(([a], [b]) => a - b));
  boxes.slice(1).forEach(([top], index) => assert.ok(top >= boxes[index][1], 'Notes overlap'));
  // Hiding the notes hides both kinds of mark.
  await page.screenshot({path: new URL('beside-1760.png', output).pathname});
  await page.locator('.story-notes-toggle').click();
  assert.deepEqual(await page.evaluate(() =>
    ['rill-note', 'my-highlight'].map(name => CSS.highlights.has(name))), [false, false]);
  await page.close();
  console.log('beside Rill: ok');
}

async function passageLinks(width) {
  const page = await visit(width, width === 320 ? 'dark' : 'light');
  await select(page, late, {nth: 1, mouse: false});
  await choose(page, 'Highlight');
  await yellow(page, late);
  await quiet(page);
  await press(page, 'ferry is late');
  await choose(page, 'Link to passage');
  const dialog = page.getByRole('dialog', {name:'Link to passage'});
  await dialog.waitFor();
  assert.equal(await dialog.locator('blockquote').textContent(), late);
  await dialog.getByText('Copy link').click();
  await dialog.getByText('Link copied.').waitFor();
  const link = await page.evaluate(() => navigator.clipboard.readText());
  assert.match(link, /^https?:\/\/[^/?#]+\/#passage=[0-9a-f]{64}$/);
  await dialog.locator('summary').click();
  const send = dialog.getByText('Open in Obsidian', {exact:false});
  await dialog.locator('input[placeholder]').fill('My notes & ideas');
  const handoff = new URL(await send.getAttribute('href'));
  assert.equal(handoff.protocol,'obsidian:');
  assert.ok(handoff.search.includes('My%20notes%20%26%20ideas'));
  assert.equal(handoff.searchParams.get('link'),link);
  assert.equal(handoff.searchParams.get('vault'),'My notes & ideas');
  assert.equal(handoff.searchParams.get('quote'),late);
  assert.equal(handoff.searchParams.has('note'),false);
  // Suppress the OS app launch. The companion returns this same link with
  // written=1 when the writer chooses Open in Rill after adding a citation.
  await send.evaluate(a=>a.addEventListener('click', e=>e.preventDefault(),{once:true}));
  await send.click();
  // A second handoff to another vault must not redirect the first pencil.
  await page.evaluate(() => {
    const preference = Object.keys(localStorage).find(key => key.startsWith('rill-vault:'));
    localStorage.setItem(preference, 'Another vault');
  });
  await page.shot('passage-link');
  await dialog.getByText('Done').click();
  await press(page, 'ferry is late');
  await choose(page, 'Remove');
  await yellow(page,'');
  await quiet(page);
  await say(page, 'changed');
  const address = new URL(link);
  address.searchParams.set('highlights',page.store);
  // A saved record can resolve to the right copy without the cited occurrence.
  const stale = await page.context().newPage();
  await stale.addInitScript(() => {
    document.addEventListener('rill:passage', event => {
      event.detail.occurrence = 3;
    }, {once: true});
  });
  await stale.goto(address.href + '&written=1');
  const problem = stale.getByRole('dialog', {name:'Passage unavailable'});
  await problem.waitFor();
  assert.match(await problem.innerText(), /saved copy/);
  assert.equal(await stale.evaluate(() => CSS.highlights.has('rill-passage')), false);
  assert.equal(await stale.locator('#passage-returns a').count(), 0);
  await problem.getByRole('button', {name:'Retry lookup'}).press('Enter');
  await expectPassageFocus(stale);
  assert.equal(stale.url(), address.href);
  await stale.close();
  await page.goto('about:blank');
  await page.goto(address.href + '&written=1');
  await expectPassageFocus(page);
  assert.equal(await page.evaluate(() => {
    const range = [...CSS.highlights.get('rill-passage')][0];
    const target = window.rillFindPassage(range.toString(), 2);
    return target && range.compareBoundaryPoints(Range.START_TO_START, target);
  }), 0);
  assert.equal(page.url(), address.href);
  const pencil = page.getByRole('link', {name: /Open in Obsidian/});
  await pencil.waitFor();
  const back = new URL(await pencil.getAttribute('href'));
  assert.equal(back.searchParams.get('mode'),'open');
  assert.equal(back.searchParams.get('link'),link);
  assert.equal(back.searchParams.get('vault'),'My notes & ideas');
  assert.equal(back.searchParams.has('quote'),false);
  await page.locator('#passage-returns button').click();
  await pencil.waitFor({state:'hidden'});
  await page.goto('about:blank');
  await page.goto(url + '/#passage=' + 'ab'.repeat(32));
  const recovery = page.getByRole('dialog', {name:'Passage unavailable'});
  await recovery.getByRole('button', {name:'Retry lookup'}).waitFor();
  assert.match(await recovery.innerText(), /Library/);
  await page.keyboard.press('Escape');
  await recovery.waitFor({state:'hidden'});
  await page.goto('about:blank');
  await page.goto(url + '/#passage=broken');
  await recovery.getByText(/incomplete/).waitFor();
  assert.equal(await recovery.getByText('Retry lookup').count(), 0);
  await page.close();
  console.log('passage links at ' + width + ': ok');
}
async function expectPassageFocus(page) {
  await page.waitForFunction(() => CSS.highlights.has('rill-passage'));
  await quiet(page);
  // Include the deferred toolbar and story focus recovery, not just first paint.
  await page.waitForTimeout(500);
  assert.ok(await page.evaluate(() => {
    const mark = [...CSS.highlights.get('rill-passage')][0];
    const pane = document.querySelector('.reader-scroll').getBoundingClientRect();
    const line = mark.getBoundingClientRect();
    return document.activeElement.closest('#reader-document') &&
      document.activeElement.contains(mark.startContainer) &&
      line.top >= pane.top && line.bottom <= pane.bottom;
  }), 'The exact passage stays in view and owns keyboard focus');
}
async function browserNotes(width) {
  const page = await visit(width, 'light', 'notes-' + width + '-' + process.pid);
  // A separate origin, with no network request or dependency on a live vault.
  await page.context().route('https://notes.example.test/**', route =>
    route.fulfill({contentType: 'text/html', body: '<title>Notes</title>'}));
  await select(page, late, {nth: 1, mouse: false});
  await choose(page, 'Highlight');
  await yellow(page, late);
  await quiet(page);
  await press(page, 'ferry is late');
  await choose(page, 'Link to passage');
  const dialog = page.locator('#passage-link');
  const link = await dialog.locator('input[readonly]').inputValue();
  const id = new URL(link).hash.slice('#passage='.length);
  const open = dialog.locator('.notes-web');
  assert.equal(await open.getAttribute('aria-label'), 'Open in Notes (opens in a new tab)');
  await dialog.evaluate(el => { el.style.fontSize = '1.25rem'; });
  assert.ok(await dialog.evaluate(el => {
    const [a, b] = [...el.querySelectorAll('.notes-destinations a')].map(x => x.getBoundingClientRect());
    return el.scrollWidth <= el.clientWidth && a.height >= 44 && b.height >= 44 &&
      (b.top - a.bottom >= 8 || b.left - a.right >= 8);
  }));
  const dest = new URL(await open.getAttribute('href'));
  assert.equal(dest.href, 'https://notes.example.test/?vault=Example+notes#rill-write=' + id);
  assert.ok(await dialog.locator('.notes-app').isVisible());
  const readingLine = () => page.evaluate(quote =>
    window.rillFindPassage(quote, 2).getBoundingClientRect().top, late);
  const before = await readingLine();
  await page.evaluate(() => {
    const open = window.open;
    window.open = () => { window.open = open; return null; };
  });
  await open.press('Enter');
  await dialog.getByText('Allow pop-ups for Notes, or copy the passage link.').waitFor();
  const loading = page.waitForEvent('popup');
  await open.click();
  const tab = await loading;
  await tab.waitForURL(dest.href);
  await tab.evaluate(({origin, id}) => {
    window.onmessage = e => { window.excerpt = e.data; };
    opener.postMessage({type:'rill-written', id}, origin);
    opener.postMessage({type:'rill-ready', id:'wrong'}, origin);
    opener.postMessage({type:'rill-ready', id}, origin);
  }, {origin: new URL(url).origin, id});
  const details = await (await tab.waitForFunction(() => window.excerpt)).jsonValue();
  assert.equal(details.id, id);
  assert.equal(details.type, 'rill-excerpt');
  assert.equal(details.details.link, link);
  assert.equal(details.details.quote, late);
  assert.equal(details.details.vault, undefined);
  await dialog.getByText('Passage sent to Notes.').waitFor();
  const pencil = page.locator('#passage-returns a');
  assert.equal(await pencil.count(), 0);
  await tab.evaluate(({origin, id}) =>
    opener.postMessage({type:'rill-written', id}, origin), {origin: new URL(url).origin, id});
  await dialog.getByText('Linked in Notes.').waitFor();
  await dialog.getByText('Done').click();
  await quiet(page);
  assert.ok(Math.abs(await readingLine() - before) < 2, 'The original reading position survives the handoff');
  assert.ok((await pencil.boundingBox()).height >= 44);
  const notesReturn = dest.href.replace('rill-write=', 'rill-open=');
  assert.equal(await pencil.getAttribute('href'), notesReturn);
  await tab.close();

  // Choosing a different destination only changes the order of future launches.
  // Neither dismissing the handoff nor citing a second passage moves the first.
  await select(page, depth, {mouse: false});
  await choose(page, 'Highlight');
  await yellow(page, depth + ' ' + late);
  await quiet(page);
  const other = page.locator('.my-highlight', {hasText: depth});
  await other.press('Enter');
  await choose(page, 'Link to passage');
  const appLink = new URL(await dialog.locator('input[readonly]').inputValue());
  await dialog.locator('summary').click();
  await dialog.locator('input[placeholder]').fill('Desktop only');
  const app = dialog.locator('.notes-app');
  await app.evaluate(a => a.addEventListener('click', e => e.preventDefault(), {once:true}));
  await app.click();
  await dialog.getByText('Done').click();
  assert.equal(await pencil.getAttribute('href'), notesReturn);

  const back = await page.context().newPage();
  appLink.searchParams.set('highlights', page.store);
  await back.goto(appLink.href + '&written=1');
  const desktop = page.locator('#passage-returns a[href^="obsidian:"]');
  const appReturn = new URL(await desktop.getAttribute('href'));
  assert.equal(appReturn.searchParams.get('vault'), 'Desktop only');
  assert.equal(new URL(appReturn.searchParams.get('link')).hash, appLink.hash);
  await back.close();
  await other.press('Enter');
  await choose(page, 'Link to passage');
  await dialog.locator('.notes-app:first-child').waitFor();
  const dismiss = page.waitForEvent('popup');
  await open.click();
  await (await dismiss).close();
  await dialog.getByText('Done').click();
  assert.deepEqual(await pencil.evaluateAll(links => links.map(a => a.href).sort()),
    [notesReturn, appReturn.href].sort());
  await page.close();
  console.log('browser Notes at ' + width + ': ok');
}
try {
  for (const width of only || [320, 1440]) {
    await passageLinks(width);
    await browserNotes(width);
  }
  if (!process.env.PASSAGES_ONLY) {
    for (const width of only || [390, 1440, 320]) await highlights(width);
    for (const width of only || [390, 1440]) await keepsWords(width);
    await besideRill();
  }
  assert.deepEqual(errors, []);
  console.log('highlights: ok');
} finally {
  await browser.close();
}
