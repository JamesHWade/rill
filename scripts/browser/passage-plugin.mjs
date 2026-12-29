import assert from 'node:assert/strict';
import fs from 'node:fs/promises';
import { chromium } from 'playwright';

// Exercise the distributable itself. The Obsidian host, sign-in and vault are
// synthetic. No local profile, API key, clipboard or network access is needed.
const plugin = new URL('../../integrations/obsidian/', import.meta.url);
const source = await fs.readFile(new URL('main.js', plugin), 'utf8');
const css = await fs.readFile(new URL('styles.css', plugin), 'utf8');
const handoff = await fs.readFile(new URL('../../inst/app/www/obsidian.js', import.meta.url), 'utf8');
const base = 'https://reader.example.test/library/';
const id = 'ab'.repeat(32);
const link = base + '#passage=' + id;
const notes = 'https://notes.example.test/?vault=Lab';
const browser = await chromium.launch({ channel: 'chrome', headless: true });

async function lab({ base, source, css }) {
  document.head.appendChild(document.createElement('style')).textContent = css;
  Object.assign(HTMLElement.prototype, {
    createEl(tag, { text, cls, href, attr } = {}) {
      const el = document.createElement(tag);
      if (text) el.textContent = text;
      if (href) el.href = href;
      if (cls) el.className = cls;
      for (const [key, value] of Object.entries(attr || {})) el.setAttribute(key, value);
      this.append(el);
      return el;
    },
    createDiv(options) {
      return this.createEl('div', options);
    },
    addClass(name) {
      this.classList.add(name);
    },
    empty() {
      this.replaceChildren();
    },
  });
  const file = { path: 'Idea.md', basename: 'Idea', extension: 'md', stat: { mtime: 0 }, text: 'A thought.' };
  const pane = document.body.createDiv();
  const field = pane.createEl('textarea');
  field.value = file.text;
  const editor = {
    getValue: () => field.value,
    getCursor: () => ({ line: 0, ch: field.selectionStart }),
    setCursor: ({ ch }) => field.setSelectionRange(ch, ch),
    focus: () => field.focus(),
    scrollIntoView: () => field.scrollIntoView({ block: 'nearest' }),
    replaceRange: (s, { ch }) => field.setRangeText(s, ch, ch),
  };
  const view = {
    file,
    editor,
    containerEl: pane,
    contentEl: field,
    getMode: () => 'source',
    save: async () => {
      file.text = field.value;
    },
  };
  const app = {
    vault: {
      getName: () => 'Lab',
      on() {},
      getMarkdownFiles: () => [file],
      getFileByPath: () => null,
      read: async (note) => note.text,
    },
    metadataCache: { initialized: true, getFileCache: () => ({}) },
    workspace: {
      on() {},
      offref() {},
      getActiveFile: () => file,
      activeEditor: view,
      getLeavesOfType: () => [{ view }],
      revealLeaf: async () => {},
      onLayoutReady: (fn) => {
        window.ready = fn;
      },
    },
  };
  class Plugin {
    loadData() {
      return { base };
    }
    registerDomEvent(target, ...args) {
      target.addEventListener(...args);
    }
    registerEvent() {}
    addSettingTab() {}
    registerView() {}
    addCommand() {}
    registerObsidianProtocolHandler(name, fn) {
      window.protocol = fn;
    }
  }
  class Modal {
    constructor(app) {
      this.app = app;
    }
    setTitle(text) {
      this.contentEl.createEl('h2', { text });
    }
    open() {
      this.containerEl = this.contentEl = document.body.createDiv();
      this.onOpen();
    }
    close() {
      this.containerEl.remove();
    }
  }
  class FuzzySuggestModal extends Modal {
    setPlaceholder() {}
    onOpen() {
      const row = this.containerEl.createDiv();
      this.inputEl = row.createEl('input');
      row.createEl('button', { text: 'Choose note' }).onclick = () => {
        this.onChooseItem(this.getItems()[0]);
        this.close();
      };
    }
  }
  const obsidian = {
    Plugin,
    Modal,
    FuzzySuggestModal,
    PluginSettingTab: Plugin,
    ItemView: Plugin,
    Notice: class {
      constructor(message) {
        document.body.createEl('p', { text: message });
      }
    },
  };
  const Passages = new Function('require', 'module', source + '\nreturn module.exports')(() => obsidian, {});
  window.passages = Object.assign(new Passages(), { app });
  await passages.onload();
  if (window.ready) await ready();
}

async function profile(width, desktop) {
  const context = await browser.newContext({ viewport: { width, height: 820 }, hasTouch: width < 768 });
  const errors = [];
  context.on('page', (p) => p.on('pageerror', (e) => errors.push(e.message)));
  const host =
    '<style>:root{font-size:20px;--font-ui-small:18px;--font-interface:Arial;--size-4-3:12px;--size-4-4:16px;--text-accent:navy}*{box-sizing:border-box}button{font:inherit}textarea{width:100%}</style><body></body>';
  await context.route('**/*', (route) => route.fulfill({ contentType: 'text/html', body: host }));
  const reader = await context.newPage();
  const launch = { link, mode: 'write', title: 'The logbook', quote: 'The ferry was late.' };
  let page;
  if (desktop) {
    page = await context.newPage();
    await page.goto('data:text/html,' + encodeURIComponent(host));
    await page.evaluate(lab, { base, source, css });
    await page.evaluate((input) => {
      protocol(input);
      return ready();
    }, launch);
  } else {
    await reader.goto(base);
    await reader.evaluate(() => {
      document.head.insertAdjacentHTML(
        'beforeend',
        '<meta name="rill-notes-base" content="https://notes.example.test/" data-vault="Lab">',
      );
      document.body.innerHTML =
        '<div id="story-highlights" data-reader="Lab" data-document-id="logbook"></div><div id="passage-returns"></div><dialog><span role="status"></span></dialog>';
    });
    await reader.addScriptTag({ content: handoff });
    await reader.evaluate(
      ({ launch, id }) => {
        window.messages = [];
        window.onmessage = ({ data }) => messages.push(data);
        const dialog = document.querySelector('dialog');
        const record = {
          passage_id: id,
          title: launch.title,
          passage: launch.quote,
          reader: 'Lab',
          document_id: 'logbook',
        };
        document.dispatchEvent(
          new CustomEvent('rill:link-dialog', { detail: { dialog, record, link: launch.link } }),
        );
        dialog.showModal();
      },
      { launch, id },
    );
    const popup = reader.waitForEvent('popup');
    await reader.locator('.notes-web').click();
    page = await popup;
    await page.waitForURL(notes + '#rill-write=' + id);
    // The sign-in page has no plugin. Re-entry preserves the original fragment.
    await page.goto('https://signin.example.test/');
    assert.deepEqual(await reader.evaluate(() => messages), []);
    await page.goto(notes + '#rill-write=' + id);
    await page.evaluate(lab, { base, source, css });
    assert.equal(page.url(), notes);
  }
  page.setDefaultTimeout(6000);
  await page.getByText('Choose note').press('Enter');
  const strip = page.locator('.rill-writing');
  await strip
    .locator('blockquote')
    .waitFor()
    .catch(async (e) => {
      console.error(errors, await page.locator('body').innerText());
      throw e;
    });
  assert.equal(await strip.locator('blockquote').innerText(), launch.quote);
  const saved = () => page.evaluate(() => passages.app.workspace.getActiveFile().text);
  assert.equal(await saved(), 'A thought.');
  const add = strip.getByRole('button', { name: 'Add citation' });
  await add.focus();
  assert.ok(
    await strip.evaluate((el) => {
      const controls = [...el.querySelectorAll('button')].map((b) => b.getBoundingClientRect());
      return (
        el.scrollWidth <= el.clientWidth &&
        controls.every(
          (r, i) => !i || Math.max(r.top - controls[i - 1].bottom, r.left - controls[i - 1].right) >= 8,
        ) &&
        controls.every((r) => r.height >= 44 && r.width >= 44) &&
        getComputedStyle(document.activeElement).outlineStyle !== 'none'
      );
    }),
  );
  const expected = 'A thought. [Source in Rill](' + link + ') ^rill-' + id;
  if (!desktop && width === 320) {
    await page.evaluate(() => {
      const view = passages.app.workspace.activeEditor;
      window.saveNormally = view.save;
      view.save = async () => {
        throw Error('offline');
      };
    });
    await add.press('Enter');
    const retry = page.getByRole('button', { name: 'Retry lookup' });
    await retry.evaluate((button) => button.onclick());
    assert.equal(await saved(), 'A thought.');
    assert.equal(await page.locator('textarea').inputValue(), expected);
    assert.equal(
      await strip.locator('a[href*="written=1"]').count(),
      0,
      'No return flag for an unsaved citation',
    );
    assert.equal(await strip.getByText('Citation found.').count(), 0);
    assert.deepEqual(await reader.evaluate(() => messages), [{ type: 'rill-ready', id }]);
    assert.equal(await reader.locator('#passage-returns a').count(), 0);
    assert.equal(await reader.getByRole('status').innerText(), 'Passage sent to Notes.');
    await page.getByText('Current vault: Lab').waitFor();
    await page.evaluate(() => saveNormally());
    await retry.press('Enter');
    await strip.getByText('Citation found.').waitFor();
  } else {
    await add.press('Enter');
    await strip.getByText('Citation added.').waitFor();
  }
  assert.equal(await saved(), expected);
  const back = strip.getByRole('link', { name: 'Open in Rill (opens in a new tab)' });
  assert.equal(await back.getAttribute('href'), link + '&written=1');
  assert.equal(await back.getAttribute('target'), '_blank');
  if (!desktop) {
    await reader.waitForFunction(() => messages.length === 2);
    assert.equal(await reader.getByRole('status').innerText(), 'Linked in Notes.');
    assert.equal(await reader.locator('#passage-returns a').getAttribute('href'), notes + '#rill-open=' + id);
    assert.deepEqual(await reader.evaluate(() => messages), [
      { type: 'rill-ready', id },
      { type: 'rill-written', id },
    ]);
  }
  await strip.getByText('Done').press('Enter');
  await page.evaluate(
    async ({ link, id, desktop }) => {
      const file = passages.app.workspace.getActiveFile();
      file.path = 'Renamed.md';
      requestAnimationFrame(() => document.querySelector('textarea').setSelectionRange(3, 3));
      if (desktop) {
        protocol({ link, mode: 'open' });
        await ready();
      } else location.hash = 'rill-open=' + id;
    },
    { link, id, desktop },
  );
  await strip.getByText('Citation found.').waitFor();
  assert.equal(
    await page.evaluate(
      () =>
        document.activeElement === document.querySelector('textarea') &&
        document.activeElement.selectionStart === 0,
    ),
    true,
  );
  assert.equal(await saved(), expected);
  assert.equal(await add.count(), 0);
  if (!desktop) {
    const alone = await context.newPage();
    await alone.goto(notes + '#rill-write=' + id);
    await alone.evaluate(lab, { base, source, css });
    assert.equal(await alone.locator('blockquote').count(), 0);
    assert.equal(await alone.locator('.rill-reading-title').getAttribute('href'), link);
    await alone.getByText('Choose note').click();
    await alone.getByText('Add citation').click();
    await alone.getByText('Citation added.').waitFor();
  }
  assert.deepEqual(errors, []);
  await context.close();
  console.log(
    'Lab at ' + width + (desktop ? ' desktop protocol' : ' browser, sign-in and no opener') + ': ok',
  );
}

async function twoTabs() {
  const context = await browser.newContext();
  context.setDefaultTimeout(6000);
  await context.route('**/*', (route) => route.fulfill({ contentType: 'text/html', body: '<body></body>' }));
  const tabs = [];
  for (const name of ['First.md', 'Second.md']) {
    const page = await context.newPage();
    await page.goto(notes + '#rill-write=' + id);
    await page.evaluate(lab, { base, source, css });
    await page.getByText('Choose note').click();
    await page.getByText('Add citation').waitFor();
    await page.evaluate((name) => {
      const { workspace, vault } = passages.app;
      const view = workspace.activeEditor;
      const own = view.file;
      own.path = name;
      const other = { ...own, path: name === 'First.md' ? 'Second.md' : 'First.md' };
      vault.getMarkdownFiles = () => [own, other];
      vault.read = async (file) => localStorage.getItem(file.path) ?? file.text;
      workspace.getActiveFile = () => view.file;
      workspace.getLeaf = () => ({
        view,
        async openFile(file) {
          view.file = file;
          view.contentEl.value = await vault.read(file);
        },
      });
      view.save = async () => {
        if (name === 'First.md')
          await new Promise((resolve) => {
            window.finishSave = resolve;
          });
        localStorage.setItem(name, view.editor.getValue());
      };
    }, name);
    tabs.push(page);
  }
  const [first, second] = tabs;
  await first.getByText('Add citation').click();
  await first.waitForFunction(() => Boolean(window.finishSave));
  await second.getByText('Add citation').click();
  await second.getByText(/Another tab is adding/).waitFor();
  await first.evaluate(() => finishSave());
  await first.getByText('Citation added.').waitFor();
  assert.deepEqual(await first.evaluate(() => Object.keys(localStorage)), ['First.md']);
  assert.equal(await second.locator('textarea').inputValue(), 'A thought.');
  await second.getByText('Retry lookup').click();
  await second.getByText('Citation found.').waitFor();
  assert.equal(await second.evaluate(() => passages.app.workspace.getActiveFile().path), 'First.md');
  assert.deepEqual(await second.evaluate(() => Object.keys(localStorage)), ['First.md']);
  assert.equal(await second.getByText('Add citation').count(), 0);
  await context.close();
  console.log('Lab concurrent tabs: ok');
}

try {
  await twoTabs();
  for (const width of [320, 1440]) {
    await profile(width, false);
    await profile(width, true);
  }
} finally {
  await browser.close();
}
