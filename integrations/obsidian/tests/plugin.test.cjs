const assert = require("node:assert/strict");
const test = require("node:test");
const fs = require("node:fs");
const Plugin = class {};
const types = {
  Plugin,
  Notice: class {},
  PluginSettingTab: Plugin,
  Modal: Plugin,
  ItemView: Plugin,
  FuzzySuggestModal: Plugin,
};
const source = fs.readFileSync(require.resolve("../main.js"), "utf8");
const clipboard = {};
const launches = [];
const api = new Function(
  "navigator",
  "window",
  "require",
  "module",
  source +
    "\nreturn {readerBase,parseRequest,related,insertion,append,paragraph,citations,previewContext,copyQuestion,RillPassages}",
)(
  { clipboard },
  { open: (...args) => launches.push(args) },
  (name) => {
    assert.equal(name, "obsidian");
    return types;
  },
  {},
);
const base = "https://reader.example.org/";
const id = "a".repeat(64);
const input = {
  link: base + "#passage=" + id,
  source: "https://example.org/story",
  title: "The logbook",
  mode: "write",
};
const request = api.parseRequest(input, base);
const value = api.paragraph("A useful contradiction.", request);

test("only the configured installation can supply a citation", () => {
  for (const s of [
    "javascript:alert(1)",
    "http://news.org",
    "https://user@news.org/",
    "https://host/?token=abc",
  ])
    assert.throws(() => api.readerBase(s));
  assert.equal(api.readerBase("http://localhost:3981"), "http://localhost:3981/");
  for (const link of [
    base + "#passage=bad",
    input.link + "&extra=1",
    "https://other.example/#passage=" + id,
  ])
    assert.throws(() => api.parseRequest({ ...input, link }, base));
  assert.throws(() => api.parseRequest({ ...input, mode: "save" }, base));
  assert.throws(() => api.paragraph("Question\n## Another heading", request));
});
test("insert after the linked paragraph, leaving the next section alone", () => {
  const body = "# Heading\r\n\r\n[[Source]]\r\nMore.\r\n\r\n## Later\r\n";
  const text = api.append(body, api.insertion(body, 2, false), value);
  assert.equal(text, body.replace("More.", "More.\r\n\r\n" + value));
  assert.deepEqual(api.citations(text, base), [
    { id, link: input.link, thought: "A useful contradiction." },
  ]);
  assert.deepEqual(api.citations(text, "https://unrelated/"), []);
  const inbox = "## One question\n\nA thought.\n\n## Next\n";
  assert.equal(
    api.append(inbox, api.insertion(inbox, null, true), value),
    inbox.replace("A thought.", "A thought.\n\n" + value),
  );
});
test("inserting a paragraph keeps the source and its detached block ID together", () => {
  for (const eol of ["\n", "\r\n"]) {
    const source = ["About [[Source]].", "More here.", "", "^existing-observation"].join(eol);
    const next = eol + eol + "Another paragraph." + eol;
    for (const tail of ["", next]) {
      const body = source + tail;
      const at = api.insertion(body, 0, false);
      assert.equal(api.append(body, at, value), source + eol + eol + value + (tail || eol));
    }
    for (const other of ["^not an id", "Another paragraph." + eol + eol + "^another"]) {
      const body = "[[Source]]" + eol + eol + other;
      assert.equal(api.insertion(body, 0, false), "[[Source]]".length);
    }
  }
});
function fixture() {
  const source = { path: "Source.md", basename: "Saved copy", stat: { mtime: 0 } };
  const draft = { path: "Draft.md", basename: "Draft", stat: { mtime: 1 }, text: "My draft." };
  const sourceCache = { frontmatter: { source: input.source + "?ref=one" } };
  const cache = { links: [{ link: "Source", position: { start: { line: 0 } } }] };
  const files = [source, draft];
  const app = {
    vault: {
      getMarkdownFiles: () => files,
      getFileByPath: (path) => files.find((f) => f.path === path),
      read: async (f) => f.text,
      process: async (f, fn) => {
        f.text = fn(f.text);
      },
    },
    metadataCache: {
      getFirstLinkpathDest: (name) => (name === "Source" ? source : null),
      getFileCache: (f) => (f === source ? sourceCache : cache),
    },
  };
  const p = Object.assign(new api.RillPassages(), { app, base, writing: new Set(), recent: new Map() });
  return { app, p, draft, cache, files };
}
test("a source property and a wikilink find a renamed draft without reading the vault bodies", () => {
  const { app, draft } = fixture();
  assert.deepEqual(api.related(app, request), [{ file: draft, line: 0 }]);
  assert.deepEqual(api.related(app, { ...request, source: "" }), []);
});
test("conflicts stop a save, a retry reuses it and a second click cannot race", async () => {
  const { p, draft, cache, files } = fixture();
  const save = (body) => p.save(request, { file: draft }, body, body.length, value);
  await assert.rejects(save("stale"), /changed/);
  const first = save(draft.text);
  await assert.rejects(save(draft.text), /already being saved/);
  await first;
  const text = draft.text;
  draft.path = "Renamed.md";
  assert.equal(await save(text), draft);
  assert.equal(draft.text, text);
  p.recent.clear();
  cache.blocks = { ["rill-" + id]: {} };
  assert.equal(await p.find(id), draft);
  files.push({ ...draft, path: "Second.md" });
  await assert.rejects(p.find(id), /duplicate/);
});
test("a renamed open note is reachable before its block is indexed again", async () => {
  const { p, app, draft } = fixture();
  draft.path = "Moved.md";
  draft.text = value;
  app.workspace = { activeEditor: { file: draft, editor: { getValue: () => draft.text } } };
  assert.equal(await p.find(id), draft);
  assert.equal(await p.find("b".repeat(64)), undefined);
});
test("preview context shows the thought without cutting through a citation", () => {
  assert.equal(api.previewContext(value, 0).after, "A useful contradiction. Source in Rill ↗");
  assert.equal(
    api.previewContext(value, value.length).before,
    "A useful contradiction. Source in Rill ↗",
  );
});
test("wrapped paragraphs and standalone block IDs keep their citations", async () => {
  const { p, draft, cache } = fixture();
  const link = "[Source in Rill](" + input.link + ")";
  const anchor = "^rill-" + id;
  draft.text =
    "# A heading\r\n\r\nOne observation\r\nabout the log. " + link + "\r\n" + anchor + "\r\n";
  cache.blocks = { ["rill-" + id]: {} };
  assert.deepEqual(api.citations(draft.text, base), [
    { id, link: input.link, thought: "One observation about the log." },
  ]);
  assert.equal(await p.find(id), draft);
  assert.deepEqual(api.citations(link + "\n\nUnrelated thought. " + anchor, base), []);
  draft.text = "A short thought. " + link + "\n\n" + anchor;
  assert.equal(await p.find(id), draft);
});
test("only a reviewed selection can reach the clipboard and no private words enter the URL", async () => {
  const copied = [];
  clipboard.writeText = async (value) => copied.push(value);
  await assert.rejects(api.copyQuestion("", "Where?"), /address/);
  await assert.rejects(api.copyQuestion(base, "   "), /400/);
  await assert.rejects(api.copyQuestion(base, "A".repeat(401)), /400/);
  await api.copyQuestion(base, "  Which [[ledger]] had the missing page?  ");
  assert.deepEqual(copied, ["Which [[ledger]] had the missing page?"]);
  assert.deepEqual(launches, [[base + "#question", "_blank", "noopener,noreferrer"]]);
  clipboard.writeText = async () => {
    throw Error("Denied");
  };
  await assert.rejects(api.copyQuestion(base, "Private?"), /Clipboard unavailable/);
  assert.equal(launches.length, 1);
});

test("opening the sidebar and composing a question never shares the paragraph", async () => {
  const { p, draft, app } = fixture();
  draft.extension = "md";
  draft.text = value;
  app.workspace = { getActiveFile: () => draft };
  app.vault.cachedRead = async (file) => file.text;
  const commands = {};
  let makeView;
  Object.assign(p, {
    loadData: async () => ({ base }),
    addSettingTab() {},
    registerView: (_, make) => (makeView = make),
    registerObsidianProtocolHandler() {},
    addCommand: (command) => (commands[command.id] = command),
  });
  const copied = [];
  clipboard.writeText = async (text) => copied.push(text);
  launches.length = 0;
  await p.onload();
  const ui = {};
  const node = () => ({
    empty() {},
    addClass() {},
    focus() {},
    createDiv: node,
    createEl(tag, options) {
      return (ui[options.text || tag] = node());
    },
  });
  // Stand in for the app's modal lifecycle, keeping the real view and controls.
  Plugin.prototype.open = function () {
    this.setTitle = () => {};
    this.contentEl = node();
    this.close = () => this.onClose();
    this.onOpen();
  };
  try {
    const view = Object.assign(makeView({}), { app, contentEl: node() });
    await view.render();
    await ui["Follow a question…"].onclick();
    assert.ok(ui["A useful contradiction."]);
    assert.deepEqual(launches, []);
    assert.deepEqual(copied, []);
    assert.equal(ui["Copy question and open Rill"].disabled, true);
    ui.textarea.value = "Who else checked the record?";
    ui.textarea.oninput();
    await ui["Copy question and open Rill"].onclick();
    await commands["follow-question"].editorCallback({ getSelection: () => "What happened next?" });
    assert.deepEqual(copied, ["Who else checked the record?", "What happened next?"]);
    assert.deepEqual(
      launches.map((args) => args[0]),
      [base + "#question", base + "#question"],
    );
    assert.equal(draft.text, value);
  } finally {
    delete Plugin.prototype.open;
  }
});
