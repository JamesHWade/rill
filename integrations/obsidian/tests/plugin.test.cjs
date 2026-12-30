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
    "\nreturn {readerBase,previousAddresses,parseRequest,related,insertion,citationEdit,citations,browserRequest,copyQuestion,RillPassages}",
)(
  { clipboard },
  { open: (...args) => launches.push(args), requestAnimationFrame: queueMicrotask },
  (name) => {
    assert.equal(name, "obsidian");
    return types;
  },
  {},
);
const base = "https://reader.example.org/";
const id = "ab".repeat(32);
const input = {
  link: base + "#passage=" + id,
  source: "https://example.org/story",
  title: "The logbook",
  mode: "write",
};
const request = api.parseRequest(input, base);
const thought = "A useful contradiction.";
const value = thought + api.citationEdit(thought, 0, request).text;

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
});
test("old addresses identify a paragraph without changing its Markdown or receiving new links", async () => {
  const { p, draft } = fixture();
  const next = "https://new.example.org/private/reader/";
  const previous = api.previousAddresses([base, base, next, next + "before/"], next);
  assert.deepEqual(previous, [base, next + "before/"]);
  draft.text = value;
  draft.path = "Renamed.md";
  p.base = next;
  await assert.rejects(p.find(id), /edited/);
  p.previous = previous;
  const canonical = next + "#passage=" + id;
  assert.equal(await p.find(id), draft);
  assert.deepEqual(api.citations(value, next, previous), [{ id, link: canonical, thought }]);
  const old = api.parseRequest(input, next, previous);
  assert.equal(old.link, canonical);
  const earlierPath = value.replace(base, next + "before/");
  assert.deepEqual(api.citations(earlierPath, next, previous), [{ id, link: canonical, thought }]);
  assert.ok(api.citationEdit(thought, 0, old).text.includes(canonical));
  assert.equal(draft.text, value);
  for (const other of [
    "https://reader.example.org.other.org/",
    base + "wrong/",
    next + "before",
    next + "before/child/",
    next + "before/../",
    next + "?alias=yes",
    "https://user@reader.example.org/",
  ]) {
    const link = other + "#passage=" + id;
    assert.throws(() => api.parseRequest({ ...input, link }, next, previous));
    assert.deepEqual(api.citations(value.replace(input.link, link), next, previous), []);
  }
  for (const bad of [
    "https://*.example.org/",
    base + "?",
    base + "#",
    base + "../other",
    base + "%2e%2E/",
    base + "%2F",
    "https:example.org",
    "http://example.org/",
    null,
  ]) {
    assert.throws(() => api.previousAddresses([base, bad], next));
  }
  assert.throws(() => api.previousAddresses(base, next));
});

test("cite the whole paragraph at the cursor and leave neighboring text alone", () => {
  const body = "# Heading\r\n\r\n[[Source]]\r\nMore.\r\n\r\n## Later\r\n";
  const edit = api.citationEdit(body, 2, request);
  assert.deepEqual(edit.at, { line: 3, ch: 5 });
  const offset = api.insertion(body, 2, false);
  const text = body.slice(0, offset) + edit.text + body.slice(offset);
  assert.equal(text, body.replace("More.", "More." + edit.text));
  assert.deepEqual(api.citations(text, base), [
    { id, link: input.link, thought: "[[Source]] More." },
  ]);
  assert.deepEqual(api.citations(text, "https://unrelated/"), []);
  const inbox = "## One question\n\nA thought.\n\n## Next\n";
  assert.equal(api.insertion(inbox, null, true), inbox.indexOf(".") + 1);
});
test("a thematic break ends a paragraph in both directions", async () => {
  for (const rule of ["***", "___", "  ****  ", "* * *", "_\t_ _", "- - -"]) {
    for (const eol of ["\n", "\r\n"]) {
      const body = ["First", "paragraph.", rule, "Second", "paragraph."].join(eol);
      const edit = api.citationEdit(body, 0, request);
      assert.deepEqual(edit.at, { line: 1, ch: 10 }, rule);
      assert.throws(() => api.citationEdit(body, 2, request), /paragraph/, rule);
      assert.equal(api.insertion(body, 0, false), body.indexOf(rule) - eol.length);
      assert.equal(api.citations(body + edit.text, base)[0].thought, "Second paragraph.");
    }
  }
  assert.equal(api.citationEdit("A line\n***emphasis***", 0, request).at.line, 1);
  const { p, draft, app } = fixture();
  const buffer = "Before.\n***\nMy thought.\n" + value;
  let position;
  app.workspace = {
    getActiveFile: () => draft,
    activeEditor: {
      file: draft,
      editor: {
        focus() {},
        getValue: () => buffer,
        setCursor: (pos) => (position = pos),
        scrollIntoView() {},
      },
    },
  };
  await p.openBlock(draft, id, app.workspace.activeEditor);
  assert.deepEqual(position, { line: 2, ch: 0 });
});
test("reject a Setext heading from either its title or its underline", () => {
  for (const underline of ["=======", "=", "  ===\t", "-", "--", "---", " ----- "]) {
    const body = ["Title", "continued", underline, "Prose."].join("\r\n");
    for (const line of [0, 1, 2])
      assert.throws(() => api.citationEdit(body, line, request), /paragraph/, underline);
    const edit = api.citationEdit(body, 3, request);
    assert.equal(api.citations(body + edit.text, base)[0].thought, "Prose.");
  }
});

test("Retry lookup stays in Lab and never changes open into write", async () => {
  const { p, app, draft } = fixture();
  const ui = {};
  let opened,
    notified = 0;
  Plugin.prototype.open = function () {
    this.app = app;
    this.setTitle = () => {};
    this.close = () => {};
    this.contentEl = {
      addClass() {},
      createDiv() {
        return this;
      },
      createEl(tag, { text }) {
        return (ui[text] = { focus() {} });
      },
    };
    this.onOpen();
  };
  try {
    p.writeInNote = async (req, { file, found }) => {
      assert.equal(found, true);
      opened = file;
      req.notify();
    };
    app.metadataCache.initialized = false;
    await p.receive({ ...input, mode: "open" }, () => notified++);
    assert.ok(ui["Current vault: Lab"]);
    app.metadataCache.initialized = true;
    await ui["Retry lookup"].onclick();
    assert.ok(ui["No matching paragraph. Check the vault and the block ID."]);
    assert.equal(notified, 0);
    draft.text = value;
    await ui["Retry lookup"].onclick();
    assert.equal(opened, draft);
    assert.equal(notified, 1);
    assert.equal(draft.text, value);
  } finally {
    delete Plugin.prototype.open;
  }
});
test("leave frontmatter, special blocks and existing anchors intact", () => {
  for (const [text, line = 0] of [
    ["# Heading"],
    [""],
    ["> quoted"],
    ["- list"],
    ["    indented"],
    ["$$\nx\n$$", 1],
    ["~~~r\nx\n~~~", 1],
    ["---\ntitle: example\n---", 1],
    ["Paragraph. ^old"],
    ["Paragraph.\n\n^old"],
    [value],
  ])
    assert.throws(() => api.citationEdit(text, line, request));
});
test("positioning the cursor keeps the source and its detached block ID together", () => {
  for (const eol of ["\n", "\r\n"]) {
    const source = ["About [[Source]].", "More here.", "", "^existing-observation"].join(eol);
    const next = eol + eol + "Another paragraph." + eol;
    for (const tail of ["", next]) {
      const body = source + tail;
      const at = api.insertion(body, 0, false);
      assert.equal(at, source.length);
    }
    for (const other of ["^not an id", "Another paragraph." + eol + eol + "^another"]) {
      const body = "[[Source]]" + eol + eol + other;
      assert.equal(api.insertion(body, 0, false), "[[Source]]".length);
    }
  }
});
function fixture() {
  const source = { path: "Source.md", basename: "Saved copy", stat: { mtime: 0 }, text: "" };
  const draft = { path: "Draft.md", basename: "Draft", stat: { mtime: 1 }, text: "My draft." };
  const sourceCache = { frontmatter: { source: input.source + "?ref=one" } };
  const cache = { links: [{ link: "Source", position: { start: { line: 0 } } }] };
  const files = [source, draft];
  const app = {
    vault: {
      getName: () => "Lab",
      on() {},
      getMarkdownFiles: () => files,
      getFileByPath: (path) => files.find((f) => f.path === path),
      read: async (f) => f.text,
    },
    metadataCache: {
      initialized: true,
      getFirstLinkpathDest: (name) => (name === "Source" ? source : null),
      getFileCache: (f) => (f === source ? sourceCache : cache),
    },
  };
  const p = Object.assign(new api.RillPassages(), { app, base, writing: new Set() });
  return { app, p, draft, cache, files };
}
test("a source property and a wikilink find a renamed draft without reading the vault bodies", () => {
  const { app, draft } = fixture();
  assert.deepEqual(api.related(app, request), [{ file: draft, line: 0 }]);
  assert.deepEqual(api.related(app, { ...request, source: "" }), []);
});
test("edits in flight, double clicks and stale tabs cannot add a second citation", async () => {
  const { p, app, draft, cache, files } = fixture();
  let text = thought,
    cursor = { line: 0, ch: 1 };
  const editor = {
    getValue: () => text,
    getCursor: () => cursor,
    setCursor: (pos) => (cursor = pos),
    replaceRange: (insert, pos) => (text = text.slice(0, pos.ch) + insert + text.slice(pos.ch)),
    focus() {},
  };
  const view = {
    file: draft,
    editor,
    getMode: () => "source",
    save: async () => {
      draft.text = text;
    },
  };
  app.workspace = { activeEditor: view, getActiveFile: () => view.file };
  const strip = (p.strip = { isConnected: true });
  const save = () => p.cite(request, view, draft, strip);
  const stale = save();
  text += "More.";
  await assert.rejects(stale, /changed/);
  text = thought;
  const moved = save();
  cursor = { line: 0, ch: 2 };
  await assert.rejects(moved, /changed/);
  strip.isConnected = false;
  await assert.rejects(save(), /changed/);
  strip.isConnected = true;
  assert.equal(text, thought);
  const first = save();
  await assert.rejects(save(), /already being added/);
  await first;
  assert.equal(text, value);
  assert.equal(draft.text, value);
  assert.equal(cursor.ch, thought.length);
  draft.path = "Renamed.md";
  await assert.rejects(save(), /already has/);
  assert.equal(await p.find(id), draft);
  text = thought; // Undo before the metadata index sees the citation.
  await assert.rejects(p.find(id), /editor and saved note disagree/);
  text = value;
  cache.blocks = { ["rill-" + id]: {} };
  assert.equal(await p.find(id), draft);
  files.push({ ...draft, path: "Second.md" });
  await assert.rejects(p.find(id), /duplicate/);
});
test("Add citation rechecks a ready index that missed a closed note", async () => {
  const { p, files, draft, app } = fixture();
  const editor = {
    getValue: () => draft.text,
    getCursor: () => ({ line: 0, ch: 0 }),
    replaceRange: (s) => (draft.text += s),
    focus() {},
    setCursor() {},
  };
  const view = { editor, file: draft, getMode: () => "source", save: async () => {} };
  app.workspace = { activeEditor: view, getActiveFile: () => draft };
  const strip = (p.strip = { isConnected: true });
  assert.equal(await p.find(id), undefined);
  files[0].text = value;
  await assert.rejects(p.cite(request, view, draft, strip), /already has/);
  assert.equal(draft.text, "My draft.");
  assert.equal(await p.find(id), files[0]);
});
test("a failed save leaves one editable citation and no confirmation", async () => {
  const { p, app, draft } = fixture();
  let text = thought;
  const editor = {
    getValue: () => text,
    getCursor: () => ({ line: 0, ch: 0 }),
    replaceRange: (s) => (text += s),
    focus() {},
    setCursor() {},
  };
  const view = {
    editor,
    file: draft,
    getMode: () => "source",
    save: async () => {
      throw Error("offline");
    },
  };
  app.workspace = { activeEditor: view, getActiveFile: () => draft };
  const strip = (p.strip = { isConnected: true });
  const add = () => p.cite(request, view, draft, strip);
  await assert.rejects(add(), /confirm the save/);
  await assert.rejects(add(), /editor and saved note disagree/);
  await assert.rejects(p.find(id), /editor and saved note disagree/);
  view.save = async () => {};
  text = thought;
  await assert.rejects(add(), /editor and saved note disagree/);
  assert.equal(draft.text, "My draft.");
  assert.equal(text, value);
  draft.text = value;
  assert.equal(await p.find(id), draft);
});
test("a second copy visible during save blocks confirmation and any further insertion", async () => {
  const { p, app, draft, files } = fixture();
  let text = thought;
  const editor = {
    getValue: () => text,
    getCursor: () => ({ line: 0, ch: 0 }),
    replaceRange: (s) => (text += s),
    focus() {},
    setCursor() {},
  };
  const view = {
    editor,
    file: draft,
    getMode: () => "source",
    save: async () => {
      draft.text = text;
      files[0].text = value;
    },
  };
  app.workspace = { activeEditor: view, getActiveFile: () => draft };
  const strip = (p.strip = { isConnected: true });
  const add = () => p.cite(request, view, draft, strip);
  await assert.rejects(add(), /duplicate/);
  await assert.rejects(add(), /duplicate/);
  assert.equal(text, value);
  assert.equal(files[0].text, value);
});
test("verify other open buffers, conflicting views and unindexed duplicates", async () => {
  const { p, app, files, draft, cache } = fixture();
  const leaf = (text) => ({ view: { file: draft, editor: { getValue: () => text } } });
  const leaves = [leaf(value)];
  app.workspace = { getLeavesOfType: () => leaves };
  await assert.rejects(p.find(id), /editor and saved note disagree/);
  draft.text = value;
  assert.equal(await p.find(id), draft);
  leaves.push(leaf("Unsaved."));
  await assert.rejects(p.find(id), /changed/);
  leaves.pop();
  cache.blocks = { ["rill-" + id]: {} };
  files[0].text = value;
  await assert.rejects(p.find(id), /duplicate/);
  leaves.pop();
  draft.text = "My draft.";
  for (const broken of [
    value + " ^rill-" + id,
    input.link,
    "^rill-" + id,
    value + "\n\n" + value,
  ]) {
    files[0].text = broken;
    await assert.rejects(p.find(id), /edited/);
  }
});
test("a citation in a code example never stands in for the real one", async () => {
  const examples = [
    ["```md", value, "```"],
    ["~~~", value, "~~~"],
    ["````", "```", value, "```", "````"],
    ["```", value, "```js", value, "```"],
    ["- Example", "  ```", "  " + value, "  ```"],
    ["- ```", "  " + value, "  ```"],
    ["-\tExample", "\t- Nested", "\t\t```", "\t\t" + value, "\t\t```"],
    ["- Example", "  ```", "  " + value],
    ["> ```", "> " + value, "> ```"],
    ["> ```", "> " + value],
    ["    " + value],
    ["\t" + value],
    ["Example:", "", "    " + value, "", "    " + value],
    ["- Example", "", "\t\t" + value],
    [">     " + value],
  ];
  for (const eol of ["\n", "\r\n"]) {
    for (const lines of examples) {
      const example = lines.join(eol) + eol + (lines.at(-1).startsWith(">") ? eol : "");
      const { p, files, draft, app } = fixture();
      files[0].text = example;
      assert.equal(await p.find(id), undefined, example);
      assert.deepEqual(api.citations(example, base), []);

      draft.text = value;
      assert.equal(await p.find(id), draft);

      files.shift();
      const body = example + eol + thought;
      const row = body.split("\n").length - 1;
      const { at, text } = api.citationEdit(body, row, request);
      assert.equal(at.line, row);
      draft.text = body + text;
      assert.equal(await p.find(id), draft);
      assert.equal(api.citations(draft.text, base)[0].thought, thought);
      let position;
      const editor = {
        focus() {},
        getValue: () => draft.text,
        setCursor: (pos) => (position = pos),
        scrollIntoView() {},
      };
      app.workspace = { getActiveFile: () => draft, activeEditor: { file: draft, editor } };
      await p.openBlock(draft, id, app.workspace.activeEditor);
      assert.deepEqual(position, { line: row, ch: 0 });
    }
  }
  for (const sample of [
    "```inline``` code",
    "    ```",
    "\t~~~",
    "- Item\n\n      ```",
    ">     ```",
    "- ```\n> Quote",
    "- Item\nwrapped\n    ```",
  ]) {
    const { p, files } = fixture();
    files[0].text = sample + "\n\n" + value;
    assert.equal(await p.find(id), files[0], sample);
  }
  for (const real of ["Wrapped\n    " + value, "- Item\n\n  " + value, "1. Item\n\n\t" + value]) {
    const { p, files } = fixture();
    files[0].text = real;
    assert.equal(await p.find(id), files[0], real);
  }
});
test("inline code and comments hide a citation, and unclosed ones hide nothing", async () => {
  for (const eol of ["\n", "\r\n"]) {
    for (const lines of [
      ["<!--", value, "-->"],
      ["%%", value, "%%"],
      ["<!-- " + value + " -->"],
      ["Before %% " + value + " %% after"],
      ["<!--", "\x60\x60\x60", "", value, "-->"],
      ["- Item", "", "  %%", "  " + value, "  %%"],
      ["Write \x60" + value + "\x60."],
      ["Write \x60\x60a \x60 " + value + "\x60\x60."],
      ["Wrapped \x60code", value + "\x60 ends."],
      ["Wrapped <!-- comment", value + " --> ends."],
    ]) {
      const hidden = lines.join(eol) + eol + eol;
      const { p, files, draft } = fixture();
      files[0].text = hidden;
      assert.equal(await p.find(id), undefined, hidden);
      draft.text = value;
      assert.equal(await p.find(id), draft);
      const { at, text } = api.citationEdit(hidden + thought, lines.length + 1, request);
      assert.deepEqual(at, { line: lines.length + 1, ch: thought.length });
      assert.equal(api.citations(hidden + thought + text, base)[0].thought, thought);
    }
  }
  const comment = "A note. <!-- Check this. -->";
  const edit = api.citationEdit(comment, 0, request);
  assert.deepEqual(edit.at, { line: 0, ch: comment.length });
  const unclosed = [
    "<!--",
    "%%",
    "50%%",
    "Write \x60<!--\x60 or \x60%%\x60.",
    "<!-- Done. -->",
    "An unclosed \x60 backtick",
    "An escaped \\\x60 backtick",
    "\x60\x60\x60\n<!--\n%%\n\x60\x60\x60",
  ].map((start) => start + "\n\n" + value);
  const contained = ["> <!--", "- <!--", "Text <!-- that ends here"].map(
    (start) => start + "\n\n" + value + "\n\n-->",
  );
  for (const note of [...unclosed, ...contained]) {
    const { p, files } = fixture();
    files[0].text = note;
    assert.equal(await p.find(id), files[0], note);
  }
});
test("an incomplete or changing vault cannot establish absence", async () => {
  const { p, app, files, draft } = fixture();
  app.metadataCache.initialized = false;
  await assert.rejects(p.find(id), /indexing/);
  app.metadataCache.initialized = true;
  app.vault.read = async () => {
    throw Error("private path");
  };
  await assert.rejects(p.find(id), /read every note/);
  for (const change of [
    () => draft.stat.mtime++,
    () => files.push({ ...draft, path: "Later.md" }),
    () => (draft.path = "Moved.md"),
    () => (app.workspace = { activeEditor: { file: draft, editor: { getValue: () => value } } }),
  ]) {
    app.vault.read = async (f) => {
      if (f === files[0]) change();
      return f.text;
    };
    await assert.rejects(p.find(id), /changed/);
  }
});
test("a renamed open note is reachable before its block is indexed again", async () => {
  const { p, app, draft } = fixture();
  draft.path = "Moved.md";
  draft.text = value;
  app.workspace = { activeEditor: { file: draft, editor: { getValue: () => draft.text } } };
  assert.equal(await p.find(id), draft);
  assert.equal(await p.find("b".repeat(64)), undefined);
});
test("a browser handoff accepts the exact tab, reader, link and ID, carrying no private prose back", async () => {
  const messages = [];
  const opener = { postMessage: (...args) => messages.push(args) };
  const listeners = {};
  const location = { hash: "#rill-write=" + id, pathname: "/", search: "?vault=test" };
  const win = {
    location,
    opener,
    history: { replaceState: (s, title, url) => assert.equal(url, "/?vault=test") },
    addEventListener: (k, fn) => (listeners[k] = fn),
    removeEventListener: (k) => delete listeners[k],
    setTimeout: (fn) => (listeners.timeout = fn),
    clearTimeout: () => delete listeners.timeout,
  };
  const origin = new URL(base).origin;
  const pending = api.browserRequest(win, base);
  const data = {
    type: "rill-excerpt",
    id,
    details: { ...input, quote: "one", mode: "open", path: "private" },
  };
  const event = { source: opener, origin, data };
  for (const change of [
    { source: {} },
    { origin: "https://other.example" },
    { data: { ...data, id: "b".repeat(64) } },
    { data: { ...data, details: { link: "https://other.example/" } } },
  ])
    listeners.message({ ...event, ...change });
  listeners.message(event);
  const params = await pending;
  assert.equal(params.quote, "one");
  assert.equal(params.mode, "write");
  assert.equal(params.path, undefined);
  assert.deepEqual(listeners, {});
  assert.deepEqual(messages, [[{ type: "rill-ready", id }, origin]]);
  params.notify();
  assert.deepEqual(messages[1], [{ type: "rill-written", id }, origin]);
  const timed = api.browserRequest(win, base);
  listeners.timeout();
  assert.deepEqual(await timed, { link: request.link, mode: "write", title: "Read in Rill" });
  assert.deepEqual(listeners, {});
  opener.postMessage = () => {
    throw Error("Opener is disconnected");
  };
  assert.doesNotThrow(() => params.notify());
  assert.deepEqual(await api.browserRequest(win, base), {
    link: request.link,
    mode: "write",
    title: "Read in Rill",
  });
  assert.deepEqual(listeners, {});
  location.hash = "#rill-open=" + id;
  assert.equal(api.browserRequest(win, base).mode, "open");
  location.hash += "/other";
  assert.equal(api.browserRequest(win, base), undefined);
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
    registerEvent() {},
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
      return (ui[options.text || tag] = {
        ...node(),
        textContent: options.text,
        setAttribute() {},
      });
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
    assert.equal(ui["Copy and open Rill"].disabled, true);
    ui.textarea.value = "Who else checked the record?";
    ui.textarea.oninput();
    await ui["Copy and open Rill"].onclick();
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
