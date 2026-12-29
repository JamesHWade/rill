// Run manually. Uses only generated Markdown in a fresh temporary directory.
const assert = require("node:assert/strict");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");
const source = fs.readFileSync(require.resolve("../main.js"), "utf8");
const Stub = class {};
const Plugin = new Function("require", "module", "navigator", source + "\nreturn module.exports")(
  () => ({
    Plugin: Stub,
    PluginSettingTab: Stub,
    Modal: Stub,
    ItemView: Stub,
    FuzzySuggestModal: Stub,
  }),
  {},
  {},
);

async function measure(directory, count) {
  const files = Array.from({ length: count }, (_, i) => {
    const name = path.join(directory, i + ".md");
    fs.writeFileSync(name, ("Lab note " + i).padEnd(4096, "."));
    return { path: name, stat: fs.statSync(name) };
  });
  let reads = 0,
    active = 0,
    peak = 0;
  const vault = {
    getMarkdownFiles: () => files,
    async read(file) {
      reads++;
      peak = Math.max(peak, ++active);
      const text = await fs.promises.readFile(file.path, "utf8");
      active--;
      return text;
    },
  };
  const plugin = Object.assign(new Plugin(), {
    app: { vault, metadataCache: { initialized: true } },
    base: "https://reader.example/",
    writing: new Set(),
    strip: { isConnected: true },
  });
  const id = "ab".repeat(32);
  const file = files[0];
  const original = fs.readFileSync(file.path, "utf8");
  let text;
  const editor = {
    getValue: () => text,
    getCursor: () => ({ line: 0, ch: 0 }),
    replaceRange: (s) => (text += s),
    focus() {},
    setCursor() {},
  };
  const view = {
    file,
    editor,
    getMode: () => "source",
    save: () => fs.promises.writeFile(file.path, text),
  };
  plugin.app.workspace = { activeEditor: view, getActiveFile: () => file };
  const lookups = [],
    adds = [];
  for (let n = 0; n < 5; n++) {
    text = original;
    fs.writeFileSync(file.path, text);
    const start = performance.now();
    assert.equal(await plugin.find(id), undefined);
    const found = performance.now();
    lookups.push(found - start);
    await plugin.cite({ id, link: plugin.base + "#passage=" + id }, view, file, plugin.strip);
    adds.push(performance.now() - found);
    assert.ok(text.endsWith("^rill-" + id));
  }
  assert.equal(reads, count * 3 * lookups.length);
  const median = (times) => Math.round(times.sort((a, b) => a - b)[2]);
  console.log({
    files: count,
    readsPerLookupAndAdd: reads / lookups.length,
    peak,
    medianLookupMs: median(lookups),
    medianAddMs: median(adds),
  });
}

const directory = fs.mkdtempSync(path.join(os.tmpdir(), "rill-lab-"));
measure(directory, 1000).finally(() => fs.rmSync(directory, { recursive: true, force: true }));
