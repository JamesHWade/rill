// Run manually. Only reads generated Markdown in a fresh temporary directory.
const assert = require("node:assert/strict");
const fs = require("node:fs");
const os = require("node:os");
const path = require("node:path");
const source = fs.readFileSync(require.resolve("../main.js"), "utf8");
const Stub = class {};
const Plugin = new Function("require", "module", source + "\nreturn module.exports")(
  () => ({
    Plugin: Stub,
    PluginSettingTab: Stub,
    Modal: Stub,
    ItemView: Stub,
    FuzzySuggestModal: Stub,
  }),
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
  });
  const times = [];
  for (let n = 0; n < 5; n++) {
    const start = performance.now();
    assert.equal(await plugin.find("ab".repeat(32)), undefined);
    times.push(performance.now() - start);
  }
  assert.equal(reads, count * times.length);
  times.sort((a, b) => a - b);
  console.log({
    files: count,
    readsPerLookup: reads / times.length,
    peak,
    medianMs: Math.round(times[2]),
  });
}

const directory = fs.mkdtempSync(path.join(os.tmpdir(), "rill-lab-"));
measure(directory, 1000).finally(() => fs.rmSync(directory, { recursive: true, force: true }));
