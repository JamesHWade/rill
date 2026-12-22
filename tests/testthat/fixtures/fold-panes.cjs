const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const vm = require("node:vm");
const sourcePath = process.argv[2] ?? path.resolve(__dirname, "../../../inst/app/www/app.js");
const javascript = fs.readFileSync(sourcePath, "utf8").replace(/\r\n/g, "\n");
const extract = pattern => {
  const match = javascript.match(pattern);
  assert.ok(match, `Missing ${pattern}`);
  return match[0];
};
const source = [
  "let panesFoldedForAsk = [];",
  extract(/  const comfortableArticleWidth = .*?;\n/s),
  extract(/  function foldPanesForAsk\(\) \{.*?\n  }\n/s),
  extract(/  function unfoldPanesForAsk\(\) \{.*?\n  }\n/s)
].join("\n");

const widths = { navigation_sidebar: 236, story_sidebar: 372 };

function openAskRill(viewport, startOpen) {
  const open = new Set(startOpen);
  const article = () =>
    viewport - [...open].reduce((sum, id) => sum + (widths[id] || 0), 0);
  const context = vm.createContext({
    Number,
    desktopReaderMode: { matches: viewport >= 768 },
    wideReaderMode: { matches: viewport >= 1100 },
    readerAgentElements: () => ({
      sidebar: { offsetWidth: 380 },
      layout: { getBoundingClientRect: () => ({ width: article() }) }
    }),
    getComputedStyle: () => ({ getPropertyValue: () => "380px" }),
    document: {
      getElementById: id => ({
        getBoundingClientRect: () => ({ width: widths[id] })
      })
    },
    paneExpanded: id => open.has(id),
    setSidebarExpanded: (id, expanded) => {
      if (expanded) open.add(id);
      else open.delete(id);
    }
  });
  vm.runInContext(source, context);
  context.foldPanesForAsk();
  const whileOpen = [...open].sort();
  context.unfoldPanesForAsk();
  return { whileOpen, afterwards: [...open].sort() };
}

const both = ["navigation_sidebar", "story_sidebar"];

assert.deepEqual(openAskRill(1920, both).whileOpen, both, "Everything fits");
assert.deepEqual(openAskRill(1440, both).whileOpen, ["story_sidebar"], "The Library folds first");
assert.deepEqual(openAskRill(1100, both).whileOpen, [], "Then the queue");
assert.deepEqual(openAskRill(820, ["story_sidebar"]).whileOpen, []);
assert.deepEqual(openAskRill(390, both).whileOpen, both, "A phone shows one pane anyway");

for (const viewport of [1920, 1440, 1100]) {
  assert.deepEqual(openAskRill(viewport, both).afterwards, both, "Closing restores the panes");
}
assert.deepEqual(
  openAskRill(1100, ["story_sidebar"]).afterwards,
  ["story_sidebar"],
  "A Library the Reader hid stays hidden"
);
