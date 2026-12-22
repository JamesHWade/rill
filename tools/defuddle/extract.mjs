// Turns a page that Rill already fetched into Markdown with front matter.
// Usage: extract <html file> <page URL>
import { readFile } from "node:fs/promises";
import { Defuddle } from "./node_modules/defuddle/dist/node.js";
import { buildFrontmatter } from "./node_modules/defuddle/dist/frontmatter.js";
import { parseLinkedomHTML } from "./node_modules/defuddle/dist/utils/linkedom-compat.js";

async function extract(file, url) {
  const page = parseLinkedomHTML(await readFile(file, "utf8"), url);
  const result = await Defuddle(page, url, { markdown: true });
  process.stdout.write(buildFrontmatter(result, url) + result.content);
}

extract(...process.argv.slice(2)).catch((error) => {
  console.error("Error:", error instanceof Error ? error.message : "Unknown error");
  process.exitCode = 1;
});
