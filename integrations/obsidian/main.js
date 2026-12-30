// This is the plugin source and the distributable. No bundler or network client.
const {
  Plugin,
  PluginSettingTab,
  Setting,
  Modal,
  Notice,
  ItemView,
  FuzzySuggestModal,
} = require("obsidian");
const VIEW = "rill-passages";
const ID = /^[a-f0-9]{64}$/;

function readerBase(value) {
  const url = new URL(value);
  const loopback = ["localhost", "127.0.0.1", "[::1]"].includes(url.hostname);
  if (
    !(url.protocol === "https:" || (url.protocol === "http:" && loopback)) ||
    url.username ||
    url.password ||
    url.search ||
    url.hash ||
    typeof value !== "string" ||
    !/^https?:\/\/[^/]/i.test(value) ||
    /[()\s<>?#@*\\\u0000-\u001f\u007f]|%(?:2f|5c)|\/(?:\.|%2e){1,2}(?:\/|$)/i.test(value)
  ) {
    throw Error("Use your reader’s HTTPS address without credentials, a query or a fragment.");
  }
  return url.href;
}

// Former addresses only identify old links. They never receive a message,
// an excerpt or a newly generated URL.
function previousAddresses(values, base) {
  if (!Array.isArray(values)) throw Error("Check your previous Rill addresses.");
  return [...new Set(values.map(readerBase))].filter((value) => value !== base);
}

function parseRequest(input, base, previous = []) {
  if (!base) throw Error("Set your reader address in Rill Passages settings first.");
  const url = new URL(input.link);
  const id = url.hash.slice("#passage=".length);
  if (
    !ID.test(id) ||
    ![base, ...previous].some((address) => input.link === address + "#passage=" + id) ||
    !["write", "open"].includes(input.mode)
  ) {
    throw Error("This passage doesn’t match the reader in Rill Passages settings.");
  }
  return {
    id,
    link: base + "#passage=" + id,
    source: sourceKey(input.source),
    title: String(input.title || "Rill").slice(0, 200),
    quote: String(input.quote || "").slice(0, 1000),
    mode: input.mode,
  };
}

function sourceKey(value) {
  try {
    const url = new URL(value);
    if (["http:", "https:"].includes(url.protocol)) return url.origin + url.pathname;
  } catch {
    /* Most notes have no source property. */
  }
  return "";
}

function block(id) {
  return "rill-" + id;
}

// A solid line of dashes directly under text is a Setext heading underline.
// A spaced rule such as "- - -" separates two independent paragraphs.
const setextUnderline = /^ {0,3}(?:=+|-+)[ \t]*\r?$/;

function paragraphLine(line) {
  if (!line.trim() || setextUnderline.test(line)) return false;
  if (
    /^(?: {4}|\t|\s*(?:#{1,6}(?:\s|$)|>|[-*+](?:\s|$)|\d+[.)]\s|~~~|\x60{3}|\||\$\$|\^))/.test(line)
  )
    return false;
  return !/^(?:\*{3,}|_{3,}|-{3,})$/.test(line.replace(/[ \t\r]/g, ""));
}

function paragraphStart(lines, line) {
  while (line > 0 && paragraphLine(lines[line - 1])) line--;
  return line;
}

function paragraphEnd(lines, line) {
  while (line + 1 < lines.length && paragraphLine(lines[line + 1])) line++;
  return line;
}

// Change the markers that make a citation, and keep the length of the text.
function hideCitation(text) {
  return text.replace(/\^(?=rill-)|#(?=passage=)/g, "-");
}

// A citation shown as code is an example, and one in a comment is hidden.
// Keep every line number. Replace a line of block code with an empty heading,
// which ends a paragraph, and hide only the markers elsewhere.
// Follow quotes, list items and wrapped paragraphs as Markdown does, because
// they decide which lines are code and where a fence or comment ends.
function visibleText(text) {
  const opener = /^ {0,3}(?:> ?|(?:[-*+]|\d{1,9}[.)]) {1,4}(?=\S))/;
  const fenced = /^ {0,3}(\x60{3,}(?!.*\x60)|~{3,})/;
  const single = /^ {0,3}(?:#{1,6}(?: |$)|([-*_])(?: *\1){2,}$)/;
  const remark = /^ {0,3}<!--/;
  const inline =
    /\\[^]|<!--[^]*?-->|%%[^]*?%%|(\x60+)(?!\x60)[^]*?[^\x60]\1(?!\x60)|\x60+|%%/g;
  // Each open quote is 0. Each open list item is the width of its marker.
  let open = [];
  let fence = null;
  let comment = null;
  let paragraph = false;
  let offset = 0;
  const blocks = [];
  // An unclosed comment hides nothing, so it can't hide a real citation.
  const closes = (mark) => text.indexOf(mark, offset) >= 0;
  const add = (raw) => {
    let start = 0;
    if (comment) {
      const stop = raw.indexOf(comment);
      start = stop < 0 ? raw.length : stop + comment.length;
      if (stop >= 0) comment = null;
    }
    for (const found of comment ? [] : raw.slice(start).matchAll(inline)) {
      if (found[0] !== "%%" || !closes("%%")) continue;
      comment = "%%";
      raw = raw.slice(0, start + found.index) + hideCitation(raw.slice(start + found.index));
    }
    blocks.push(hideCitation(raw.slice(0, start)) + raw.slice(start));
  };
  for (const raw of text.split("\n")) {
    offset += raw.length + 1;
    let line = raw.trimEnd();
    for (let at; (at = line.indexOf("\t")) >= 0; )
      line = line.slice(0, at) + " ".repeat(4 - (at % 4)) + line.slice(at + 1);
    const left = open.findIndex((width) => {
      const inside = width
        ? !line.trim() || line.search(/\S/) >= width
        : (width = line.match(/^ {0,3}> ?/)?.[0].length);
      if (inside) line = line.slice(width);
      return !inside;
    });
    const starts = [opener, fenced, single, remark].some((pattern) => pattern.test(line));
    // A wrapped line stays in its paragraph without repeating the markers.
    const wrapped = paragraph && line.trim() && !starts;
    if (left >= 0 && !wrapped) {
      open = open.slice(0, left);
      fence = null;
      comment = null;
      paragraph = false;
    }
    if (comment) {
      add(raw);
      continue;
    }
    if (fence) {
      const mark = line.match(/^ {0,3}(\x60{3,}|~{3,})$/)?.[1];
      if (mark?.[0] === fence[0] && mark.length >= fence.length) fence = null;
      blocks.push("#");
      continue;
    }
    if (wrapped) {
      // Read a paragraph as a whole, because inline code and comments can wrap.
      const last = blocks.pop();
      add(raw);
      blocks.push(last + "\n" + blocks.pop());
      paragraph = !setextUnderline.test(line) || left >= 0;
      continue;
    }
    for (let found; !single.test(line) && (found = line.match(opener)?.[0]); ) {
      open.push(found.trim()[0] === ">" ? 0 : found.length);
      line = line.slice(found.length);
    }
    fence = line.match(fenced)?.[1] || null;
    paragraph = false;
    if (fence || /^ {4,}\S/.test(line)) {
      blocks.push("#");
      continue;
    }
    add(raw);
    if (!remark.test(line)) paragraph = !!line.trim() && !single.test(line);
    else if (!line.includes("-->") && closes("-->")) comment = "-->";
  }
  return blocks
    .map((block) => block.replace(inline, (part) => (part[0] === "\\" ? part : hideCitation(part))))
    .join("\n");
}

// Work against the editor buffer, including any words that haven't hit disk.
// Attach to the end of the paragraph, even when the cursor is in the middle.
function citationEdit(text, line, request) {
  const prose = visibleText(text);
  if (prose.includes(request.link) || prose.includes("^" + block(request.id)))
    throw Error("This note already cites that passage.");
  const lines = prose.split("\n");
  let fence = null;
  for (let i = 0; i <= line; i++) {
    const mark = lines[i].match(/^\s*(\$\$|---\s*$)/)?.[1]?.trim();
    if (fence) {
      if (mark === fence) fence = null;
    } else if (mark && (mark !== "---" || i === 0)) fence = mark;
  }
  if (fence || !paragraphLine(lines[line])) throw Error("Place the cursor in a paragraph of text.");
  line = paragraphEnd(lines, line);
  if (setextUnderline.test(lines[line + 1]))
    throw Error("Place the cursor in a paragraph of text.");
  let next = line + 1;
  while (next < lines.length && !lines[next].trim()) next++;
  if (
    /(?:^|\s)\^[a-zA-Z0-9-]+\s*$/.test(lines[line]) ||
    /^\^[a-zA-Z0-9-]+$/.test(lines[next]?.trim() || "")
  )
    throw Error("This paragraph has a block ID. Use a separate paragraph.");
  const at = { line, ch: lines[line].trimEnd().length };
  return { at, text: " [Source in Rill](" + request.link + ") ^" + block(request.id) };
}

// Position the cursor without changing any text.
function insertion(body, line, inbox) {
  const lines = body.split("\n");
  if (inbox) {
    const start = lines.findIndex((l) => /^## One question\s*$/.test(l));
    if (start < 0) return body.length;
    line = start;
    while (line + 1 < lines.length && !/^#{1,2}\s/.test(lines[line + 1])) line++;
  } else if (line == null) {
    return body.length;
  } else {
    line = paragraphEnd(lines, line);
    // Obsidian can put the block ID on its own line after a blank line.
    let next = line + 1;
    while (next < lines.length && !lines[next].trim()) next++;
    if (next < lines.length && /^\^[a-zA-Z0-9-]+$/.test(lines[next].trim())) line = next;
  }
  while (line > 0 && !lines[line].trim()) line--;
  return lines
    .slice(0, line + 1)
    .join("\n")
    .replace(/\r$/, "").length;
}

function related(app, request) {
  const files = app.vault.getMarkdownFiles();
  const sources = new Set();
  const cache = app.metadataCache;
  for (const f of files) {
    const data = cache.getFileCache(f);
    if (
      (request.source && sourceKey(data?.frontmatter?.source) === request.source) ||
      f.basename.toLowerCase() === request.title.toLowerCase()
    )
      sources.add(f.path);
  }
  const found = [];
  for (const file of files) {
    const match = cache
      .getFileCache(file)
      ?.links?.find((l) =>
        sources.has(cache.getFirstLinkpathDest(l.link.split("#")[0], file.path)?.path),
      );
    if (match) found.push({ file, line: match.position.start.line });
  }
  return found.sort((a, b) => b.file.stat.mtime - a.file.stat.mtime);
}

function newTab(link) {
  link.target = "_blank";
  link.rel = "noopener noreferrer";
  link.setAttribute("aria-label", link.textContent.replace(/ ↗$/, "") + " (opens in a new tab)");
  return link;
}

function excerpt(el, request) {
  const source = el.createEl("a", {
    cls: "rill-reading-title",
    text: request.title || "Read in Rill",
    href: request.link,
  });
  newTab(source);
  if (request.quote) el.createEl("blockquote", { text: request.quote });
}

class ChooseFile extends FuzzySuggestModal {
  constructor(plugin, request) {
    super(plugin.app);
    this.plugin = plugin;
    this.request = request;
    this.setPlaceholder("Find a note…");
  }
  onOpen() {
    super.onOpen();
    const card = this.containerEl.createDiv({ cls: "rill-pick" });
    excerpt(card, this.request);
    this.inputEl.parentElement.before(card);
  }
  getItems() {
    const inbox = this.app.vault.getFileByPath("Writing Inbox.md");
    const current = this.app.workspace.getActiveFile();
    const options = new Map();
    const add = (file, label, line) => {
      if (file?.extension === "md" && !options.has(file)) options.set(file, { file, label, line });
    };
    for (const { file, line } of related(this.app, this.request)) add(file, "Related", line);
    add(current, "Current");
    if (inbox) add(inbox);
    else options.set(null, { label: "Create Writing Inbox" });
    for (const file of this.app.vault.getMarkdownFiles()) add(file);
    return [...options.values()];
  }
  getItemText({ file, label }) {
    return file?.path || label;
  }
  renderSuggestion(match, el) {
    super.renderSuggestion(match, el);
    if (match.item.file && match.item.label)
      el.createEl("small", { cls: "rill-note-kind", text: match.item.label });
  }
  onChooseItem(target) {
    this.plugin.writeInNote(this.request, target).catch((e) => new Notice(e.message));
  }
}

function control(parent, label, action, primary = false) {
  const button = parent.createEl("button", { text: label, cls: primary ? "mod-cta" : "" });
  button.onclick = async () => {
    if (button.disabled) return;
    button.disabled = true;
    try {
      await action();
    } catch (e) {
      new Notice(e.message || "Rill couldn’t complete that action.");
    } finally {
      button.disabled = false;
    }
  };
  return button;
}

// Only the passage identifier travels in the browser link. The opener may
// supply a short excerpt after sign-in, never a note, command or file path.
function browserRequest(win, base) {
  const match = /^#rill-(write|open)=([a-f0-9]{64})$/.exec(win.location.hash);
  if (!match) return;
  if (!base) throw Error("Set your Rill address in Rill Passages, then reopen the link.");
  const [, mode, id] = match;
  win.history.replaceState(win.history.state, "", win.location.pathname + win.location.search);
  const link = base + "#passage=" + id;
  const request = { mode, link, title: "Read in Rill" };
  const sender = win.opener;
  if (mode === "open" || !sender) return request;
  const origin = new URL(base).origin;
  function send(type) {
    try {
      sender.postMessage({ type, id }, origin);
      return true;
    } catch {
      // Sign-in or tab isolation can sever the opener at any point.
      return false;
    }
  }
  return new Promise((resolve) => {
    function finish(result) {
      win.removeEventListener("message", reply);
      win.clearTimeout(timeout);
      resolve(result);
    }
    function reply(event) {
      const data = event.data;
      if (
        event.source !== sender ||
        event.origin !== origin ||
        data?.type !== "rill-excerpt" ||
        data.id !== id ||
        data.details?.link !== link
      )
        return;
      const { title, quote, source } = data.details;
      finish({
        ...request,
        title,
        quote,
        source,
        notify: () => send("rill-written"),
      });
    }
    const timeout = win.setTimeout(() => finish(request), 1800);
    win.addEventListener("message", reply);
    if (!send("rill-ready")) finish(request);
  });
}

// Keep the question out of URLs and opening requests. The reader decides
// what to paste and whether to replace the active question.
async function copyQuestion(base, value) {
  if (!base) throw Error("Set your Rill address first.");
  const question = value.trim();
  if (!question || question.length > 400) throw Error("Choose a question of up to 400 characters.");
  try {
    await navigator.clipboard.writeText(question);
  } catch {
    throw Error("Clipboard unavailable. Copy the question and paste it in Highlights.");
  }
  new Notice("Question copied.");
  window.open(base + "#question", "_blank", "noopener,noreferrer");
}

class AskAboutIdea extends Modal {
  constructor(plugin, thought) {
    super(plugin.app);
    this.plugin = plugin;
    this.thought = thought;
  }
  onOpen() {
    const el = this.contentEl;
    el.addClass("rill-compose");
    this.setTitle("Follow a question");
    el.createEl("blockquote", { text: this.thought });
    const field = el.createEl("textarea", {
      attr: {
        maxlength: 400,
        rows: 3,
        "aria-label": "Question to follow",
      },
    });
    if (this.thought.endsWith("?") && this.thought.length <= 400) field.value = this.thought;
    const actions = el.createDiv({ cls: "rill-controls" });
    const open = control(
      actions,
      "Copy and open Rill",
      async () => {
        await copyQuestion(this.plugin.base, field.value);
        this.close();
      },
      true,
    );
    control(actions, "Cancel", () => this.close());
    field.oninput = () => {
      open.disabled = !field.value?.trim();
    };
    field.oninput();
    field.focus();
  }
  onClose() {
    this.contentEl.empty();
  }
}

class RillView extends ItemView {
  constructor(leaf, plugin) {
    super(leaf);
    this.plugin = plugin;
  }
  getViewType() {
    return VIEW;
  }
  getDisplayText() {
    return "From Rill";
  }
  getIcon() {
    return "book-open";
  }
  async onOpen() {
    this.registerEvent(this.app.workspace.on("file-open", () => this.render()));
    this.registerEvent(
      this.app.metadataCache.on("changed", (file) => {
        if (file === this.app.workspace.getActiveFile()) this.render();
      }),
    );
    this.render();
  }
  async render() {
    const el = this.contentEl,
      file = this.app.workspace.getActiveFile();
    const generation = (this.generation = (this.generation || 0) + 1);
    el.empty();
    el.addClass("rill-sidebar");
    el.createEl("h3", { text: "From Rill" });
    if (!file || file.extension !== "md" || !this.plugin.base) {
      el.createEl("p", {
        text: this.plugin.base
          ? "Open a note to see its passages."
          : "Set the reader address in Rill Passages settings.",
      });
      return;
    }
    const text = await this.app.vault.cachedRead(file);
    if (this.generation !== generation) return;
    const links = citations(text, this.plugin.base, this.plugin.previous);
    if (!links.length)
      el.createEl("p", {
        text: "No Rill passages in this note. In Rill, choose Link to passage on a highlight.",
      });
    for (const item of links) {
      const card = el.createDiv({ cls: "rill-source" });
      card.createEl("p", { text: item.thought });
      newTab(
        card.createEl("a", {
          text: "Open in Rill ↗",
          href: item.link,
          cls: "external-link",
        }),
      );
      control(card, "Follow a question…", () => new AskAboutIdea(this.plugin, item.thought).open());
    }
  }
}

function citations(text, base, previous = []) {
  const links = [];
  const lines = visibleText(text).split(/\r?\n/);
  for (let i = 0; i < lines.length; i++) {
    const id = lines[i].match(/(?:^|\s)\^rill-([a-f0-9]{64})\s*$/)?.[1];
    if (!id) continue;
    const link = base + "#passage=" + id;
    let end = i;
    if (lines[i].trim() === "^" + block(id)) {
      do {
        end--;
      } while (end >= 0 && !lines[end].trim());
    }
    const start = paragraphStart(lines, end);
    const paragraph = lines
      .slice(start, end + 1)
      .map((s) => s.trim())
      .join(" ");
    const marker = [base, ...previous]
      .map((address) => "](" + address + "#passage=" + id + ")")
      .find((candidate) => paragraph.includes(candidate));
    if (!marker) continue;
    const at = paragraph.indexOf(marker);
    const label = paragraph.lastIndexOf("[", at);
    if (label < 0) continue;
    const thought = (paragraph.slice(0, label) + paragraph.slice(at + marker.length))
      .replace(/\s*\^rill-[a-f0-9]{64}\s*$/, "")
      .trim();
    links.push({ id, link, thought });
  }
  return links;
}

class ReaderSettings extends PluginSettingTab {
  constructor(app, plugin) {
    super(app, plugin);
    this.plugin = plugin;
  }
  display() {
    this.containerEl.empty();
    const p = this.plugin;
    let value = p.base;
    let former = p.previous.join("\n");
    new Setting(this.containerEl)
      .setName("Rill address")
      .setDesc("Use the same address Rill uses for passage links, including any path.")
      .addText((t) =>
        t
          .setPlaceholder("https://reader.example.org/")
          .setValue(value)
          .onChange((s) => {
            value = s.trim();
          }),
      );
    new Setting(this.containerEl)
      .setName("Previous Rill addresses")
      .setDesc(
        "Optional. Enter one old address per line, including the exact path. Only list addresses of this same reader.",
      )
      .addTextArea((t) =>
        t.setValue(former).onChange((s) => {
          former = s;
        }),
      );
    new Setting(this.containerEl).addButton((b) =>
      b.setButtonText("Save").onClick(async () => {
        let base, previous;
        try {
          base = readerBase(value);
          previous = previousAddresses(
            former
              .split(/\r?\n/)
              .map((s) => s.trim())
              .filter(Boolean),
            base,
          );
        } catch {
          new Notice(
            "Check each Rill address. Include the HTTPS path and leave off queries and fragments.",
          );
          return;
        }
        try {
          await p.saveData({ base, previous });
        } catch {
          new Notice("Couldn’t save the Rill addresses. Try again.");
          return;
        }
        p.base = base;
        p.previous = previous;
        p.revision++;
        for (const leaf of p.app.workspace.getLeavesOfType(VIEW)) leaf.view.render?.();
        new Notice("Rill addresses saved.");
      }),
    );
  }
}

class LookupError extends Error {}

class RetryLookup extends Modal {
  constructor(plugin, error, retry) {
    super(plugin.app);
    this.error = error;
    this.retry = retry;
  }
  onOpen() {
    this.setTitle("Check the passage in Notes");
    const el = this.contentEl;
    el.addClass("rill-recovery");
    el.createEl("p", { text: "Current vault: " + this.app.vault.getName() });
    el.createEl("p", { text: this.error.message });
    const actions = el.createDiv({ cls: "rill-controls" });
    control(
      actions,
      "Retry lookup",
      () => {
        this.close();
        return this.retry();
      },
      true,
    ).focus();
    control(actions, "Cancel", () => this.close());
  }
}

// The block cache can say "ready" before a synced file is indexed. Include
// edits in background panes so we can check them against saved Markdown.
function snapshot({ vault, workspace, metadataCache }) {
  if (metadataCache.initialized === false)
    throw new LookupError("Notes is still indexing. Try again in a moment.");
  const files = new Map();
  for (const file of vault.getMarkdownFiles()) {
    files.set(file, { path: file.path, mtime: file.stat.mtime, size: file.stat.size });
  }
  const views = (workspace?.getLeavesOfType?.("markdown") || []).map((leaf) => leaf.view);
  for (const view of [...views, workspace?.activeEditor]) {
    if (!view?.file || !view.editor || view.getMode?.() === "preview") continue;
    const item = files.get(view.file);
    if (!item && view.file.extension && view.file.extension !== "md") continue;
    const text = view.editor.getValue();
    if (!item || typeof text !== "string" || (item.text !== undefined && item.text !== text))
      throw new LookupError("Open notes changed or disagree. Check your edits and try again.");
    item.text = text;
  }
  return files;
}

function matchesCitation(text, id, base, previous) {
  if (typeof text !== "string") throw new LookupError("Notes couldn’t read every note. Try again.");
  const anchor = "^" + block(id);
  const fragment = "#passage=" + id;
  if (!text.includes(anchor) && !text.includes(fragment)) return false;
  text = visibleText(text);
  if (!text.includes(anchor) && !text.includes(fragment)) return false;
  if (
    text.split(anchor).length !== 2 ||
    text.split(fragment).length !== 2 ||
    !citations(text, base, previous).some((item) => item.id === id)
  )
    throw new LookupError(
      "Check the duplicate or edited Rill block and source link in your vault.",
    );
  return true;
}

// Two tabs can both finish a clean scan before either save becomes visible.
// Hold the same-origin lock through verification. Never queue a cursor edit.
async function withCitationLock(id, write) {
  let entered = false;
  try {
    const locks = navigator.locks;
    if (!locks) return write();
    return await locks.request("rill-passages:" + id, { ifAvailable: true }, (lock) => {
      entered = true;
      if (!lock)
        throw new LookupError("Another tab is adding this citation. Retry after it saves.");
      return write();
    });
  } catch (error) {
    if (entered) throw error;
    throw new LookupError("Notes couldn’t check for another tab adding this citation. Try again.");
  }
}

class RillPassages extends Plugin {
  async onload() {
    const saved = await this.loadData();
    this.base = "";
    this.previous = [];
    if (saved?.base)
      try {
        this.base = readerBase(saved.base);
        this.previous = previousAddresses(saved.previous ?? [], this.base);
      } catch {
        new Notice("Check your Rill addresses. Previous addresses are disabled.");
      }
    this.writing = new Set();
    this.revision = 0;
    for (const event of ["create", "delete", "modify", "rename"]) {
      this.registerEvent(
        this.app.vault.on(event, (file) => {
          if (file.extension === "md") this.revision++;
        }),
      );
    }
    this.addSettingTab(new ReaderSettings(this.app, this));
    this.registerView(VIEW, (leaf) => new RillView(leaf, this));
    this.addCommand({
      id: "show-sources",
      name: "Show passages for this note",
      callback: async () => {
        const ws = this.app.workspace;
        const leaf = ws.getLeavesOfType(VIEW)[0] || ws.getRightLeaf(false);
        if (!leaf) return;
        await leaf.setViewState({ type: VIEW, active: true });
        await ws.revealLeaf(leaf);
      },
    });
    this.addCommand({
      id: "follow-question",
      name: "Copy selected question and open Rill",
      editorCallback: async (editor) => {
        try {
          await copyQuestion(this.base, editor.getSelection());
        } catch (error) {
          new Notice(error.message);
        }
      },
    });
    if (["http:", "https:"].includes(window.location?.protocol)) {
      const open = async () => {
        try {
          const params = await browserRequest(window, this.base);
          if (params) await this.receive(params, params.notify);
        } catch (error) {
          new Notice(error.message);
        }
      };
      this.registerDomEvent(window, "hashchange", open);
      this.app.workspace.onLayoutReady(open);
    }
    this.registerObsidianProtocolHandler("rill-passage", (params) => {
      this.app.workspace.onLayoutReady(() =>
        this.receive(params).catch((error) => new Notice(error.message)),
      );
    });
  }
  async find(id) {
    try {
      return await this.scan(id);
    } catch (error) {
      if (error instanceof LookupError) throw error;
      throw new LookupError("Notes couldn’t read every note. Check your connection and try again.");
    }
  }
  async scan(id) {
    const { vault } = this.app;
    const revision = this.revision;
    const before = snapshot(this.app);
    const files = [...before.keys()];
    let found;
    // Bound simultaneous reads and discard each batch before reading the next.
    for (let start = 0; start < files.length; start += 8) {
      const batch = files.slice(start, start + 8);
      const matches = await Promise.all(
        batch.map(async (file) => {
          const buffer = before.get(file).text;
          const saved = matchesCitation(await vault.read(file), id, this.base, this.previous);
          if (
            buffer !== undefined &&
            matchesCitation(buffer, id, this.base, this.previous) !== saved
          )
            throw new LookupError(
              "The editor and saved note disagree about this citation. Save or undo your changes, then retry.",
            );
          return saved;
        }),
      );
      for (const [index, match] of matches.entries()) {
        if (!match) continue;
        if (found) throw new LookupError("Check the duplicate Rill blocks in this vault.");
        found = batch[index];
      }
    }
    const after = snapshot(this.app);
    if (
      revision !== this.revision ||
      after.size !== before.size ||
      files.some((file) => {
        const a = before.get(file),
          b = after.get(file);
        return (
          !b || a.path !== b.path || a.mtime !== b.mtime || a.size !== b.size || a.text !== b.text
        );
      })
    )
      throw new LookupError("The vault changed during lookup. Try again.");
    return found;
  }
  async openBlock(file, id, view) {
    // Let the editor finish restoring its saved cursor and laying out the strip.
    await new Promise((resolve) =>
      window.requestAnimationFrame(() => window.requestAnimationFrame(resolve)),
    );
    const ws = this.app.workspace,
      editor = view.editor;
    const anchor = block(id);
    const changed = new LookupError("The paragraph changed. Check the note and try again.");
    if (
      view.file !== file ||
      ws.getActiveFile() !== file ||
      !editor ||
      !matchesCitation(editor.getValue(), id, this.base, this.previous)
    )
      throw changed;
    const lines = visibleText(editor.getValue()).split("\n");
    let line = lines.findIndex(
      (s) => s.trimEnd().endsWith(" ^" + anchor) || s.trim() === "^" + anchor,
    );
    if (line < 0) throw changed;
    if (lines[line].trim() === "^" + anchor) {
      while (line > 0 && !lines[--line].trim()) {
        /* Find the preceding paragraph. */
      }
    }
    const position = { line: paragraphStart(lines, line), ch: 0 };
    editor.focus();
    editor.setCursor(position);
    editor.scrollIntoView({ from: position, to: position }, true);
  }
  async receive(params, notify) {
    const request = { ...parseRequest(params, this.base, this.previous), notify };
    return this.lookup(request);
  }
  async lookup(request, strip = null) {
    try {
      const file = await this.find(request.id);
      if (file) {
        if (this.writing.has(request.id))
          throw new LookupError("This citation is still being saved. Try again in a moment.");
        try {
          await this.writeInNote(request, { file, found: true });
        } catch (error) {
          if (error instanceof LookupError) throw error;
          throw new LookupError("Notes couldn’t open the matching paragraph. Try again.");
        }
      } else if (request.mode === "open") {
        throw new LookupError("No matching paragraph. Check the vault and the block ID.");
      } else if (!strip?.isConnected || this.strip !== strip) {
        new ChooseFile(this, request).open();
      }
    } catch (error) {
      this.recover(error, request, strip);
    }
  }
  recover(error, request, strip) {
    if (!(error instanceof LookupError)) throw error;
    new RetryLookup(this, error, () => this.lookup(request, strip)).open();
  }
  async writeInNote(request, { file, line, found = false }) {
    const ws = this.app.workspace;
    const inbox = !file || file.path === "Writing Inbox.md";
    if (!file)
      file =
        this.app.vault.getFileByPath("Writing Inbox.md") ||
        (await this.app.vault.create("Writing Inbox.md", "# Writing Inbox\n\n"));
    const leaf =
      ws.getLeavesOfType("markdown").find((l) => l.view.file === file) || ws.getLeaf(false);
    const alreadyOpen = leaf.view.file === file;
    if (!alreadyOpen) await leaf.openFile(file);
    await ws.revealLeaf(leaf);
    if (leaf.view.getMode?.() === "preview") {
      const state = leaf.getViewState();
      state.state.mode = "source";
      await leaf.setViewState(state);
    }
    const view = leaf.view,
      editor = view.editor;
    if (!editor || view.file !== file || ws.getActiveFile() !== file)
      throw new LookupError("Open this note in editing mode and try again.");
    this.strip?.remove();
    const strip = view.containerEl.createDiv({ cls: "rill-writing" });
    this.strip = strip;
    this.unregisterViewChange?.();
    const listener = ws.on("file-open", () => {
      if (view.file !== file) {
        strip.remove();
        ws.offref(listener);
      }
    });
    this.unregisterViewChange = () => ws.offref(listener);
    view.contentEl.before(strip);
    excerpt(strip, request);
    const actions = strip.createDiv({ cls: "rill-controls" });
    const close = () => {
      this.unregisterViewChange?.();
      strip.remove();
      editor.focus();
    };
    const linked = (message) => {
      actions.empty();
      const status = actions.createEl("span", { attr: { role: "status" } });
      newTab(actions.createEl("a", { text: "Open in Rill ↗", href: request.link + "&written=1" }));
      control(actions, "Done", close);
      status.textContent = message;
      request.notify?.();
    };
    if (found) {
      try {
        await this.openBlock(file, request.id, view);
        if (this.strip === strip && strip.isConnected) linked("Citation found.");
      } catch (error) {
        strip.remove();
        throw error;
      }
      return;
    }
    const add = control(
      actions,
      "Add citation",
      async () => {
        try {
          await this.cite(request, view, file, strip);
        } catch (error) {
          this.recover(error, request, strip);
          return;
        }
        linked("Citation added.");
      },
      true,
    );
    add.title = "Add the source at the end of the current paragraph";
    control(actions, "Change note…", () => new ChooseFile(this, request).open());
    control(actions, "Dismiss", close);
    if (!alreadyOpen || line != null || inbox) {
      const pos = editor.offsetToPos(insertion(editor.getValue(), line, inbox));
      editor.setCursor(pos);
      editor.scrollIntoView({ from: pos, to: pos }, true);
    }
    editor.focus();
  }
  async cite(request, view, file, strip) {
    if (this.writing.has(request.id)) throw Error("This citation is already being added.");
    this.writing.add(request.id);
    try {
      const editor = view.editor;
      const before = editor.getValue(),
        cursor = editor.getCursor();
      const revision = this.revision;
      await withCitationLock(request.id, async () => {
        if (await this.find(request.id))
          throw new LookupError("This passage already has a citation. Retry to open it.");
        if (revision !== this.revision)
          throw new LookupError("The vault changed during lookup. Try again.");
        if (
          this.base + "#passage=" + request.id !== request.link ||
          !strip.isConnected ||
          this.strip !== strip ||
          view.file !== file ||
          this.app.workspace.getActiveFile() !== file ||
          view.getMode() !== "source" ||
          view.editor !== editor ||
          editor.getValue() !== before ||
          editor.getCursor().line !== cursor.line ||
          editor.getCursor().ch !== cursor.ch
        )
          throw new LookupError("The note changed. Put the cursor in the paragraph and try again.");
        const edit = citationEdit(before, cursor.line, request);
        editor.replaceRange(edit.text, edit.at);
        editor.setCursor(edit.at);
        editor.focus();
        // A reader may close the tab the moment the confirmation appears.
        try {
          await view.save();
        } catch {
          throw new LookupError(
            "Notes couldn’t confirm the save. Check the paragraph before trying again.",
          );
        }
        if (
          (await this.find(request.id)) !== file ||
          view.file !== file ||
          view.editor !== editor ||
          !matchesCitation(editor.getValue(), request.id, this.base, this.previous)
        )
          throw new LookupError(
            "Notes couldn’t verify the saved citation. Check the paragraph and retry.",
          );
      });
    } finally {
      this.writing.delete(request.id);
    }
  }
  onunload() {
    this.unregisterViewChange?.();
    this.strip?.remove();
  }
}
module.exports = RillPassages;
