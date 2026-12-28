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
    /[()\s<>]/.test(value)
  ) {
    throw Error("Use your reader’s HTTPS address without credentials, a query or a fragment.");
  }
  return url.href;
}

function parseRequest(input, base) {
  if (!base) throw Error("Set your reader address in Rill Passages settings first.");
  const url = new URL(input.link);
  const id = url.hash.slice("#passage=".length);
  if (
    !ID.test(id) ||
    input.link !== base + "#passage=" + id ||
    !["write", "open"].includes(input.mode)
  ) {
    throw Error("This passage doesn’t match the reader in Rill Passages settings.");
  }
  return {
    id,
    link: input.link,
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
  if (/^(?: {4}|\t|\s*(?:#{1,6}(?:\s|$)|>|[-*+](?:\s|$)|\d+[.)]\s|~~~|\x60{3}|\||\$\$|\^))/.test(line))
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

// Work against the editor buffer, including any words that haven't hit disk.
// Attach to the end of the paragraph, even when the cursor is in the middle.
function citationEdit(text, line, request) {
  if (text.includes(request.link) || text.includes("^" + block(request.id)))
    throw Error("This note already cites that passage.");
  const lines = text.split("\n");
  let fence = null;
  for (let i = 0; i <= line; i++) {
    const mark = lines[i].match(/^\s*(\x60{3,}|~{3,}|\$\$|---\s*$)/)?.[1]?.trim();
    if (fence) {
      if (mark === fence) fence = null;
    } else if (mark && (mark !== "---" || i === 0)) fence = mark;
  }
  if (fence || !paragraphLine(lines[line])) throw Error("Place the cursor in a paragraph of text.");
  line = paragraphEnd(lines, line);
  if (setextUnderline.test(lines[line + 1])) throw Error("Place the cursor in a paragraph of text.");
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

function excerpt(el, request) {
  const source = el.createEl("a", {
    cls: "rill-reading-title",
    text: request.title || "Read in Rill",
    href: request.link,
  });
  source.target = "_blank";
  source.rel = "noopener noreferrer";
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
        notify: () => sender.postMessage({ type: "rill-written", id }, origin),
      });
    }
    const timeout = win.setTimeout(() => finish(request), 1800);
    win.addEventListener("message", reply);
    sender.postMessage({ type: "rill-ready", id }, origin);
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
    const links = citations(text, this.plugin.base);
    if (!links.length)
      el.createEl("p", {
        text: "No Rill passages in this note. In Rill, choose Link to passage on a highlight.",
      });
    for (const item of links) {
      const card = el.createDiv({ cls: "rill-source" });
      card.createEl("p", { text: item.thought });
      card.createEl("a", {
        text: "Read the original passage",
        href: item.link,
        cls: "external-link",
      });
      control(card, "Follow a question…", () => new AskAboutIdea(this.plugin, item.thought).open());
    }
  }
}

function citations(text, base) {
  const links = [];
  const lines = text.split(/\r?\n/);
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
    const marker = "](" + link + ")";
    const at = paragraph.indexOf(marker);
    if (at < 0) continue;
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
      )
      .addButton((b) =>
        b.setButtonText("Save").onClick(async () => {
          try {
            const base = readerBase(value);
            await p.saveData({ base });
            p.base = base;
            new Notice("Rill address saved.");
          } catch {
            new Notice("Enter the HTTPS address of your Rill reader.");
          }
        }),
      );
  }
}

class RillPassages extends Plugin {
  async onload() {
    const saved = await this.loadData();
    this.base = "";
    if (saved?.base)
      try {
        this.base = readerBase(saved.base);
      } catch {
        new Notice("Check your Rill address.");
      }
    this.writing = new Set();
    this.recent = new Map();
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
    const files = new Set(
      this.app.vault
        .getMarkdownFiles()
        .filter((file) => this.app.metadataCache.getFileCache(file)?.blocks?.[block(id)]),
    );
    // On a rename, the editor can know the new path before the block index.
    const active = this.app.workspace?.activeEditor;
    if (active?.file && active.editor?.getValue().includes("^" + block(id))) {
      files.add(active.file);
    }
    const recent = this.recent.get(id);
    if (recent && this.app.vault.getFileByPath(recent.path) === recent) files.add(recent);
    let found;
    for (const file of files) {
      const text =
        active?.file === file && active.editor
          ? active.editor.getValue()
          : await this.app.vault.read(file);
      if (!text.includes("^" + block(id))) continue;
      const links = citations(text, this.base).filter((link) => link.id === id);
      if (links.length !== 1 || found)
        throw Error("Check the duplicate or edited Rill block in your vault.");
      found = file;
    }
    return found;
  }
  async openBlock(file, id) {
    const ws = this.app.workspace,
      anchor = block(id);
    await ws.openLinkText(file.path + "#^" + anchor, "", false);
    // A new block can be visible to the editor before the metadata cache.
    const target = ws.activeEditor;
    if (target?.file?.path !== file.path || !target.editor) return;
    const editor = target.editor;
    const lines = editor.getValue().split("\n");
    let line = lines.findIndex((s) => s.trimEnd().endsWith(" ^" + anchor) || s.trim() === "^" + anchor);
    if (line < 0) return;
    if (lines[line].trim() === "^" + anchor) {
      while (line > 0 && !lines[--line].trim()) {
        /* Find the preceding paragraph. */
      }
    }
    const position = { line: paragraphStart(lines, line), ch: 0 };
    editor.setCursor(position);
    editor.scrollIntoView({ from: position, to: position }, true);
  }
  async receive(params, notify) {
    const request = parseRequest(params, this.base);
    const cache = this.app.metadataCache;
    // A fresh browser may still be building the vault index after sign-in.
    // Don't treat a partial index as evidence that the passage is new.
    if (cache.initialized === false) {
      await new Promise((resolve, reject) => {
        const ready = cache.on("resolved", () => {
          cache.offref(ready);
          window.clearTimeout(timeout);
          resolve();
        });
        const timeout = window.setTimeout(() => {
          cache.offref(ready);
          reject(Error("Notes is still indexing. Reopen the passage in a moment."));
        }, 30000);
      });
    }
    const file = await this.find(request.id);
    if (file) {
      await this.openBlock(file, request.id);
      notify?.();
      return;
    }
    if (request.mode === "open")
      throw Error("No matching paragraph in this vault. Check the vault or the block ID.");
    new ChooseFile(this, { ...request, notify }).open();
  }
  async writeInNote(request, { file, line }) {
    const ws = this.app.workspace;
    const inbox = !file || file.path === "Writing Inbox.md";
    if (!file)
      file =
        this.app.vault.getFileByPath("Writing Inbox.md") ||
        (await this.app.vault.create("Writing Inbox.md", "# Writing Inbox\n\n"));
    const leaf = ws.getLeavesOfType("markdown").find((l) => l.view.file === file) || ws.getLeaf(false);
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
    if (!editor || view.file !== file) throw Error("Open this note in editing mode.");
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
    const add = control(
      actions,
      "Add citation",
      async () => {
        await this.cite(request, view, file, strip);
        actions.empty();
        actions.createEl("span", { text: "Citation added.", attr: { role: "status" } });
        const back = actions.createEl("a", {
          text: "Show in Rill ↗",
          href: request.link + "&written=1",
        });
        back.target = "_blank";
        back.rel = "noopener noreferrer";
        control(actions, "Done", close);
        request.notify?.();
      },
      true,
    );
    add.title = "Add the source at the end of the current paragraph";
    control(actions, "Change note…", () => new ChooseFile(this, request).open());
    const close = () => {
      this.unregisterViewChange?.();
      strip.remove();
      editor.focus();
    };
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
      if (await this.find(request.id)) throw Error("This passage already has a citation.");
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
        throw Error("The note changed. Put the cursor in the paragraph and try again.");
      const edit = citationEdit(before, cursor.line, request);
      editor.replaceRange(edit.text, edit.at);
      editor.setCursor(edit.at);
      editor.focus();
      this.recent.set(request.id, file);
      // A reader may close the tab the moment the confirmation appears.
      await view.save();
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
