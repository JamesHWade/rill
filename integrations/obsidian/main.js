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

function paragraph(thought, request) {
  const text = thought.trim();
  if (
    !text ||
    text.length > 4000 ||
    /[\r\n]|\^rill-|^\s*(?:#|>|[-*+]\s|\d+\.\s|~~~|\x60{3})/.test(text)
  )
    throw Error("Write one paragraph of up to 4,000 characters.");
  return text + " [Source in Rill](" + request.link + ") ^" + block(request.id);
}

// Insert after a cited paragraph or under the inbox heading, preserving all
// surrounding text. Never write through a stale preview.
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
    while (line + 1 < lines.length && lines[line + 1].trim() && !/^#/.test(lines[line + 1])) line++;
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

function append(body, at, value) {
  const eol = body.includes("\r\n") ? "\r\n" : "\n";
  const before = body.slice(0, at);
  const after = body.slice(at);
  const pad = (side) => (side.startsWith(eol + eol) ? "" : side.startsWith(eol) ? eol : eol + eol);
  const prefix = !before || before.endsWith(eol + eol) ? "" : before.endsWith(eol) ? eol : eol + eol;
  return before + prefix + value + (after ? pad(after) + after : eol);
}

// Shorten our own links before clipping the context. The save still compares
// the original Markdown, including the full URL and block ID.
function previewContext(body, at) {
  const compact = (text) =>
    text
      .replace(
        /\[Source in Rill\]\([^\n)]*#passage=([a-f0-9]{64})\)(?:\s+\^rill-\1)?/g,
        "Source in Rill ↗",
      )
      .trim();
  const left = compact(body.slice(0, at));
  const right = compact(body.slice(at));
  return {
    before: left.length > 300 ? "…" + left.slice(-300) : left,
    after: right.length > 120 ? right.slice(0, 120) + "…" : right,
  };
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

class ChooseFile extends FuzzySuggestModal {
  constructor(app, select) {
    super(app);
    this.select = select;
    this.setPlaceholder("Choose a note to append to");
  }
  getItems() {
    return this.app.vault.getMarkdownFiles();
  }
  getItemText(file) {
    return file.path;
  }
  onChooseItem(file) {
    this.select({ file });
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

class Develop extends Modal {
  constructor(plugin, request) {
    super(plugin.app);
    this.plugin = plugin;
    this.request = request;
    this.thought = "";
    this.share = true;
    this.matches = related(this.app, request);
    this.target = this.matches[0] || this.inbox();
  }
  inbox() {
    return { file: this.app.vault.getFileByPath("Writing Inbox.md"), inbox: true };
  }
  onOpen() {
    this.edit();
  }
  onClose() {
    this.contentEl.empty();
  }
  header() {
    this.contentEl.empty();
    this.contentEl.addClass("rill-compose");
    this.setTitle("Write in Obsidian");
    this.contentEl.createEl("h3", { text: this.request.title });
    this.contentEl.createEl("blockquote", { text: this.request.quote });
  }
  edit() {
    this.header();
    const el = this.contentEl;
    const count = this.matches.length;
    el.createEl("div", { cls: "rill-label", text: "Add to" });
    if (!count && this.target.inbox)
      el.createEl("p", {
        cls: "rill-help",
        text: "No notes link to this source.",
      });
    const choices = el.createDiv({ cls: "rill-controls" });
    const options = [...this.matches, this.inbox()];
    if (!this.target.inbox && !options.some((o) => o.file === this.target.file))
      options.push(this.target);
    const select = choices.createEl("select", {
      cls: "dropdown",
      attr: { "aria-label": "Destination note" },
    });
    options.forEach((o, i) => {
      const opt = select.createEl("option", { text: o.file?.path || "Create Writing Inbox.md" });
      opt.value = String(i);
      opt.selected = this.target.inbox ? !!o.inbox : o.file === this.target.file;
    });
    select.onchange = () => {
      this.target = options[Number(select.value)];
    };
    control(choices, "Find a note…", () =>
      new ChooseFile(this.app, (t) => {
        this.target = t;
        this.edit();
      }).open(),
    );
    el.createEl("div", { cls: "rill-label", text: "Paragraph" });
    const box = el.createEl("textarea", {
      attr: {
        rows: 5,
        maxlength: 4000,
        "aria-label": "Paragraph",
      },
    });
    const hint = el.createEl("div", { cls: "rill-help", attr: { "aria-live": "polite" } });
    hint.id = "rill-hint-" + this.request.id;
    box.setAttribute("aria-describedby", hint.id);
    const actions = el.createDiv({ cls: "rill-controls" });
    const preview = control(actions, "Preview", () => this.preview(), true);
    box.value = this.thought;
    const validate = () => {
      this.thought = box.value;
      let problem = "";
      try {
        paragraph(box.value, this.request);
      } catch (err) {
        problem = /[\r\n]/.test(box.value.trim()) ? "Remove the line break." : err.message;
      }
      preview.disabled = !!problem;
      box.setAttribute("aria-invalid", String(Boolean(problem && box.value.trim())));
      hint.setText(
        problem && box.value.trim()
          ? problem
          : (/Mac/.test(navigator.platform) ? "⌘" : "Ctrl+") + "Enter to preview",
      );
    };
    box.oninput = validate;
    validate();
    box.onkeydown = (e) => {
      if (e.key === "Enter" && (e.metaKey || e.ctrlKey) && !e.isComposing) {
        e.preventDefault();
        preview.click();
      }
    };
    control(actions, "Cancel", () => this.close());
    // Obsidian puts focus on the first control after onOpen returns.
    box.ownerDocument.defaultView.requestAnimationFrame(() => {
      if (box.isConnected) box.focus();
    });
  }
  async preview() {
    const value = paragraph(this.thought, this.request);
    const target = this.target;
    const body = target.file
      ? await this.app.vault.read(target.file)
      : "# Writing Inbox\n\n## One question\n";
    const at = insertion(body, target.line, target.inbox);
    this.header();
    const el = this.contentEl;
    this.setTitle("Preview");
    const title = el.createEl("h4", {
      text: target.file?.path || "New file · Writing Inbox.md",
      attr: { tabindex: "-1" },
    });
    const { before, after } = previewContext(body, at);
    if (before) el.createEl("p", { text: before, cls: "rill-context" });
    const added = el.createDiv({ text: this.thought.trim() + " ", cls: "rill-addition" });
    added.createEl("span", { text: "Source in Rill ↗", cls: "rill-citation" });
    if (after) el.createEl("p", { text: after, cls: "rill-context" });
    const label = el.createEl("label");
    const check = label.createEl("input", { type: "checkbox" });
    check.checked = this.share;
    check.onchange = () => {
      this.share = check.checked;
    };
    label.appendText(" Open Rill after saving to add a return link");
    const actions = el.createDiv({ cls: "rill-controls" });
    control(
      actions,
      "Save paragraph",
      async () => {
        const file = await this.plugin.save(this.request, target, body, at, value);
        this.close();
        await this.plugin.openBlock(file, this.request.id);
        new Notice("Paragraph saved in " + file.basename + ".");
        if (this.share) window.open(this.request.link + "&written=1", "_blank", "noopener,noreferrer");
      },
      true,
    );
    title.focus();
    control(actions, "Edit", () => this.edit());
    control(actions, "Cancel", () => this.close());
  }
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
  new Notice("Paste your question in Rill and choose who can use it.");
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
    el.createEl("h3", { text: "What would change your mind?" });
    el.createEl("blockquote", { text: this.thought });
    const field = el.createEl("textarea", {
      attr: {
        maxlength: 400,
        rows: 3,
        "aria-label": "Question to follow",
        placeholder: "What evidence would make you revise this idea?",
      },
    });
    if (this.thought.endsWith("?") && this.thought.length <= 400) field.value = this.thought;
    el.createEl("p", { text: "Paste the question into Highlights to review it before saving." });
    const actions = el.createDiv({ cls: "rill-controls" });
    const open = control(
      actions,
      "Copy question and open Rill",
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
    let start = end;
    while (start > 0 && lines[start - 1].trim() && !/^#{1,6}\s/.test(lines[start - 1])) start--;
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
      const links = citations(await this.app.vault.read(file), this.base).filter(
        (link) => link.id === id,
      );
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
    while (line > 0 && lines[line - 1].trim() && !/^#{1,6}\s/.test(lines[line - 1])) line--;
    const position = { line, ch: 0 };
    editor.setCursor(position);
    editor.scrollIntoView({ from: position, to: position }, true);
  }
  async receive(params) {
    const request = parseRequest(params, this.base);
    const file = await this.find(request.id);
    if (file) return this.openBlock(file, request.id);
    if (request.mode === "open")
      throw Error("No matching paragraph in this vault. Check the vault or the block ID.");
    new Develop(this, request).open();
  }
  async save(request, target, body, at, value) {
    if (this.writing.has(request.id)) throw Error("This passage is already being saved.");
    this.writing.add(request.id);
    try {
      if (request.link !== this.base + "#passage=" + request.id)
        throw Error("The reader address changed. Open the passage again.");
      const existing = await this.find(request.id);
      if (existing) return existing;
      let file = target.file;
      if (file) {
        await this.app.vault.process(file, (current) => {
          if (current !== body) throw Error("The note changed. Reopen the preview.");
          if (current.includes(request.link))
            throw Error("This note already contains the link. Check its block ID.");
          return append(current, at, value);
        });
      } else {
        if (!target.inbox) throw Error("Choose a note first.");
        file = await this.app.vault.create("Writing Inbox.md", append(body, at, value));
      }
      this.recent.set(request.id, file);
      return file;
    } finally {
      this.writing.delete(request.id);
    }
  }
}
module.exports = RillPassages;
