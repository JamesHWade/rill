const assert = require("node:assert/strict");
const fs = require("node:fs");
const path = require("node:path");
const vm = require("node:vm");

const sourcePath =
  process.argv[2] ?? path.resolve(__dirname, "../../../inst/app/www/link-preview.js");
const script = fs.readFileSync(sourcePath, "utf8");

// Minimal DOM harness tailored to link-preview.js interactions.
class NodeStub {
  constructor(tag = "div", attrs = {}, parent = null) {
    this.tagName = tag.toUpperCase();
    this.attrs = { ...attrs };
    this.dataset = {};
    this.children = [];
    this.parentElement = parent;
    this.hidden = Boolean(attrs.hidden);
    this.open = false;
    this.id = attrs.id || "";
    this.className = attrs.class || "";
    this.classList = {
      set: new Set(this.className.split(/\s+/).filter(Boolean)),
      add: (...c) => c.forEach(x => this.classList.set.add(x)),
      remove: (...c) => c.forEach(x => this.classList.set.delete(x)),
      toggle: (c, force) => {
        if (force === undefined) {
          if (this.classList.set.has(c)) this.classList.set.delete(c);
          else this.classList.set.add(c);
        } else if (force) this.classList.set.add(c);
        else this.classList.set.delete(c);
      },
      contains: c => this.classList.set.has(c)
    };
    this.style = {
      props: {},
      setProperty: (k, v) => (this.style.props[k] = v)
    };
    this._text = attrs.text || "";
    this._innerHTML = "";
    this.isConnected = true;
    this.scrollTop = 0;
    this.offsetWidth = 340;
    this.offsetHeight = 160;
    this.listeners = new Map();
    this.focused = false;
    this.scrolledIntoView = false;
    this.clicked = false;
    Object.entries(attrs).forEach(([k, v]) => {
      if (k.startsWith("data-")) {
        const camel = k.slice(5).replace(/-([a-z])/g, (_, ch) => ch.toUpperCase());
        this.dataset[camel] = String(v);
      }
    });
  }
  get textContent() {
    if (this.children.length) {
      return this._text + this.children.map(c => c.textContent).join("");
    }
    return this._text;
  }
  set textContent(val) {
    this._text = String(val ?? "");
    this.children = [];
  }
  get innerHTML() {
    return this._innerHTML;
  }
  set innerHTML(val) {
    this._innerHTML = String(val ?? "");
    this.children = [];
  }
  get childNodes() {
    return this.children;
  }
  append(...nodes) {
    nodes.forEach(n => {
      if (n instanceof NodeStub) {
        n.parentElement = this;
        this.children.push(n);
      } else {
        this._text += String(n);
      }
    });
  }
  remove() {
    if (!this.parentElement) return;
    this.parentElement.children = this.parentElement.children.filter(c => c !== this);
    this.parentElement = null;
  }
  getAttribute(name) {
    if (name === "href" && this.href !== undefined) return this.href;
    if (name === "id") return this.id || null;
    if (name.startsWith("data-")) {
      const camel = name.slice(5).replace(/-([a-z])/g, (_, ch) => ch.toUpperCase());
      return camel in this.dataset ? this.dataset[camel] : null;
    }
    return name in this.attrs ? this.attrs[name] : null;
  }
  hasAttribute(name) {
    return this.getAttribute(name) !== null;
  }
  setAttribute(name, value) {
    if (name === "id") this.id = value;
    this.attrs[name] = value;
  }
  removeAttribute(name) {
    if (name === "id") this.id = "";
    delete this.attrs[name];
  }
  contains(node) {
    if (node === this) return true;
    return this.children.some(c => c.contains(node));
  }
  matches(selector) {
    return selector.split(",").some(part => {
      const s = part.trim();
      if (!s) return false;
      if (s === "a[href]") return this.tagName === "A" && Boolean(this.getAttribute("href"));
      if (s === "[data-link-preview-action]") return "linkPreviewAction" in this.dataset;
      if (s.startsWith("#")) return this.id === s.slice(1);
      if (s.startsWith(".")) return this.classList.contains(s.slice(1));
      if (s.startsWith("[") && s.endsWith("]")) {
        const inner = s.slice(1, -1);
        const [k, v] = inner.split("=");
        if (!v) return this.hasAttribute(k);
        return this.getAttribute(k) === v.replace(/^["']|["']$/g, "");
      }
      return this.tagName.toLowerCase() === s.toLowerCase();
    });
  }
  closest(selector) {
    for (let cur = this; cur; cur = cur.parentElement) {
      if (cur.matches(selector)) return cur;
    }
    return null;
  }
  querySelector(selector) {
    const all = this.querySelectorAll(selector);
    return all[0] || null;
  }
  querySelectorAll(selector) {
    const found = [];
    const visit = node => {
      for (const child of node.children) {
        if (child.matches(selector)) found.push(child);
        visit(child);
      }
    };
    visit(this);
    return found;
  }
  cloneNode(deep) {
    const copy = new NodeStub(this.tagName, { ...this.attrs, id: this.id, class: [...this.classList.set].join(" "), text: this._text });
    copy.dataset = { ...this.dataset };
    copy.href = this.href;
    if (deep) {
      this.children.forEach(c => copy.append(c.cloneNode(true)));
    }
    return copy;
  }
  getBoundingClientRect() {
    return { top: 120, bottom: 140, left: 100, right: 240, width: 140, height: 20 };
  }
  getClientRects() {
    return [this.getBoundingClientRect()];
  }
  focus() {
    this.focused = true;
  }
  scrollIntoView() {
    this.scrolledIntoView = true;
  }
  click() {
    this.clicked = true;
  }
  addEventListener(type, fn) {
    if (!this.listeners.has(type)) this.listeners.set(type, []);
    this.listeners.get(type).push(fn);
  }
  dispatch(type, event = {}) {
    (this.listeners.get(type) || []).forEach(fn => fn(event));
  }
  showModal() {
    this.open = true;
  }
  close() {
    if (!this.open) return;
    this.open = false;
    this.dispatch("close", {});
  }
}

// Build DOM tree for reader, newsletter, card, and modal dialog.
const root = new NodeStub("body");
const scrollPane = new NodeStub("div", { class: "reader-scroll" }, root);
root.append(scrollPane);

const article = new NodeStub(
  "article",
  { id: "reader-document", class: "reader-document", "data-document-id": "doc-1", "data-entry-id": "entry-1" },
  scrollPane
);
scrollPane.append(article);

const extLink = new NodeStub("a", { href: "https://example.com/guide#sec2", title: "Native tooltip", text: "the guide" }, article);
const extSpan = new NodeStub("span", { text: " inside" }, extLink);
extLink.append(extSpan);
const otherLink = new NodeStub("a", { href: "https://example.com/other", text: "another page" }, article);
const mailtoLink = new NodeStub("a", { href: "mailto:hi@example.com", text: "email" }, article);
const fnRef = new NodeStub("a", { href: "#user-content-fn1", "data-footnote-ref": "", text: "1" }, article);
const footnotes = new NodeStub("section", { class: "footnotes" }, article);
const fnLi = new NodeStub("li", { id: "user-content-fn1" }, footnotes);
const fnPara = new NodeStub("p", { id: "user-content-inner", text: "Original source note." }, fnLi);
const fnBack = new NodeStub("a", { class: "footnote-backref", href: "#user-content-fnref1", text: "↩" }, fnPara);
fnPara.append(fnBack);
fnLi.append(fnPara);
footnotes.append(fnLi);

const footer = new NodeStub("footer", { class: "article-footer" }, article);
const footerLink = new NodeStub("a", { href: "https://example.com/original", text: "Original" }, footer);
footer.append(footerLink);

article.append(extLink, otherLink, mailtoLink, fnRef, footnotes, footer);

const newsletter = new NodeStub("div", { id: "rill-newsletter" }, scrollPane);
const newsLink = new NodeStub(
  "a",
  { href: "https://feed.example/story", "data-entry-id": "entry-9", "data-document-id": "doc-9", text: "Story 9" },
  newsletter
);
newsletter.append(newsLink);
scrollPane.append(newsletter);

// Card shell
const card = new NodeStub("aside", { id: "rill-link-preview-card", class: "link-preview-card", hidden: true }, root);
const cardHead = new NodeStub("div", { class: "link-preview-card-head" }, card);
cardHead.append(
  new NodeStub("span", { class: "source-mark" }),
  new NodeStub("span", { class: "link-preview-site" }),
  new NodeStub("span", { class: "link-preview-badge", hidden: true })
);
const cardLoading = new NodeStub("div", { class: "link-preview-card-loading", hidden: true }, card);
const cardContent = new NodeStub("div", { class: "link-preview-card-content" }, card);
cardContent.append(
  new NodeStub("button", { class: "link-preview-card-title", "data-link-preview-action": "open-modal" }),
  new NodeStub("p", { class: "link-preview-card-excerpt", hidden: true }),
  new NodeStub("div", { class: "link-preview-card-footnote", hidden: true }),
  new NodeStub("p", { class: "link-preview-card-meta", hidden: true })
);
const cardActions = new NodeStub("div", { class: "link-preview-card-actions" }, card);
const cardRead = new NodeStub("button", { class: "link-preview-btn-primary", "data-link-preview-action": "open-modal" }, cardActions);
cardRead.append(new NodeStub("span", { text: "Read here" }));
const cardOpenRill = new NodeStub("button", { class: "link-preview-btn-secondary", "data-link-preview-action": "open-in-rill", hidden: true }, cardActions);
const cardJump = new NodeStub("button", { class: "link-preview-btn-primary", "data-link-preview-action": "jump-anchor", hidden: true }, cardActions);
cardJump.append(new NodeStub("span", { text: "Jump to footnote" }));
const cardOrig = new NodeStub("a", { class: "link-preview-btn-link", "data-link-preview-action": "open-original" }, cardActions);
cardActions.append(cardRead, cardOpenRill, cardJump, cardOrig);
card.append(cardHead, cardLoading, cardContent, cardActions);

// Dialog shell
const dialog = new NodeStub("dialog", { id: "rill-link-preview-dialog", class: "link-preview-dialog" }, root);
const dlgHeader = new NodeStub("header", { class: "link-preview-dialog-header" }, dialog);
dlgHeader.append(
  new NodeStub("span", { class: "source-mark" }),
  new NodeStub("span", { class: "link-preview-dialog-site" }),
  new NodeStub("span", { class: "link-preview-badge", hidden: true }),
  new NodeStub("button", { class: "link-preview-add", "data-link-preview-action": "add-to-library", hidden: true }),
  new NodeStub("button", { class: "link-preview-open-rill", "data-link-preview-action": "open-in-rill", hidden: true }),
  new NodeStub("button", { class: "link-preview-copy", "data-link-preview-action": "copy-link" }),
  new NodeStub("a", { class: "link-preview-external" }),
  new NodeStub("button", { class: "link-preview-close", "data-link-preview-action": "close-modal" })
);
const addButton = dlgHeader.querySelector(".link-preview-add");
addButton.append(
  new NodeStub("span", { class: "link-preview-add-label", text: "Add" }),
  new NodeStub("span", { class: "link-preview-add-where", text: " to Library" })
);
const dlgScroll = new NodeStub("div", { class: "link-preview-dialog-scroll" }, dialog);
dlgScroll.append(
  new NodeStub("h2", { id: "link-preview-dialog-title", class: "link-preview-dialog-title" }),
  new NodeStub("div", { class: "link-preview-dialog-byline", hidden: true }),
  new NodeStub("p", { class: "link-preview-dialog-excerpt", hidden: true }),
  new NodeStub("div", { class: "link-preview-dialog-loading", hidden: true }),
  new NodeStub("div", { class: "link-preview-dialog-body reader-document", hidden: true }),
  new NodeStub("div", { class: "link-preview-dialog-fallback", hidden: true })
);
const dlgFallback = dlgScroll.querySelector(".link-preview-dialog-fallback");
dlgFallback.append(
  new NodeStub("p", { class: "link-preview-fallback-note" }),
  new NodeStub("a", { class: "link-preview-fallback-open" })
);
const dlgFooter = new NodeStub("footer", { class: "link-preview-dialog-footer" }, dialog);
dlgFooter.append(
  new NodeStub("span", { class: "link-preview-provenance" }),
  new NodeStub("span", { class: "link-preview-copy-status" })
);
dialog.append(dlgHeader, dlgScroll, dlgFooter);
root.append(card, dialog);

// Fake timers and Shiny transport
const timers = new Map();
let nextTimerId = 1;
const docListeners = new Map();
const winListeners = new Map();
const shinyInputs = [];
const shinyHandlers = {};
const selectedEntries = [];
const telemetryPauses = [];
let fragmentScrollWasOpen = null;
let selectionCollapsed = true;

const documentStub = {
  activeElement: root,
  getElementById: id => root.querySelector(`#${id}`),
  querySelector: sel => {
    if (sel === ".modal.show, dialog[open]") return dialog.open ? dialog : null;
    return root.querySelector(sel);
  },
  createElement: tag => new NodeStub(tag),
  addEventListener: (type, fn) => {
    if (!docListeners.has(type)) docListeners.set(type, []);
    docListeners.get(type).push(fn);
  },
  dispatch: (type, ev) => (docListeners.get(type) || []).forEach(fn => fn(ev))
};

const windowStub = {
  innerWidth: 1280,
  innerHeight: 800,
  matchMedia: query => ({ matches: query === "(hover: hover)" }),
  getSelection: () => ({
    isCollapsed: selectionCollapsed,
    toString: () => (selectionCollapsed ? "" : "selected words")
  }),
  setTimeout: (fn, ms) => {
    const id = nextTimerId++;
    timers.set(id, { fn, ms });
    return id;
  },
  clearTimeout: id => timers.delete(id),
  requestAnimationFrame: fn => fn(),
  addEventListener: (type, fn) => {
    if (!winListeners.has(type)) winListeners.set(type, []);
    winListeners.get(type).push(fn);
  },
  Shiny: {
    setInputValue: (name, value) => shinyInputs.push({ name, value }),
    addCustomMessageHandler: (name, fn) => (shinyHandlers[name] = fn)
  },
  rillUiAudit: () => ({ connectionState: "connected" }),
  rillSelectEntry: (...args) => selectedEntries.push(args),
  rillSetLinkPreviewReadingPaused: paused => telemetryPauses.push(Boolean(paused))
};

function flushTimers() {
  const pending = Array.from(timers.entries());
  timers.clear();
  pending.forEach(([, { fn }]) => fn());
}

const context = vm.createContext({
  window: windowStub,
  document: documentStub,
  Node: NodeStub,
  Element: NodeStub,
  URL,
  CSS: { escape: s => s },
  navigator: { clipboard: { writeText: async () => {} } }
});

vm.runInContext(script, context);
documentStub.dispatch("DOMContentLoaded", {});

const api = windowStub.rillLinkPreview;

// 1. previewTarget scope checks
assert.equal(api.previewTarget(extSpan).kind, "external");
assert.equal(api.previewTarget(extSpan).href, "https://example.com/guide#sec2");
assert.equal(api.previewTarget(fnRef).kind, "anchor");
assert.equal(api.previewTarget(newsLink).kind, "newsletter");
assert.equal(api.previewTarget(mailtoLink), null);
assert.equal(api.previewTarget(footerLink), null);

// 2. Footnote hover preview strips backref and duplicate IDs without network calls
const fnPreview = api.extractAnchorPreview(api.previewTarget(fnRef));
assert.equal(fnPreview.isFootnote, true);
assert.equal(fnPreview.site, "Footnote 1");
assert.equal(fnPreview.footnoteNodes[0].textContent.trim(), "Original source note.");
assert.equal(fnPreview.footnoteNodes[0].id, "");

// 3. Hovering a child inside the same <a> does not cancel dwell timer; dwell shows card
documentStub.dispatch("pointerover", {
  target: extLink,
  pointerType: "mouse",
  clientY: 130
});
documentStub.dispatch("pointerout", {
  target: extLink,
  relatedTarget: extSpan,
  pointerType: "mouse"
});
assert.equal(timers.size, 1, "Moving across children of the same link keeps dwell timer");
flushTimers();
assert.equal(card.hidden, false, "Hover card opens after dwell");
assert.equal(extLink.hasAttribute("title"), false, "Native title tooltip is suppressed while card is visible");
assert.equal(shinyInputs.length, 1);
assert.equal(shinyInputs[0].name, "link_preview_request");
assert.equal(shinyInputs[0].value.mode, "card");

// Deliver card response and verify stale response is ignored
const cardReqId = shinyInputs[0].value.request_id;
shinyHandlers["rill-link-preview"]({
  request_id: "stale-id",
  ok: true,
  title: "Wrong Title"
});
shinyHandlers["rill-link-preview"]({
  request_id: cardReqId,
  ok: true,
  mode: "card",
  url: "https://example.com/guide",
  host: "example.com",
  site: "Example",
  initials: "EX",
  hue: 120,
  title: "Field Guide",
  description: "A concise guide to rivers.",
  can_peek: true
});

(async () => {
  await Promise.resolve();
  assert.equal(card.querySelector(".link-preview-card-title").textContent, "Field Guide");

  // 4. Escape dismisses hover card cleanly and restores native title attribute
  assert.equal(windowStub.rillCloseLinkPreview(), true);
  assert.equal(card.hidden, true);
  assert.equal(extLink.getAttribute("title"), "Native tooltip");
  assert.equal(windowStub.rillCloseLinkPreview(), false);

  // 5. Modifier clicks and active selection never intercept external links
  for (const mod of [{ metaKey: true }, { ctrlKey: true }, { shiftKey: true }, { button: 1 }]) {
    let prevented = false;
    documentStub.dispatch("click", {
      target: extLink,
      button: 0,
      metaKey: false,
      ctrlKey: false,
      shiftKey: false,
      altKey: false,
      defaultPrevented: false,
      ...mod,
      preventDefault: () => (prevented = true)
    });
    assert.equal(prevented, false, `Modifier ${JSON.stringify(mod)} must keep native tab click`);
    assert.equal(dialog.open, false);
  }

  selectionCollapsed = false;
  let selPrevented = false;
  documentStub.dispatch("click", {
    target: extLink,
    button: 0,
    preventDefault: () => (selPrevented = true)
  });
  assert.equal(selPrevented, false, "Active text selection must not open modal");
  selectionCollapsed = true;

  // 6. Plain left-click opens the reading modal, pauses parent reading telemetry, and fetches modal HTML
  let plainPrevented = false;
  documentStub.dispatch("click", {
    target: extSpan,
    button: 0,
    preventDefault: () => (plainPrevented = true)
  });
  assert.equal(plainPrevented, true);
  assert.equal(dialog.open, true);
  assert.deepEqual(telemetryPauses, [true], "Opening preview modal pauses parent reading clock");
  assert.equal(dlgScroll.focused, true, "Scroll region takes focus so Space/Arrows scroll immediately");
  const modalReq = shinyInputs[shinyInputs.length - 1];
  assert.equal(modalReq.value.mode, "modal");

  shinyHandlers["rill-link-preview"]({
    request_id: modalReq.value.request_id,
    ok: true,
    mode: "modal",
    url: "https://example.com/guide",
    host: "example.com",
    site: "Example",
    initials: "EX",
    hue: 120,
    title: "Field Guide",
    reading_minutes: 3,
    kind: "article",
    can_add: true,
    html: "<p>Rendered clean reading view.</p>"
  });
  await Promise.resolve();

  const body = dialog.querySelector(".link-preview-dialog-body");
  assert.equal(body.hidden, false);
  assert.equal(body.innerHTML, "<p>Rendered clean reading view.</p>");

  // 7. Closing modal clears body (stopping embeds), resumes reading clock, and returns focus
  assert.equal(api.closeModal(), true);
  assert.equal(dialog.open, false);
  assert.equal(body.innerHTML, "");
  assert.equal(extLink.focused, true);
  assert.deepEqual(telemetryPauses, [true, false], "Closing preview modal resumes parent reading clock");

  // 8. Reopening a cached modal opens the dialog before scrolling to its fragment
  const sec2 = new NodeStub("h2", { id: "preview-content-sec2", text: "Section 2" }, body);
  sec2.scrollIntoView = function () {
    fragmentScrollWasOpen = dialog.open;
  };
  const origQuerySelector = dialog.querySelector.bind(dialog);
  dialog.querySelector = function (sel) {
    if (sel === "#preview-content-sec2") return sec2;
    return origQuerySelector(sel);
  };
  documentStub.dispatch("click", {
    target: extLink,
    button: 0,
    preventDefault: () => {}
  });
  assert.equal(dialog.open, true);
  assert.equal(fragmentScrollWasOpen, true, "Cached modal opens before scrolling to fragment");
  assert.deepEqual(telemetryPauses, [true, false, true]);

  // 9. A page can be added once at a time, and a failure can be tried again
  const status = dialog.querySelector(".link-preview-copy-status");
  const label = addButton.querySelector(".link-preview-add-label");
  const openInRill = dialog.querySelector(".link-preview-open-rill");
  const add = () => documentStub.dispatch("click", { target: addButton, preventDefault: () => {} });
  const adds = () => shinyInputs.filter(({ name }) => name === "link_preview_add");
  const answer = async result => {
    shinyHandlers["rill-link-preview"]({ request_id: adds().at(-1).value.request_id, ...result });
    await new Promise(resolve => setImmediate(resolve));
  };
  assert.equal(addButton.hidden, false, "A page with a reading view can be added");
  assert.equal(openInRill.hidden, true);
  add();
  add();
  assert.equal(adds().length, 1, "A second click doesn't send the page twice");
  assert.equal(adds()[0].value.url, "https://example.com/guide#sec2");
  assert.equal(label.textContent, "Adding…");
  await answer({ ok: false });
  assert.equal(addButton.textContent, "Add to Library");
  assert.match(status.textContent, /couldn't add this page/);

  // 10. An added page stays open, offers itself in Rill, and is known from then on
  documentStub.activeElement = addButton;
  add();
  await answer({ ok: true, in_library: true, entry_id: "entry-new", document_id: "doc-new" });
  assert.equal(dialog.open, true);
  assert.equal(body.innerHTML, "<p>Rendered clean reading view.</p>", "The Reader keeps their place");
  assert.equal(status.textContent, "Added to your Library.");
  assert.equal(addButton.hidden, true);
  assert.equal(openInRill.hidden, false);
  assert.equal(openInRill.focused, true, "Focus moves on from the button that went away");
  assert.equal(api.closeModal(), true);
  assert.deepEqual(telemetryPauses, [true, false, true, false]);

  api.openModal(api.previewTarget(extLink));
  assert.equal(addButton.hidden, true, "An added page isn't offered again");
  documentStub.dispatch("click", { target: openInRill, preventDefault: () => {} });
  assert.equal(selectedEntries.at(-1)[0], "entry-new");

  // 11. A page the server let go of is fetched again next time
  documentStub.dispatch("click", { target: otherLink, button: 0, preventDefault: () => {} });
  const requests = () => shinyInputs.filter(({ name }) => name === "link_preview_request");
  shinyHandlers["rill-link-preview"]({
    request_id: requests().at(-1).value.request_id,
    ok: true,
    url: "https://example.com/other",
    can_add: true,
    html: "<p>Other page.</p>"
  });
  await new Promise(resolve => setImmediate(resolve));
  add();
  await answer({ ok: false, expired: true, message: "Close it and open the link again." });
  assert.equal(status.textContent, "Close it and open the link again.");
  assert.equal(api.closeModal(), true);
  const before = requests().length;
  documentStub.dispatch("click", { target: otherLink, button: 0, preventDefault: () => {} });
  assert.equal(requests().length, before + 1);
  assert.equal(addButton.hidden, true, "Nothing to add until the page is back");
})().catch(err => {
  console.error(err);
  process.exit(1);
});
