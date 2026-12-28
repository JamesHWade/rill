// PROTOTYPE. A reader's own highlights and notes, kept only until the page closes.
(function () {
  const invisible = /[\s\p{Z}\p{Cf}]/u;
  const icon = {
    pen: '<svg viewBox="0 0 16 16" aria-hidden="true"><path d="M12.146.146a.5.5 0 0 1 .708 0l3 3a.5.5 0 0 1 0 .708l-10 10a.5.5 0 0 1-.168.11l-5 2a.5.5 0 0 1-.65-.65l2-5a.5.5 0 0 1 .11-.168zM11.207 2.5 13.5 4.793 14.793 3.5 12.5 1.207zm1.586 3L10.5 3.207 4 9.707V10h.5a.5.5 0 0 1 .5.5v.5h.5a.5.5 0 0 1 .5.5v.5h.293zm-9.761 5.175-.106.106-1.528 3.821 3.821-1.528.106-.106A.5.5 0 0 1 5 12.5V12h-.5a.5.5 0 0 1-.5-.5V11h-.5a.5.5 0 0 1-.468-.325"/></svg>',
    copy: '<svg viewBox="0 0 16 16" aria-hidden="true"><path fill-rule="evenodd" d="M4 2a2 2 0 0 1 2-2h8a2 2 0 0 1 2 2v8a2 2 0 0 1-2 2H6a2 2 0 0 1-2-2zm2-1a1 1 0 0 0-1 1v8a1 1 0 0 0 1 1h8a1 1 0 0 0 1-1V2a1 1 0 0 0-1-1zM2 5a1 1 0 0 0-1 1v8a1 1 0 0 0 1 1h8a1 1 0 0 0 1-1v-1h1v1a2 2 0 0 1-2 2H2a2 2 0 0 1-2-2V6a2 2 0 0 1 2-2h1v1z"/></svg>',
    trash: '<svg viewBox="0 0 16 16" aria-hidden="true"><path d="M5.5 5.5A.5.5 0 0 1 6 6v6a.5.5 0 0 1-1 0V6a.5.5 0 0 1 .5-.5m2.5 0a.5.5 0 0 1 .5.5v6a.5.5 0 0 1-1 0V6a.5.5 0 0 1 .5-.5m3 .5a.5.5 0 0 0-1 0v6a.5.5 0 0 0 1 0z"/><path d="M14.5 3a1 1 0 0 1-1 1H13v9a2 2 0 0 1-2 2H5a2 2 0 0 1-2-2V4h-.5a1 1 0 0 1-1-1V2a1 1 0 0 1 1-1H6a1 1 0 0 1 1-1h2a1 1 0 0 1 1 1h3.5a1 1 0 0 1 1 1zM4.118 4 4 4.059V13a1 1 0 0 0 1 1h6a1 1 0 0 0 1-1V4.059L11.882 4zM2.5 3h11V2h-11z"/></svg>',
    stars: '<svg viewBox="0 0 16 16" aria-hidden="true"><path d="M7.657 6.247c.11-.33.576-.33.686 0l.645 1.937a2.89 2.89 0 0 0 1.829 1.828l1.936.645c.33.11.33.576 0 .686l-1.937.645a2.89 2.89 0 0 0-1.828 1.829l-.645 1.936a.361.361 0 0 1-.686 0l-.645-1.937a2.89 2.89 0 0 0-1.828-1.828l-1.937-.645a.361.361 0 0 1 0-.686l1.937-.645a2.89 2.89 0 0 0 1.828-1.828zM3.794 1.148a.217.217 0 0 1 .412 0l.387 1.162c.173.518.579.924 1.097 1.097l1.162.387a.217.217 0 0 1 0 .412l-1.162.387A1.73 1.73 0 0 0 4.593 5.69l-.387 1.162a.217.217 0 0 1-.412 0L3.407 5.69A1.73 1.73 0 0 0 2.31 4.593l-1.162-.387a.217.217 0 0 1 0-.412l1.162-.387A1.73 1.73 0 0 0 3.407 2.31z"/></svg>',
    ask: '<svg viewBox="0 0 16 16" aria-hidden="true"><path d="M14 1a1 1 0 0 1 1 1v8a1 1 0 0 1-1 1H4.414A2 2 0 0 0 3 11.586l-2 2V2a1 1 0 0 1 1-1zM2 0a2 2 0 0 0-2 2v12.793a.5.5 0 0 0 .854.353l2.853-2.853A1 1 0 0 1 4.414 12H14a2 2 0 0 0 2-2V2a2 2 0 0 0-2-2z"/></svg>'
  };
  const article = () => document.getElementById("reader-document");
  const pane = () => document.querySelector(".reader-scroll");
  const outside = node => node.parentElement?.closest(".article-footer, .story-note");
  let mine = [], rills = [], editing = null, open = null, nextId = 1, last = null, failing = false;

  function characters() {
    const walker = document.createTreeWalker(article(), NodeFilter.SHOW_TEXT, node =>
      outside(node) ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT);
    const places = []; let text = "";
    for (let node = walker.nextNode(); node; node = walker.nextNode())
      for (let i = 0; i < node.data.length; i += 1)
        if (!invisible.test(node.data[i])) { text += node.data[i]; places.push([node, i]); }
    return { text, places };
  }
  function rangeOf(start, end, places) {
    const range = document.createRange();
    range.setStart(...places[start]); range.setEnd(places[end - 1][0], places[end - 1][1] + 1);
    return range;
  }
  function spanOf(quote, { text }) {
    const wanted = Array.from(quote).filter(c => !invisible.test(c)).join("");
    const start = text.indexOf(wanted);
    return start < 0 ? null : { start, end: start + wanted.length };
  }
  function selected() {
    const selection = window.getSelection();
    if (!article() || !selection.rangeCount || selection.isCollapsed) return null;
    const range = selection.getRangeAt(0);
    if (![range.startContainer, range.endContainer].every(n => article().contains(n) && !outside(n))) return null;
    const { places } = characters();
    let start = -1, end = -1;
    places.forEach(([node, i], at) => {
      const inside = range.comparePoint(node, i) === 0 && range.comparePoint(node, i + 1) === 0;
      if (inside) { if (start < 0) start = at; end = at + 1; }
    });
    return end - start < 3 ? null : { start, end, range };
  }
  const words = range => range.toString().replace(/\s+/g, " ").trim();

  function paint(name, ranges, priority) {
    if (!window.CSS?.highlights) return;
    if (!ranges.length) { CSS.highlights.delete(name); return; }
    const highlight = new Highlight(...ranges); highlight.priority = priority;
    CSS.highlights.set(name, highlight);
  }
  function blockOf(range) {
    let block = null;
    for (let n = range.endContainer.parentElement; n && n !== article(); n = n.parentElement)
      if (n.matches("p, ul, ol, pre, table, figure, blockquote, h2, h3, h4")) block = n;
    return block;
  }
  const element = (tag, name, html = "") => Object.assign(document.createElement(tag), { className: name, innerHTML: html });

  function rillCard(note) {
    const card = element("aside", "story-note", `<span class="story-note-label"><img src="${window.OTTER || "rill-assets/rill-otter-mark.png"}" alt="" width="20" height="20">${note.label}</span><p>${note.text}</p>`);
    card.setAttribute("aria-label", `Rill's note: ${note.label}`);
    return card;
  }
  function myCard(item) {
    const card = element("aside", "story-note is-mine", `<span class="story-note-label">${icon.pen}Your note</span>`);
    card.tabIndex = -1; card.dataset.id = item.id;
    if (window.SHOW_ACTIONS) card.classList.add("show-actions");
    if (editing === item.id) {
      const field = document.createElement("textarea");
      field.value = item.draft ?? item.note ?? ""; field.placeholder = "What do you want to remember?";
      field.setAttribute("aria-label", "Your note");
      field.addEventListener("input", () => { item.draft = field.value; });
      field.addEventListener("keydown", event => {
        if (event.key === "Enter" && (event.metaKey || event.ctrlKey)) save(item);
        if (event.key === "Escape") cancel(item);
        event.stopPropagation();
      });
      const form = element("div", "my-note-form", `<button type="button" class="save">${item.problem ? "Try again" : "Save"}</button><button type="button">Cancel</button>`);
      form.children[0].onclick = () => save(item); form.children[1].onclick = () => cancel(item);
      card.append(field);
      if (item.problem) card.append(element("p", "my-note-problem", item.problem));
      card.append(form);
    } else {
      const text = element("p", "story-note-text"); text.textContent = item.note;
      const actions = element("div", "my-note-actions", '<button type="button">Edit</button><button type="button">Delete</button>');
      actions.children[0].onclick = () => edit(item);
      actions.children[1].onclick = () => { const before = item.note; item.note = null; undoable("Note deleted.", () => { item.note = before; }); };
      card.append(text, actions);
    }
    return card;
  }

  function draw() {
    if (!article()) return;
    article().querySelectorAll(".story-note").forEach(n => n.remove());
    const story = characters();
    const hidden = document.documentElement.dataset.storyNotes === "hidden";
    const items = [
      ...rills.map(note => ({ ...spanOf(note.passage, story), note, rill: true })),
      ...mine.map(item => ({ start: item.start, end: item.end, item }))
    ].filter(i => i.end).sort((a, b) => a.start - b.start || a.end - b.end);
    items.forEach(i => { i.range = rangeOf(i.start, i.end, story.places); });
    paint("rill-note", hidden ? [] : items.filter(i => i.rill).map(i => i.range), 0);
    paint("mine", hidden ? [] : items.filter(i => i.item).map(i => i.range), 1);
    items.filter(i => i.item).forEach(i => { i.item.range = i.range; });
    const cards = items.filter(i => i.rill || i.item.note || editing === i.item.id);
    const after = new Map();
    cards.forEach(i => {
      i.card = i.rill ? rillCard(i.note) : myCard(i.item);
      const block = blockOf(i.range);
      (after.get(block) || block).after(i.card); after.set(block, i.card);
      const name = i.rill ? "rill-note-active" : "mine-active";
      i.card.addEventListener("pointerenter", () => paint(name, [i.range], 2));
      i.card.addEventListener("pointerleave", () => paint(name, [], 2));
    });
    const style = getComputedStyle(document.documentElement), rem = parseFloat(style.fontSize);
    const beside = !hidden && cards.length > 0 && pane().clientWidth >= parseFloat(style.getPropertyValue("--measure")) * rem + 19 * rem;
    pane().classList.toggle("notes-beside", beside);
    if (!beside) return;
    const top = article().getBoundingClientRect().top; let free = 0;
    cards.forEach(i => {
      const at = Math.max(free, i.range.getBoundingClientRect().top - top);
      i.card.style.top = `${at}px`; free = at + i.card.offsetHeight + rem;
    });
  }

  function add(withNote) {
    const at = selected(); if (!at) return;
    window.getSelection().removeAllRanges(); hide();
    const covered = mine.filter(m => m.start < at.end && m.end > at.start);
    const item = {
      id: nextId++, start: Math.min(at.start, ...covered.map(m => m.start)), end: Math.max(at.end, ...covered.map(m => m.end)),
      note: covered.map(m => m.note).filter(Boolean).join("\n\n") || null
    };
    const before = mine;
    mine = mine.filter(m => !covered.includes(m)).concat(item);
    if (withNote) item.before = before;
    if (withNote) edit(item); else draw();
    return item;
  }
  function edit(item) {
    editing = item.id; hide(); draw();
    article().querySelector(".is-mine textarea")?.focus({ preventScroll: true });
  }
  function save(item) {
    if (failing) { item.problem = "Not saved. Rill couldn't reach its database. Your text is still here."; draw(); return; }
    item.note = (item.draft ?? item.note ?? "").trim() || null; delete item.draft; delete item.problem; delete item.before; editing = null; draw();
  }
  // Cancel leaves the story as it was before Add a note.
  function cancel(item) { if (item.before) mine = item.before; delete item.draft; delete item.problem; editing = null; draw(); }
  function remove(item) {
    const before = mine; mine = mine.filter(m => m !== item); hide();
    undoable(item.note ? "Highlight and note removed." : "Highlight removed.", () => { mine = before; });
  }
  function undoable(message, undo) {
    document.querySelector(".hl-notice")?.remove(); draw();
    const notice = element("div", "hl-notice", `<span></span><button type="button">Undo</button>`);
    notice.setAttribute("role", "status"); notice.firstChild.textContent = message;
    notice.lastChild.onclick = () => { undo(); notice.remove(); draw(); };
    (window.NOTICE_HOME?.() || document.querySelector(".reader-surface") || pane()).append(notice);
    if (!window.HOLD_NOTICE) window.setTimeout(() => notice.remove(), 7000);
  }

  const bar = () => document.getElementById("passage-actions");
  const button = (glyph, long, short, act) => {
    const b = element("button", "", `${glyph}<span class="long">${long}</span><span class="short">${short}</span>`);
    b.type = "button"; b.onpointerdown = e => e.preventDefault(); b.onclick = act; return b;
  };
  function hide() { if (bar()) bar().hidden = true; open = null; }
  function show(range, buttons) {
    bar().replaceChildren(...buttons); bar().hidden = false;
    const box = bar().parentElement, bounds = box.getBoundingClientRect();
    const lines = Array.from(range.getClientRects()).filter(l => l.width > 0);
    const above = !window.TOUCH && window.matchMedia("(hover: hover)").matches && lines[0].top - bounds.top > bar().offsetHeight + 12;
    const line = above ? lines[0] : lines[lines.length - 1];
    bar().style.top = `${(above ? line.top - bar().offsetHeight - 8 : line.bottom + 12) - bounds.top + box.scrollTop}px`;
    const left = line.left + (line.width - bar().offsetWidth) / 2 - bounds.left;
    bar().style.left = `${Math.max(8, Math.min(box.clientWidth - bar().offsetWidth - 8, left))}px`;
  }
  const say = text => () => undoNote(text);
  function undoNote(text) {
    hide(); document.querySelector(".hl-notice")?.remove();
    const notice = element("div", "hl-notice", "<span></span>"); notice.style.padding = "12px 18px"; notice.firstChild.textContent = text;
    (window.NOTICE_HOME?.() || document.querySelector(".reader-surface") || pane()).append(notice);
    window.setTimeout(() => notice.remove(), 3500);
  }
  function selectionMenu() {
    const at = selected(); if (!at) return;
    show(at.range, [
      button('<span class="swatch"></span>', "Highlight", "Highlight", () => add(false)),
      button(icon.pen, "Add a note", "Note", () => add(true)),
      button(icon.stars, "Explain", "Explain", say("Explain asks Rill, as it does today.")),
      button(icon.ask, "Ask about this…", "Ask…", say("Ask opens the question box, as it does today."))
    ]);
  }
  function highlightMenu(item) {
    open = item;
    show(item.range, [
      button(icon.pen, item.note ? "Edit note" : "Add a note", item.note ? "Edit note" : "Note", () => edit(item)),
      button(icon.copy, "Copy", "Copy", () => { navigator.clipboard?.writeText(words(item.range)).catch(() => {}); undoNote("Copied."); }),
      button(icon.trash, "Remove", "Remove", () => remove(item))
    ]);
  }
  let wait = null, pressed = false;
  document.addEventListener("pointerdown", () => { pressed = true; });
  document.addEventListener("pointerup", () => { pressed = false; settle(); });
  document.addEventListener("selectionchange", settle);
  function settle() {
    window.clearTimeout(wait);
    if (!selected()) { if (!open) hide(); } else wait = window.setTimeout(() => !pressed && selectionMenu(), 150);
  }
  document.addEventListener("click", event => {
    if (event.target.closest?.("#passage-actions")) return;
    if (!event.target.closest?.("#reader-document") || event.target.closest(".story-note")) { if (!selected()) hide(); return; }
    if (selected()) return;
    const hit = mine.find(m => m.range && Array.from(m.range.getClientRects()).some(r =>
      event.clientX >= r.left && event.clientX <= r.right && event.clientY >= r.top - 3 && event.clientY <= r.bottom + 3));
    if (hit) highlightMenu(hit); else hide();
  });
  document.addEventListener("keydown", event => {
    if (event.target.closest?.("textarea, input")) return;
    if (event.key === "h" && selected()) { event.preventDefault(); event.stopImmediatePropagation(); add(false); }
    if (event.key === "Escape") hide();
  }, true);
  window.addEventListener("resize", draw);

  window.proto = {
    start(options) {
      rills = options.rills || []; const story = characters();
      mine = (options.mine || []).map(m => ({ id: nextId++, ...spanOf(m.quote, story), note: m.note || null }));
      draw();
    },
    select(quote) {
      const story = characters(), at = spanOf(quote, story), range = rangeOf(at.start, at.end, story.places);
      window.getSelection().removeAllRanges(); window.getSelection().addRange(range);
    },
    menuFor(index) { highlightMenu(mine[index]); },
    add, edit: index => edit(mine[index]), save: () => save(mine.find(m => m.id === editing)), remove: index => remove(mine[index]),
    fail(on) { failing = on; }, type(text) { const f = article().querySelector(".is-mine textarea"); f.value = text; f.dispatchEvent(new Event("input")); },
    toggle() { const root = document.documentElement; root.dataset.storyNotes = root.dataset.storyNotes === "hidden" ? "shown" : "hidden"; draw(); return root.dataset.storyNotes; },
    draw, state: () => mine.map(({ start, end, note }) => ({ start, end, note }))
  };
  window.rillFindPassage ||= () => null; window.rillToggleNotes ||= () => window.proto.toggle();
})();
