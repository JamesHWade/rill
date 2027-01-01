// The Reader's own highlights and notes. The server keeps them and sends the ones
// in the open copy. A change shows here at once, and the server's answer settles
// it. notes.js puts them in the story.
(function () {
  const draftKey = "rill-note-drafts";
  const longestNote = 5000;
  // `saved` is what the server last sent. `pending` and `removed` are changes it
  // hasn't sent back yet, and `drafts` are the notes being written.
  let saved = [];
  let pending = [];
  const removed = new Map();
  let drafts = [];
  let source = null;
  let reader = null;
  let story = null;
  let changed = false;
  let ranges = new Map();
  const elements = new Map();

  // The Highlights page, when that is what the Reader sees: its rows, its place for
  // notes that aren't in one, and what the server last put on it.
  const rows = () => Array.from(document.querySelectorAll("#highlights_list [data-row]"));
  const row = id => rows().find(({ dataset }) => dataset.row === id);
  const unsaved = () => document.querySelector("#rill-highlights .unsaved-notes");
  function onPage() {
    const list = document.getElementById("highlights_list");
    return list ? list.firstElementChild : unsaved();
  }

  const template = name =>
    document.getElementById("reader-note-template").content.querySelector(name).cloneNode(true);
  const newId = () => window.crypto.randomUUID?.() ||
    Array.from(window.crypto.getRandomValues(new Uint8Array(16)),
      byte => byte.toString(16).padStart(2, "0")).join("");

  function redraw() {
    changed = true;
    window.rillUpdateNotes();
  }

  // Drafts --------------------------------------------------------------------

  // Going back to the first words is a change, too, once Rill may have saved others.
  const written = draft => draft.text.trim() !== draft.was || Boolean(draft.tries?.length);

  // They stay in this tab, so reloading the page doesn't lose what was written.
  function keepDrafts() {
    const kept = drafts.filter(written).map(({ saving, problem, ...draft }) => draft);
    try {
      if (kept.length) window.sessionStorage.setItem(draftKey, JSON.stringify(kept));
      else window.sessionStorage.removeItem(draftKey);
    } catch (_error) {
      // Without storage, a draft lasts as long as the page.
    }
  }

  function restoreDrafts() {
    let kept = [];
    try {
      kept = JSON.parse(window.sessionStorage.getItem(draftKey) || "[]");
    } catch (_error) {
      // Nothing to restore.
    }
    drafts = kept.filter(draft => draft.reader === reader);
  }

  // What the open story shows -------------------------------------------------

  const here = item => story
    ? item.entryId === story.dataset.entryId
    : saved.some(({ id }) => id === item.id);
  const plain = ({ id, entryId, documentId, passage, quote, occurrence }) =>
    ({ id, entryId, documentId, passage, quote, occurrence });

  function marks() {
    const list = saved.filter(one => !removed.has(one.id)).map(one => ({ ...one }));
    pending.filter(here).forEach(one => {
      if (!list.some(({ id }) => id === one.id)) list.push({ ...one });
    });
    drafts.filter(here).forEach(draft => {
      const marked = list.find(({ id }) => id === draft.id);
      if (marked) marked.draft = draft;
      // One for a new highlight, or for one that's gone, stays where its passage is.
      else if (draft.passage) list.push({ ...draft, draft, unmarked: true });
    });
    return list;
  }

  const button = (element, name) => element.querySelector(`[data-note="${name}"]`);

  // The same element for the same thing, so the Reader's cursor stays in it.
  function element(key, build) {
    if (!elements.has(key)) elements.set(key, build());
    return elements.get(key);
  }

  function handle(mark) {
    const found = element(`mark ${mark.id}`, () => {
      const made = template(".my-highlight");
      made.addEventListener("click", () => openMenu(mark.id, null, made));
      return made;
    });
    const quote = mark.quote.length > 80 ? `${mark.quote.slice(0, 80)}…` : mark.quote;
    const label = `Your highlight: “${quote}”`;
    if (found.textContent !== label) found.textContent = label;
    return found;
  }

  function note(mark) {
    const found = element(`note ${mark.id}`, () => {
      const made = template(".my-note");
      button(made, "edit").addEventListener("click", () => edit(mark.id));
      button(made, "delete").addEventListener("click", () => deleteNote(mark.id));
      return made;
    });
    const text = found.querySelector(".story-note-text");
    if (text.textContent !== mark.note) text.textContent = mark.note;
    return found;
  }

  function editor(draft) {
    const found = element(`draft ${draft.key}`, () => {
      const made = template(".my-note-editor");
      const field = made.querySelector("textarea");
      field.value = draft.text;
      field.addEventListener("input", () => {
        draft.text = field.value;
        keepDrafts();
        window.rillUpdateNotes();
      });
      field.addEventListener("keydown", event => {
        if (event.isComposing) return;
        if (event.key === "Enter" && (event.metaKey || event.ctrlKey)) {
          event.preventDefault();
          save(draft);
        } else if (event.key === "Escape") {
          event.preventDefault();
          event.stopPropagation();
          cancel(draft);
        }
      });
      button(made, "save").addEventListener("click", () => save(draft));
      button(made, "cancel").addEventListener("click", () => cancel(draft));
      return made;
    });
    const problem = found.querySelector(".my-note-problem");
    if (problem.textContent !== (draft.problem || "")) problem.textContent = draft.problem || "";
    found.querySelector("textarea").readOnly = Boolean(draft.saving);
    button(found, "cancel").disabled = Boolean(draft.saving);
    button(found, "save").textContent =
      draft.saving ? "Saving…" : draft.problem ? "Try again" : "Save";
    return found;
  }

  // What notes.js puts in the story: a button for each highlight, which only
  // shows when it has focus, and then its note or the box for one.
  function items(text) {
    ranges = new Map();
    const shown = new Set();
    const list = marks().flatMap(mark => {
      const range = window.rillFindPassage(mark.passage, mark.occurrence, text);
      if (range) ranges.set(mark.id, range);
      const cards = [];
      if (range && !mark.unmarked) cards.push(handle(mark));
      if (mark.draft) cards.push(editor(mark.draft));
      else if (range && mark.note) cards.push(note(mark));
      cards.forEach(card => shown.add(card));
      // The highlight that took this one in is already yellow.
      const name = mark.unmarked && range && covering(range) ? null : "my-highlight";
      return cards.map(card => ({ card, range, name }));
    });
    elements.forEach((card, key) => { if (!shown.has(card)) elements.delete(key); });
    return list;
  }

  // The Highlights page shows a change in its own rows.
  function drawPage() {
    const shown = marks();
    rows().forEach(place => {
      const mark = shown.find(({ id }) => id === place.dataset.row);
      place.hidden = !mark;
      const card = mark?.draft ? editor(mark.draft) : null;
      const open = place.querySelector(".my-note-editor");
      if (open !== card) {
        open?.remove();
        if (card) place.querySelector(".highlight-row-passage").after(card);
      }
      const text = place.querySelector(".highlight-row-note");
      text.hidden = Boolean(card) || !mark?.note;
      if (text.textContent !== (mark?.note || "")) text.textContent = mark?.note || "";
      place.querySelector(".highlight-row-actions").hidden = Boolean(card);
      place.querySelector('[data-row-action="note"]').textContent =
        mark?.note ? "Edit note" : "Add a note";
    });
    document.querySelectorAll("#highlights_list .highlighted-story").forEach(section => {
      section.hidden = !section.querySelector("[data-row]:not([hidden])");
    });
    drawUnsaved();
  }

  // What the Reader wrote always has a place, even when its highlight has gone, was
  // never saved, or isn't in the search. One that's being saved may have a row in a
  // moment, so it doesn't move here first.
  function drawUnsaved() {
    const box = unsaved();
    const cards = drafts
      .filter(draft => !here(draft) && written(draft))
      .filter(draft => !draft.saving || box.contains(elements.get(`draft ${draft.key}`)))
      .map(draft => {
        const found = element(`unsaved ${draft.key}`, () => {
          const made = template(".unsaved-note");
          made.querySelector("span").textContent = draft.quote;
          return made;
        });
        const card = editor(draft);
        if (!found.contains(card)) found.append(card);
        return found;
      });
    box.querySelectorAll(".unsaved-note").forEach(one => {
      if (!cards.includes(one)) one.remove();
    });
    cards.forEach(card => { if (!box.contains(card)) box.append(card); });
    box.hidden = !cards.length;
  }

  // The server replaces the whole list. Until the new one is in, the page keeps
  // its height, and so its place. The cursor goes back to where it was.
  let cursor = null;

  function holdList() {
    const box = document.getElementById("highlights_list");
    const on = document.activeElement?.closest?.("#highlights_list :is(button, textarea)");
    box.style.minHeight = `${box.offsetHeight}px`;
    if (!on) return;
    const id = on.closest("[data-row]")?.dataset.row;
    const { entryId, rowAction } = on.dataset;
    const field = on.closest(".my-note-editor")?.querySelector("textarea");
    cursor = () => field ? field.isConnected && field
      : id ? row(id)?.querySelector(
        rowAction ? `[data-row-action="${rowAction}"]` : ".highlight-row-passage")
        : document.querySelector(
          `#highlights_list h2 [data-entry-id="${CSS.escape(entryId)}"]`);
  }

  // The element that had the cursor has gone.
  const adrift = () => document.activeElement === document.body ||
    document.activeElement?.classList.contains("reader-scroll");

  function releaseList() {
    document.getElementById("highlights_list")?.style.removeProperty("min-height");
    if (cursor && adrift()) {
      (cursor() || document.querySelector(".reader-scroll")).focus({ preventScroll: true });
    }
    cursor = null;
  }

  // Takes in what the server sent. TRUE when the story should be drawn again.
  function read(article) {
    const sent = document.getElementById("story-highlights");
    const next = !article ? onPage()
      : sent?.dataset.documentId === article.dataset.documentId ? sent : null;
    if (article !== story) {
      closeMenu();
      // Neither the passages nor the cursor's place are there anymore.
      ranges = new Map();
      cursor = null;
      story = article;
      // A box left open without a word in it closes with its story.
      drafts = drafts.filter(draft => draft.saving || written(draft));
      changed = true;
    }
    if (next !== source) {
      source = next;
      saved = !source ? [] : story ? Array.from(source.children, one => ({
        id: one.dataset.highlightId,
        entryId: story.dataset.entryId,
        documentId: story.dataset.documentId,
        passage: one.dataset.passage,
        quote: one.dataset.passage,
        occurrence: Number(one.dataset.occurrence),
        note: one.dataset.note || null
      })) : Array.from(source.querySelectorAll("[data-row]"), one => ({
        id: one.dataset.row,
        entryId: one.querySelector("[data-entry-id]").dataset.entryId,
        documentId: one.dataset.documentId,
        passage: one.querySelector(".highlight-row-passage").textContent.trim(),
        quote: one.querySelector(".highlight-row-passage").textContent.trim(),
        occurrence: Number(one.dataset.occurrence),
        note: one.querySelector(".highlight-row-note").textContent || null
      }));
      if (source) {
        pending = pending.filter(one => !one.settled);
        removed.forEach((settled, id) => { if (settled) removed.delete(id); });
        const { reader: sentTo } = (story ? source : unsaved()).dataset;
        if (reader !== sentTo) {
          reader = sentTo;
          restoreDrafts();
        }
      }
      changed = true;
    }
    const answer = changed;
    changed = false;
    if (answer && source && !story) {
      drawPage();
      releaseList();
    }
    return answer;
  }

  // Talking to the server -----------------------------------------------------

  const waiting = new Map();

  function send(action, details) {
    return new Promise(resolve => {
      const lost = { ok: false, lost: true };
      if (window.rillUiAudit?.().connectionState !== "connected") {
        resolve(lost);
        return;
      }
      const request = newId();
      const settle = result => {
        window.clearTimeout(timer);
        waiting.delete(request);
        resolve(result);
      };
      const timer = window.setTimeout(() => settle(lost), 10000);
      waiting.set(request, settle);
      window.Shiny.setInputValue(
        "highlight_action", { ...details, action, request }, { priority: "event" }
      );
    });
  }

  let noticeBox = null;
  let undoing = null;

  function say(message, { undo = null, error = false } = {}) {
    undoing = undo;
    noticeBox?.show(message, { undo, error });
  }

  // `undo` is what the server calls the change.
  function sayUndo(message, undo, undone = () => {}) {
    say(message, { undo: async () => {
      const result = await send("undo", { undo });
      if (result.ok) {
        undone();
        noticeBox.hide();
        document.querySelector(".reader-scroll").focus({ preventScroll: true });
      } else if (result.message) say(result.message, { error: true });
      else say("Rill couldn't undo that. Try again.", { undo: undoing, error: true });
    }});
  }

  // Changes -------------------------------------------------------------------

  const covers = (one, range) =>
    one.compareBoundaryPoints(Range.START_TO_START, range) <= 0 &&
    one.compareBoundaryPoints(Range.END_TO_END, range) >= 0;

  // The highlight that already covers this range, if any.
  function covering(range) {
    return Array.from(ranges).find(([id, one]) =>
      saved.some(mark => mark.id === id) && covers(one, range))?.[0];
  }

  // Highlights what the Reader selected, or opens a box for a note on it.
  window.rillHighlight = function (withNote = false) {
    const selected = window.rillSelectedPassage();
    if (!selected || !source) return false;
    const { range, ...words } = selected;
    const within = covering(range);
    window.rillDropSelection();
    window.rillShowNotes();
    noticeBox?.hide();
    const { entryId, documentId } = story.dataset;
    const mark = { ...words, id: newId(), entryId, documentId };
    if (withNote && within) edit(within);
    else if (withNote) write({ ...mark, isNew: true, text: "", was: "" });
    else if (!within) highlight(mark);
    return true;
  };

  // Highlights words that Rill quoted.
  window.rillHighlightRange = function (range, quote) {
    const words = source && window.rillDescribePassage(range, quote);
    if (!words || window.rillRangeIsHighlighted(range)) return;
    delete words.range;
    window.rillShowNotes();
    const { entryId, documentId } = story.dataset;
    highlight({ ...words, id: newId(), entryId, documentId });
  };
  // One that's on its way to the server counts, too.
  window.rillRangeIsHighlighted = range => marks().some(({ id, unmarked }) =>
    !unmarked && ranges.has(id) && covers(ranges.get(id), range));

  const place = ({ id, documentId, passage, occurrence }) => ({
    highlight_id: id, document_id: documentId, passage, occurrence
  });

  async function highlight(mark) {
    pending.push(mark);
    redraw();
    const result = await send("save", place(mark));
    settle(mark, result);
    if (!result.ok) say(result.message || "Rill couldn't save that highlight. Try again.", { error: true });
  }

  // It stays on the page until the server sends the highlights again.
  function settle(mark, result) {
    mark.settled = true;
    if (!result.ok) pending = pending.filter(one => one !== mark);
    redraw();
    if (result.undo) sayUndo("Joined with a highlight you already had.", result.undo);
  }

  async function remove(id) {
    const mark = marks().find(one => one.id === id);
    if (!mark) return;
    const range = ranges.get(id);
    const listed = rows().filter(place => !place.hidden);
    const at = listed.indexOf(row(id));
    removed.set(id, false);
    const written = drafts.filter(draft => draft.id === id);
    const restore = () => {
      drafts.push(...written);
      keepDrafts();
      redraw();
    };
    drafts = drafts.filter(draft => draft.id !== id);
    keepDrafts();
    redraw();
    if (range && document.activeElement === document.body) window.rillFocusRange(range);
    if (at >= 0) focus((listed[at + 1] || listed[at - 1])?.dataset.row);
    const result = await send("remove", { highlight_id: id });
    if (result.ok) {
      removed.set(id, true);
      sayUndo(mark.note ? "Highlight and note removed." : "Highlight removed.", result.undo, restore);
    } else {
      removed.delete(id);
      restore();
      say(result.message || "Rill couldn't remove that highlight. Try again.", { error: true });
    }
  }

  function write(draft) {
    draft.key = newId();
    draft.reader = reader;
    drafts.push(draft);
    keepDrafts();
    redraw();
    const card = elements.get(`draft ${draft.key}`);
    card?.querySelector("textarea").focus();
    // The buttons below the box should show, too.
    const pane = document.querySelector(".reader-scroll");
    const hidden = card
      ? card.getBoundingClientRect().bottom + 16 - pane.getBoundingClientRect().bottom
      : 0;
    if (hidden > 0) pane.scrollTop += hidden;
  }

  function edit(id) {
    const open = drafts.find(draft => draft.id === id);
    if (open) {
      elements.get(`draft ${open.key}`)?.querySelector("textarea").focus();
      return;
    }
    const mark = marks().find(one => one.id === id);
    if (mark) write({ ...plain(mark), text: mark.note || "", was: mark.note || "" });
  }

  function forget(draft) {
    drafts = drafts.filter(one => one !== draft);
    keepDrafts();
  }

  function cancel(draft) {
    if (draft.saving) return;
    const range = ranges.get(draft.id);
    forget(draft);
    redraw();
    if (range) window.rillFocusRange(range);
    else focus(draft.id);
    if (adrift()) document.querySelector(".reader-scroll").focus({ preventScroll: true });
    if (written(draft)) {
      say("Note discarded.", { undo: () => { noticeBox.hide(); write(draft); } });
    }
  }

  async function save(draft) {
    const text = draft.text.trim();
    if (draft.saving) return;
    // Notes that were joined can be longer, and stay so.
    const longest = Math.max(longestNote, draft.was.length);
    if (text.length > longest) {
      draft.problem = `This note can have ${longest.toLocaleString("en-US")} characters. ` +
        `It has ${text.length.toLocaleString("en-US")}.`;
      redraw();
      return;
    }
    // `was` is what this replaces. Another device may have written something else
    // since, and that stays. The server may also save this without its answer getting
    // here, so the next try names each one before it, even after a reload.
    const { tries = [] } = draft;
    const was = [...tries, draft.was].filter(Boolean);
    draft.tries = [text, ...tries.filter(one => one !== text)];
    keepDrafts();
    const sendNew = () => send("save", { ...place(draft), note: text, was });
    const card = elements.get(`draft ${draft.key}`);
    const writing = card.contains(document.activeElement);
    draft.saving = true;
    draft.problem = null;
    redraw();
    let result = draft.isNew
      ? await sendNew()
      : await send("note", { highlight_id: draft.id, note: text, was });
    if (result.gone && !draft.isNew) {
      // The highlight has joined another since the box was opened, or was removed.
      draft.isNew = true;
      draft.id = newId();
      keepDrafts();
      result = await sendNew();
    }
    draft.saving = false;
    if (!result.ok) {
      draft.problem = result.lost
        ? "Not saved, because Rill isn't connected. Your text is still here, even if you " +
          "reload this tab."
        : `${result.message || "Not saved. Rill couldn't reach its database."} ` +
          "Your text is still here.";
      redraw();
      if (writing && adrift()) card.querySelector("textarea").focus({ preventScroll: true });
      if (card.contains(document.activeElement)) {
        card.closest(".unsaved-note")?.scrollIntoView({ block: "nearest" });
      }
      return;
    }
    const inside = card.contains(document.activeElement) || (writing && adrift());
    forget(draft);
    const mark = { ...plain(draft), note: text || null };
    saved = saved.map(one => (one.id === draft.id ? { ...one, note: mark.note } : one));
    if (draft.isNew) {
      pending.push(mark);
      settle(mark, result);
    } else {
      redraw();
      if (result.undo) sayUndo("Note deleted.", result.undo);
    }
    if (inside && !story && !row(draft.id)) {
      // Its row comes with the next list.
      cursor = () => {
        row(draft.id)?.scrollIntoView({ block: "nearest" });
        return row(draft.id)?.querySelector(".highlight-row-passage");
      };
    } else if (inside) focus(draft.id);
  }

  async function deleteNote(id) {
    const result = await send("note", { highlight_id: id, note: null });
    if (result.ok) {
      saved = saved.map(one => (one.id === id ? { ...one, note: null } : one));
      redraw();
      focus(id);
      sayUndo("Note deleted.", result.undo);
    } else say(result.message || "Rill couldn't delete that note. Try again.", { error: true });
  }

  function focus(id) {
    const place = id && row(id);
    if (place) {
      place.querySelector(".highlight-row-passage").focus({ preventScroll: true });
      return;
    }
    const card = elements.get(`note ${id}`);
    if (card) card.focus({ preventScroll: true });
    else if (ranges.has(id)) window.rillFocusRange(ranges.get(id));
  }

  // Scrolls to a highlight. TRUE when it's in the story.
  function show(id) {
    const range = ranges.get(id);
    if (!range) return false;
    window.rillShowNotes();
    window.rillScrollToRange(range);
    focus(id);
    return true;
  }

  // The menu on a highlight ---------------------------------------------------

  let chosen = null;
  const menu = () => document.getElementById("highlight-actions");

  function openMenu(id, line, opener = null) {
    const mark = marks().find(one => one.id === id);
    if (!mark || !menu()) return;
    chosen = { id, quote: mark.quote, opener };
    const label = mark.note ? "Edit note" : "Add a note";
    const write = menu().querySelector('[data-highlight="note"]');
    write.setAttribute("aria-label", label);
    write.querySelector(".label-long").textContent = label;
    write.querySelector(".label-short").textContent = mark.note ? "Edit note" : "Note";
    window.rillPlaceMenu(menu(), line ? [line] : Array.from(ranges.get(id).getClientRects()));
    if (opener) write.focus({ preventScroll: true });
  }

  function closeMenu() {
    if (!menu() || menu().hidden) return false;
    const { opener } = chosen;
    const inside = menu().contains(document.activeElement);
    menu().hidden = true;
    chosen = null;
    if (inside && opener?.isConnected) opener.focus({ preventScroll: true });
    return true;
  }
  window.rillCloseHighlightMenu = closeMenu;

  window.rillChooseHighlight = function (action) {
    const { id, quote } = chosen;
    closeMenu();
    if (action === "link") window.rillLinkPassage(id);
    else if (action === "note") edit(id);
    else if (action === "remove") remove(id);
    else {
      navigator.clipboard.writeText(quote).then(
        () => say("Copied."),
        () => say("Your browser blocked copying.", { error: true })
      );
    }
  };

  document.addEventListener("click", function (event) {
    if (!event.target.closest || event.target.closest("#highlight-actions, .my-highlight")) return;
    closeMenu();
    if (!event.target.closest("#reader-document") || !window.rillNotesShown() ||
        event.target.closest("a, button, summary, input, textarea, .story-note, .article-footer") ||
        !window.getSelection().isCollapsed) return;
    const { clientX: x, clientY: y } = event;
    for (const [id, range] of ranges) {
      const line = window.rillStoryPieces(range)
        .flatMap(piece => Array.from(piece.getClientRects()))
        .find(({ left, right, top, bottom }) =>
          x >= left && x <= right && y >= top - 3 && y <= bottom + 3);
      if (line && !drafts.some(draft => draft.id === id)) {
        openMenu(id, line);
        return;
      }
    }
  });

  document.addEventListener("click", function (event) {
    const button = event.target.closest?.("#rill-highlights [data-row-action]");
    if (!button) return;
    const id = button.closest("[data-row]").dataset.row;
    if (button.dataset.rowAction === "remove") remove(id);
    else edit(id);
  });

  // The copy the Reader highlighted, when the story has changed since.
  window.rillShowHighlightedCopy = function (button) {
    window.rillStartAtHighlight(button, () => {
      window.Shiny?.setInputValue(
        "highlighted_copy",
        { highlight_id: button.dataset.highlightId, nonce: Math.random() },
        { priority: "event" }
      );
    });
  };

  window.rillHighlights = {
    read, items, show, holdsFocus: () => Boolean(cursor && unsaved())
  };

  document.addEventListener("DOMContentLoaded", function () {
    const box = document.getElementById("reader-notice");
    if (!box) return;
    noticeBox = window.rillNotice(box, () => { undoing = null; });
    box.querySelector(".rill-notice-undo").addEventListener("click", () => undoing?.());
    window.Shiny?.addCustomMessageHandler("rill-highlight-result", result => {
      waiting.get(result.request)?.(result);
    });
    window.jQuery?.(document).on("shiny:disconnected.rillHighlights", () => {
      waiting.forEach(settle => settle({ ok: false, lost: true }));
    }).on("shiny:value.rillHighlights", event => {
      if (event.name === "highlights_list") holdList();
    });
  });
})();
