// Notes on a story: Rill's, which the server sends apart from the article, and
// the Reader's own, which highlights.js keeps. Each goes in the margin beside the
// passage it marks, or under that paragraph when there's no room beside it.
(function () {
  const storageKey = "rill-story-notes";
  const article = () => document.getElementById("reader-document");
  const pane = () => document.querySelector(".reader-scroll");
  const root = document.documentElement;
  // What stands in the story now, in reading order. Each has the element, the
  // `range` it is about, and the `name` of its color.
  let placed = [];
  let rills = [];
  let placedFrom = null;
  let placedIn = null;
  // Pictures load after the notes are placed, and push the text below them down.
  const height = new ResizeObserver(() => sync());

  try {
    root.dataset.storyNotes = window.localStorage.getItem(storageKey) || "shown";
  } catch (_error) {
    root.dataset.storyNotes = "shown";
  }
  const shown = () => root.dataset.storyNotes !== "hidden";

  // The paragraph, list, table or quotation the passage ends in.
  function blockOf(range) {
    let block = null;
    for (
      let node = range.endContainer.parentElement;
      node && node !== article();
      node = node.parentElement
    ) {
      if (node.matches("p, ul, ol, dl, pre, table, figure, blockquote, h1, h2, h3, h4, h5, h6")) {
        block = node;
      }
    }
    return block;
  }

  const priorities = {
    "rill-note": 0, "rill-note-active": 2, "my-highlight": 1, "my-highlight-active": 3
  };

  function mark(name, ranges) {
    if (!window.CSS?.highlights) return;
    if (!ranges.length) {
      CSS.highlights.delete(name);
      return;
    }
    // A highlight and its note have the same range.
    const pieces = Array.from(new Set(ranges)).flatMap(range => window.rillStoryPieces(range));
    const highlight = new Highlight(...pieces);
    highlight.priority = priorities[name];
    CSS.highlights.set(name, highlight);
  }

  function paint() {
    ["rill-note", "my-highlight"].forEach(name => {
      const ranges = placed.filter(item => item.range && item.name === name);
      mark(name, shown() ? ranges.map(({ range }) => range) : []);
    });
    emphasize();
  }

  // While the Reader is on a note, its passage stands out.
  function emphasize() {
    ["rill-note", "my-highlight"].forEach(name => {
      const on = placed.filter(item => item.range && item.name === name &&
        (item.card.matches(":hover") || item.card.contains(document.activeElement)));
      mark(`${name}-active`, shown() ? on.map(({ range }) => range) : []);
    });
  }

  function follow(card) {
    ["pointerenter", "pointerleave", "focusin", "focusout"].forEach(type => {
      card.addEventListener(type, emphasize);
    });
    card.isFollowed = true;
  }

  function clear() {
    placed.forEach(({ card }) => card.remove());
    placed = [];
    placedIn = null;
    paint();
  }

  const inOrder = (a, b) => {
    if (!a.range || !b.range) return Number(!a.range) - Number(!b.range);
    return a.range.compareBoundaryPoints(Range.START_TO_START, b.range) ||
      a.range.compareBoundaryPoints(Range.END_TO_END, b.range);
  };

  // Moving an element would take the Reader's cursor out of it, so each stays
  // where it is unless something else belongs there.
  function place() {
    const text = window.rillStoryText();
    const next = rills
      .map(card => ({
        card, range: window.rillFindPassage(card.dataset.passage, null, text), name: "rill-note"
      }))
      .filter(({ range }) => range)
      .concat(window.rillHighlights.items(text))
      .sort(inOrder);
    placed.forEach(({ card }) => {
      if (!next.some(item => item.card === card)) card.remove();
    });
    const last = new Map();
    next.forEach(({ card, range }) => {
      if (!card.isFollowed) follow(card);
      const block = range && blockOf(range);
      const before = last.get(block) || block;
      if (before) {
        if (before.nextElementSibling !== card) before.after(card);
      } else if (!article().contains(card)) {
        article().insertBefore(card, article().querySelector(".article-footer"));
      }
      last.set(block, card);
    });
    placed = next;
    paint();
  }

  // Notes in the margin line up with their passages without covering each other.
  function arrange() {
    const scroll = pane();
    if (!scroll) return;
    if (!article()) {
      scroll.classList.remove("notes-beside");
      return;
    }
    const style = getComputedStyle(root);
    const rem = parseFloat(style.fontSize);
    const measure = parseFloat(style.getPropertyValue("--measure")) * rem *
      (parseFloat(style.getPropertyValue("--text-scale")) || 1);
    const notes = placed.filter(({ card }) => card.matches(".story-note"));
    const beside = shown() && notes.length > 0 && scroll.clientWidth >= measure + 19 * rem;
    if (scroll.classList.contains("notes-beside") !== beside) {
      scroll.classList.toggle("notes-beside", beside);
    }
    const top = article().getBoundingClientRect().top;
    let free = 0;
    notes.forEach(({ card, range }) => {
      if (!beside) {
        card.style.removeProperty("top");
        return;
      }
      const at = Math.max(free, range ? range.getBoundingClientRect().top - top : 0);
      card.style.top = `${at}px`;
      free = at + card.offsetHeight + rem;
    });
  }

  function syncToggle() {
    const toggle = document.querySelector(".story-notes-toggle");
    if (!toggle) return;
    const pressed = String(shown());
    if (toggle.getAttribute("aria-pressed") !== pressed) {
      toggle.setAttribute("aria-pressed", pressed);
    }
    if (toggle.hidden !== !placed.length) toggle.hidden = !placed.length;
  }

  // Where the otter is between this stone and the next one.
  function float() {
    const path = document.querySelector(".reader-path");
    const scroll = pane();
    const otter = path?.querySelector(".path-otter");
    const here = path?.querySelector('[aria-current="true"]');
    // A phone keeps the stones for its swipes and doesn't show them.
    if (!otter || !scroll || !path.getClientRects().length) return;
    if (otter.hidden !== !here) otter.hidden = !here;
    if (!here) return;
    const stones = Array.from(path.querySelectorAll(".path-stone"));
    const at = stone => parseFloat(stone.style.left) / 100;
    const from = at(here);
    const next = stones[stones.indexOf(here) + 1];
    const to = next ? at(next) - 0.08 : 0.97;
    const share = from + (to - from) * window.rillArticleProgress();
    const water = path.querySelector(".path-filled");
    const total = water.getTotalLength();
    let low = 0;
    let high = total;
    while (high - low > 0.5) {
      const middle = (low + high) / 2;
      if (water.getPointAtLength(middle).x < share * 230) low = middle;
      else high = middle;
    }
    water.style.strokeDasharray = `${low} 999`;
    otter.style.left = `${share * 100}%`;
    otter.style.top = `${(water.getPointAtLength(low).y / 36) * 100}%`;
  }

  let waiting = null;
  function sync() {
    window.cancelAnimationFrame(waiting);
    // A box that lost the cursor to a new list gets it back before the next key.
    if (window.rillHighlights.holdsFocus()) update();
    else waiting = window.requestAnimationFrame(update);
  }

  function update() {
    window.cancelAnimationFrame(waiting);
    const story = article();
    if (story && !startsIn(story) && !leaves(story)) startAt = null;
    const sent = document.getElementById("story-notes");
    const source = story && sent?.dataset.documentId === story.dataset.documentId ? sent : null;
    // A box that's open in the story may have a place on the Highlights page, which
    // comes next, so the story lets go of it first.
    if (!story && placedIn) clear();
    const changed = window.rillHighlights.read(story);
    if (source !== placedFrom) {
      placedFrom = source;
      rills = source ? Array.from(source.children, note => note.cloneNode(true)) : [];
    } else if (!changed && story === placedIn) {
      finish();
      return;
    }
    if (!story) {
      height.disconnect();
    } else {
      place();
      if (placedIn !== story) {
        placedIn = story;
        height.disconnect();
        height.observe(story);
      }
    }
    finish();
  }

  function finish() {
    arrange();
    syncToggle();
    float();
    openAtPassage();
  }

  // highlights.js calls this after the Reader changes something of theirs.
  window.rillUpdateNotes = update;

  // Opens a story at a passage: the one behind a pick, one that an answer quotes,
  // or one of the Reader's highlights.
  let startAt = null;
  const startsIn = story => startAt &&
    (startAt.documentId === story.dataset.documentId || startAt.entryId === story.dataset.entryId);

  // The story that was open when the Reader chose a passage in another one. It can
  // draw again before the other one arrives.
  const leaves = story => startAt?.from === story.dataset.entryId;

  function openAtPassage() {
    // Until the other story arrives, the one that is open has nothing to show.
    if (!startAt || startAt.opened || !placedIn || !startsIn(placedIn)) return;
    if (startAt.quote) {
      // A pick has notes, which move the passage when they arrive.
      if (startAt.noted && !placedFrom) return;
      window.rillShowPassage(startAt.quote);
    } else if (!window.rillHighlights.show(startAt.highlightId)) return;
    const opening = startAt;
    opening.opened = true;
    // Opening a story moves focus to its heading, which would undo this.
    window.setTimeout(() => { if (startAt === opening) startAt = null; }, 500);
  }

  window.rillOpensAtPassage = () =>
    document.activeElement?.matches("#reader-document .linked-passage") ||
    Boolean(startAt) && (!article() || Boolean(startsIn(article())));

  // Rill turned the story down, so the next one opens at its top.
  window.rillForgetPassage = () => { startAt = null; };

  window.rillStartAtPassage = function (button, open) {
    startAt = {
      documentId: button.dataset.documentId,
      quote: button.dataset.quote,
      noted: !button.matches("rill-passage"),
      from: article()?.dataset.entryId
    };
    open();
  };

  window.rillStartAtHighlight = function (button, open) {
    const { entryId, highlightId } = button.dataset;
    const opening = { entryId, highlightId };
    startAt = opening;
    // The highlight may have gone since the page was drawn.
    window.setTimeout(() => { if (startAt === opening) startAt = null; }, 10000);
    open();
  };

  window.rillToggleNotes = function () {
    showNotes(!shown());
  };

  function showNotes(show) {
    root.dataset.storyNotes = show ? "shown" : "hidden";
    try {
      window.localStorage.setItem(storageKey, root.dataset.storyNotes);
    } catch (_error) {
      // The choice still applies until the page reloads.
    }
    paint();
    sync();
  }
  window.rillNotesShown = shown;
  window.rillShowNotes = () => { if (!shown()) showNotes(true); };

  function sendRating(name, details) {
    window.Shiny?.setInputValue(
      name,
      { ...details, nonce: Math.random() },
      { priority: "event" }
    );
  }

  // One tap saves. Pressing the same choice again, or Undo, takes it back.
  window.rillRate = function (button) {
    const section = button.closest(".pick-rating");
    const value = button.dataset.value;
    const rating = value && value !== section.dataset.rating ? value : "";
    section.dataset.rating = rating;
    section.querySelectorAll(".pick-rating-choice").forEach(choice => {
      choice.setAttribute("aria-pressed", String(choice.dataset.value === rating));
    });
    // Undo disappears with the choice, so focus goes back to the buttons.
    if (!value) section.querySelector(".pick-rating-choice").focus({ preventScroll: true });
    const { issueId, cardId } = section.dataset;
    if (issueId) sendRating("rate_issue", { issue_id: issueId, rating: rating || null });
    else sendRating("rate_pick", { card_id: cardId, rating: rating || null });
  };

  window.rillRateNote = function (button) {
    const note = button.closest(".story-note");
    const dropped = note.classList.toggle("is-dropped");
    arrange();
    note.querySelector(dropped ? ".story-note-undo" : ".story-note-drop")
      .focus({ preventScroll: true });
    sendRating("rate_note", {
      card_id: document.getElementById("story-notes")?.dataset.cardId,
      passage: note.dataset.passage,
      rating: dropped ? "not_helpful" : null
    });
  };

  // The first note below the top of the page, or the first of all.
  window.rillNextNote = function () {
    const notes = placed.filter(({ card, range }) => range && card.matches(".story-note"));
    if (!notes.length) return false;
    window.rillShowNotes();
    const current = notes.findIndex(({ card }) => card.contains(document.activeElement));
    const line = pane().getBoundingClientRect().top + pane().clientHeight / 3 + 8;
    const below = notes.findIndex(({ range }) => range.getBoundingClientRect().top > line);
    const next = current >= 0
      ? (current + 1) % notes.length
      : Math.max(0, below);
    const { card, range } = notes[next];
    window.rillScrollToRange(range);
    card.focus({ preventScroll: true });
    return true;
  };

  document.addEventListener("DOMContentLoaded", function () {
    const surface = document.querySelector(".reader-surface");
    if (!surface) return;
    new MutationObserver(sync).observe(surface, { childList: true, subtree: true });
    new ResizeObserver(sync).observe(pane());
    pane().addEventListener("scroll", float, { passive: true });
    document.addEventListener("rill:text-settings", sync);
    document.fonts?.ready.then(sync);
  });
})();
