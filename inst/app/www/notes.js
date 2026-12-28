// Rill's notes on a story it picked. The server sends them apart from the
// article. Each goes in the margin beside the passage it marks, or under that
// paragraph when there's no room beside it.
(function () {
  const storageKey = "rill-story-notes";
  const article = () => document.getElementById("reader-document");
  const pane = () => document.querySelector(".reader-scroll");
  const root = document.documentElement;
  let placed = [];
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

  function mark(name, ranges, priority) {
    if (!window.CSS?.highlights) return;
    if (!ranges.length) {
      CSS.highlights.delete(name);
      return;
    }
    const highlight = new Highlight(...ranges);
    highlight.priority = priority;
    CSS.highlights.set(name, highlight);
  }

  function clear() {
    document.querySelectorAll("#reader-document .story-note").forEach(note => note.remove());
    placed = [];
    mark("rill-note", [], 0);
    mark("rill-note-active", [], 0);
  }

  function place(source) {
    clear();
    // Find every passage before the notes add text of their own.
    placed = Array.from(source.children, template => ({
      template, range: window.rillFindPassage(template.dataset.passage)
    }))
      .filter(({ range }) => range)
      .sort((a, b) => a.range.compareBoundaryPoints(Range.START_TO_START, b.range))
      .map(({ template, range }) => ({ note: template.cloneNode(true), range }));
    const last = new Map();
    placed.forEach(({ note, range }) => {
      const block = blockOf(range);
      if (block) (last.get(block) || block).after(note);
      else article().insertBefore(note, article().querySelector(".article-footer"));
      last.set(block, note);
      const point = () => mark("rill-note-active", [range], 2);
      const leave = () => mark("rill-note-active", [], 2);
      note.addEventListener("pointerenter", point);
      note.addEventListener("pointerleave", leave);
      note.addEventListener("focusin", point);
      note.addEventListener("focusout", leave);
    });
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
    const beside = shown() && placed.length > 0 && scroll.clientWidth >= measure + 19 * rem;
    if (scroll.classList.contains("notes-beside") !== beside) {
      scroll.classList.toggle("notes-beside", beside);
    }
    const top = article().getBoundingClientRect().top;
    let free = 0;
    placed.forEach(({ note, range }) => {
      if (!beside) {
        note.style.removeProperty("top");
        return;
      }
      const at = Math.max(free, range.getBoundingClientRect().top - top);
      note.style.top = `${at}px`;
      free = at + note.offsetHeight + rem;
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
    if (!otter || !scroll) return;
    if (otter.hidden !== !here) otter.hidden = !here;
    if (!here) return;
    const stones = Array.from(path.querySelectorAll(".path-stone"));
    const at = stone => parseFloat(stone.style.left) / 100;
    const from = at(here);
    const next = stones[stones.indexOf(here) + 1];
    const to = next ? at(next) - 0.08 : 0.97;
    const room = scroll.scrollHeight - scroll.clientHeight;
    const share = from + (to - from) * (room > 0 ? Math.min(1, scroll.scrollTop / room) : 0);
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
    waiting = window.requestAnimationFrame(function () {
      const source = document.getElementById("story-notes");
      const story = article();
      if (story && !startsIn(story)) startAt = null;
      const ready = source && story &&
        source.dataset.documentId === story.dataset.documentId;
      if (!ready) {
        if (placed.length) clear();
        height.disconnect();
      } else if (source.placedIn !== story) {
        source.placedIn = story;
        place(source);
        height.disconnect();
        height.observe(story);
      }
      mark("rill-note", shown() ? placed.map(({ range }) => range) : [], 0);
      arrange();
      syncToggle();
      float();
      if (ready) openAtPassage();
    });
  }

  // "Start from this passage" opens a story at the passage behind the pick.
  let startAt = null;
  const startsIn = story => startAt?.documentId === story.dataset.documentId;

  function openAtPassage() {
    if (!startAt || startAt.opened) return;
    const opening = startAt;
    opening.opened = true;
    window.rillShowPassage(opening.quote);
    // Opening a story moves focus to its heading, which would undo this.
    window.setTimeout(() => { if (startAt === opening) startAt = null; }, 500);
  }

  window.rillOpensAtPassage = () =>
    Boolean(startAt) && (!article() || startsIn(article()));

  // Rill turned the story down, so the next one opens at its top.
  window.rillForgetPassage = () => { startAt = null; };

  window.rillStartAtPassage = function (button, open) {
    startAt = { documentId: button.dataset.documentId, quote: button.dataset.quote };
    open();
  };

  window.rillToggleNotes = function () {
    root.dataset.storyNotes = shown() ? "hidden" : "shown";
    try {
      window.localStorage.setItem(storageKey, root.dataset.storyNotes);
    } catch (_error) {
      // The choice still applies until the page reloads.
    }
    sync();
  };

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
    if (!placed.length) return false;
    if (!shown()) window.rillToggleNotes();
    const current = placed.findIndex(({ note }) => note === document.activeElement);
    const line = pane().getBoundingClientRect().top + pane().clientHeight / 3 + 8;
    const below = placed.findIndex(({ range }) => range.getBoundingClientRect().top > line);
    const next = current >= 0
      ? (current + 1) % placed.length
      : Math.max(0, below);
    const { note, range } = placed[next];
    window.rillScrollToRange(range);
    note.focus({ preventScroll: true });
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
