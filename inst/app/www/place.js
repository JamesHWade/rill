// Keeps the Reader's place in a pick they haven't finished, so that looking at the
// other picks costs them nothing. It lasts as long as the tab, and what it keeps is
// a position and none of the story's words.
(function () {
  "use strict";

  const key = "rill-pick-places";
  const kept = 12;
  const blocks = ":is(p, li, h2, h3, h4, pre, figure, table, blockquote)";
  // Rill's notes and the Reader's own come and go, so they don't count.
  const extras = ".story-note, .my-highlight, .article-footer";
  let places = new Map();
  let settled = null;
  // Where the story stays while its notes and pictures arrive.
  let holding = null;
  let notice = null;

  const article = () => document.getElementById("reader-document");
  const pane = () => document.querySelector(".reader-scroll");
  // The copy that's open, when it's one of Rill's picks. A copy never changes, so a
  // place in it stays true.
  const pick = () => article()?.dataset.selectionSurface === "orientation" &&
    article().dataset.documentId;
  const textOf = story => Array.from(story.querySelectorAll(blocks))
    .filter(block => !block.closest(extras));
  const isStarted = id => places.get(id)?.block !== undefined;

  function load() {
    try {
      places = new Map(JSON.parse(window.sessionStorage.getItem(key) || "[]"));
    } catch (_error) {
      // Without storage, a place lasts as long as the page.
    }
  }

  function keep(id, place) {
    places.delete(id);
    places.set(id, place);
    while (places.size > kept) places.delete(places.keys().next().value);
    try {
      window.sessionStorage.setItem(key, JSON.stringify([...places]));
    } catch (_error) {
      // It's still here for this page.
    }
  }

  // The passage at the top of the pane, and how far into it the Reader is. A story
  // they reached the end of starts from the top again.
  function remember() {
    const id = pick();
    if (!id || places.get(id)?.finished) return;
    if (window.rillArticleProgress() > 0.95) return keep(id, { finished: true });
    const top = pane().getBoundingClientRect().top;
    const all = textOf(article());
    const block = all.findIndex(node => node.getBoundingClientRect().bottom > top);
    const box = all[block]?.getBoundingClientRect();
    // The first one counts once they're half a screen into it.
    if (!box || (!block && top - box.top < pane().clientHeight / 2)) {
      return places.has(id) && keep(id, {});
    }
    keep(id, { block, into: (top - box.top) / Math.max(1, box.height) });
  }

  // Leaving right after a scroll comes before the pause that remember() waits for.
  function rememberNow() {
    if (!settled) return;
    window.clearTimeout(settled);
    settled = null;
    remember();
  }

  function stay() {
    if (!holding?.block.isConnected) return letGo();
    const box = holding.block.getBoundingClientRect();
    pane().scrollTop += box.top + holding.into * box.height - pane().getBoundingClientRect().top;
  }

  const sizes = new ResizeObserver(() => { if (holding) stay(); });

  function letGo() {
    window.clearTimeout(holding?.timer);
    holding = null;
    sizes.disconnect();
  }

  function resume() {
    letGo();
    notice?.hide();
    const place = places.get(pick());
    // Reading it again is a new start.
    if (place?.finished) keep(pick(), {});
    // A passage the Reader chose comes before the place they left.
    if (place?.block === undefined || window.rillOpensAtPassage?.()) return;
    const block = textOf(article())[place.block];
    if (!block) return;
    block.tabIndex = -1;
    holding = { block, into: place.into, timer: window.setTimeout(letGo, 3000) };
    stay();
    sizes.observe(article());
    notice?.show("Back where you left off.", { undo: true });
  }

  // app.js puts focus here instead of on the title.
  window.rillKeptPlace = () => holding?.block || null;

  function startOver() {
    letGo();
    notice.hide();
    keep(pick(), {});
    pane().scrollTop = 0;
    const title = document.querySelector(".article-header h1");
    title.tabIndex = -1;
    title.focus({ preventScroll: true });
  }

  // Opening a story marks it as read, but the page with all the picks can tell one
  // that the Reader left halfway.
  function label() {
    document.querySelectorAll('#rill-orientation .orientation-step[data-state="read"]')
      .forEach(function (step) {
        const state = step.querySelector(".orientation-step-state");
        const started = isStarted(step.dataset.documentId);
        step.classList.toggle("is-started", started);
        const text = started ? "Started" : "Read";
        if (state.textContent !== text) state.textContent = text;
      });
  }

  document.addEventListener("DOMContentLoaded", function () {
    const scroll = pane();
    const box = document.getElementById("place-notice");
    if (!scroll || !box) return;
    load();
    notice = window.rillNotice(box);
    document.getElementById("place-start-over").addEventListener("click", startOver);
    scroll.addEventListener("scroll", function () {
      window.clearTimeout(settled);
      settled = window.setTimeout(rememberNow, 120);
    }, { passive: true });
    ["click", "keydown", "touchend"].forEach(type =>
      document.addEventListener(type, rememberNow, { capture: true, passive: true }));
    ["popstate", "pagehide"].forEach(type => window.addEventListener(type, rememberNow));
    ["wheel", "touchstart", "pointerdown", "keydown"].forEach(type =>
      document.addEventListener(type, () => { if (holding) letGo(); }, { passive: true }));
    new MutationObserver(label).observe(
      document.getElementById("reader_header"), { childList: true, subtree: true });
  });
  document.addEventListener("rill:story", resume);
})();
