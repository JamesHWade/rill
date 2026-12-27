// Passages: shows one that an answer cites, and asks about one the Reader
// selects. The server decides what counts as a passage of the story.
(function () {
  const longestPassage = 2000;
  const invisible = /[\s\p{Z}\p{Cf}]/u;
  const article = () => document.getElementById("reader-document");
  const outsideStory = node =>
    node.parentElement?.closest(".article-footer, .story-note");

  // The story's characters without spacing, and where each one stands.
  function storyCharacters(root) {
    const texts = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, node =>
      outsideStory(node) ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT);
    const places = [];
    let text = "";
    for (let node = texts.nextNode(); node; node = texts.nextNode()) {
      for (let offset = 0; offset < node.data.length; offset += 1) {
        if (invisible.test(node.data[offset])) continue;
        text += node.data[offset];
        places.push([node, offset]);
      }
    }
    return { text, places };
  }

  function findPassage(quote) {
    const wanted = Array.from(quote).filter(c => !invisible.test(c)).join("");
    if (!article() || !wanted) return null;
    const { text, places } = storyCharacters(article());
    const start = text.indexOf(wanted);
    if (start < 0 || text.indexOf(wanted, start + 1) >= 0) return null;
    const range = document.createRange();
    range.setStart(...places[start]);
    const [node, offset] = places[start + wanted.length - 1];
    range.setEnd(node, offset + 1);
    return range;
  }

  function markPassage(range) {
    if (window.CSS?.highlights) {
      const highlight = new Highlight(range);
      highlight.priority = 1;
      CSS.highlights.set("rill-passage", highlight);
    } else {
      window.getSelection().removeAllRanges();
      window.getSelection().addRange(range);
    }
  }

  // On a phone, Ask Rill covers the article until it has closed.
  function whenUncovered(then, deadline = performance.now() + 1000) {
    if (!article()?.closest("[inert]") || performance.now() > deadline) then();
    else window.requestAnimationFrame(() => whenUncovered(then, deadline));
  }

  function showPassage(quote) {
    const range = findPassage(quote);
    if (!range) return;
    markPassage(range);
    scrollToRange(range);
    // A screen reader carries on from the passage.
    const block = range.startContainer.parentElement.closest(
      "p, li, h2, h3, h4, h5, h6, pre, blockquote, td, th, figcaption, #reader-document"
    );
    if (!block.hasAttribute("tabindex")) block.tabIndex = -1;
    block.focus({ preventScroll: true });
  }

  function scrollToRange(range) {
    const pane = document.querySelector(".reader-scroll");
    const calm = window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    pane.scrollBy({
      top: range.getBoundingClientRect().top - pane.getBoundingClientRect().top -
        pane.clientHeight / 3,
      behavior: calm ? "auto" : "smooth"
    });
  }

  window.rillFindPassage = findPassage;
  window.rillShowPassage = showPassage;
  window.rillScrollToRange = scrollToRange;

  // An answer can only name a passage. This page supplies the button.
  customElements.define("rill-passage", class extends HTMLElement {
    connectedCallback() {
      if (this.firstChild) return;
      const button = document.createElement("button");
      button.type = "button";
      button.className = "evidence-show";
      button.textContent = "Show in story";
      this.append(button);
    }
  });

  document.addEventListener("click", function (event) {
    // The chat reuses the element for the next passage, so ask it each time.
    const cited = event.target.closest?.(".evidence-show")?.closest("rill-passage");
    if (cited) {
      const { documentId, quote } = cited.dataset;
      if (!documentId || documentId !== article()?.dataset.documentId) return;
      // The popover floats outside the panel and can cover the passage.
      document.querySelector('#reader_chat .shiny-aside-pill[aria-expanded="true"]')?.click();
      window.rillShowArticle();
      whenUncovered(() => {
        if (documentId === article()?.dataset.documentId) showPassage(quote);
      });
    } else if (event.target.closest?.("#reader-document")) {
      window.CSS?.highlights?.delete("rill-passage");
    }
  });

  // The selected words of the story, without any note of Rill's among them.
  function storySelection(selection, range) {
    const copy = range.cloneContents();
    const notes = copy.querySelectorAll(".story-note");
    if (!notes.length) return selection.toString().trim();
    notes.forEach(note => note.replaceWith(" "));
    return copy.textContent.trim();
  }

  // What the Reader has selected in the story, or null.
  function selectedPassage() {
    const selection = window.getSelection();
    if (!article() || selection.isCollapsed || !selection.rangeCount) return null;
    const range = selection.getRangeAt(0);
    const quote = storySelection(selection, range);
    if (
      quote.length < 3 || quote.length > longestPassage ||
      ![range.startContainer, range.endContainer].every(node =>
        article().contains(node) && !outsideStory(node))
    ) return null;
    return { quote, range };
  }

  const actions = () => document.getElementById("passage-actions");

  function hideActions() {
    if (actions()) actions().hidden = true;
  }

  function placeActions() {
    const bar = actions();
    const selected = selectedPassage();
    if (!bar || !selected) {
      hideActions();
      return;
    }
    bar.hidden = false;
    const pane = bar.parentElement;
    const bounds = pane.getBoundingClientRect();
    const lines = Array.from(selected.range.getClientRects())
      .filter(line => line.width > 0);
    const first = lines[0];
    const last = lines[lines.length - 1];
    // A phone puts its own menu above the selection, so this goes below it.
    const above = window.matchMedia("(hover: hover)").matches &&
      first.top - bounds.top > bar.offsetHeight + 12;
    const line = above ? first : last;
    const top = above ? line.top - bar.offsetHeight - 8 : line.bottom + 12;
    const left = line.left + (line.width - bar.offsetWidth) / 2;
    const room = pane.clientWidth - bar.offsetWidth - 8;
    bar.style.top = `${top - bounds.top + pane.scrollTop}px`;
    bar.style.left = `${Math.max(8, Math.min(room, left - bounds.left))}px`;
  }

  let selecting = null;
  let pressed = false;
  document.addEventListener("pointerdown", event => {
    pressed = event.pointerType === "mouse";
  });
  document.addEventListener("pointerup", () => {
    pressed = false;
    settle();
  });
  document.addEventListener("selectionchange", settle);

  // Wait until the selection is made: a mouse lets go, and a finger stops.
  function settle() {
    window.clearTimeout(selecting);
    if (!selectedPassage()) hideActions();
    else selecting = window.setTimeout(() => !pressed && placeActions(), 200);
  }

  function draft() {
    return document.querySelector("#reader_chat [contenteditable]")?.innerText.trim() || "";
  }

  // "explain" asks straight away. "ask" puts the passage in the question box.
  window.rillAskAboutPassage = function (action, trigger) {
    const selected = selectedPassage();
    if (!selected || !window.Shiny) return false;
    window.rillOpenAskRill(trigger || article(), action === "ask");
    window.Shiny.setInputValue(
      action === "explain" ? "ask_passage" : "quote_passage",
      { quote: selected.quote, draft: draft(), nonce: Math.random() },
      { priority: "event" }
    );
    window.getSelection().removeAllRanges();
    hideActions();
    return true;
  };

  window.rillCopyAnswer = async function (button) {
    const label = button.querySelector("span");
    const before = label.textContent;
    try {
      await navigator.clipboard.writeText(button.dataset.answer);
      label.textContent = "Copied";
    } catch (_error) {
      label.textContent = "Your browser blocked copying";
    }
    window.setTimeout(() => { label.textContent = before; }, 2000);
  };
})();
