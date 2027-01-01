// Passages: finds one in the story, shows one that an answer cites, and asks
// about one the Reader selects. The server decides what counts as a passage of
// the story.
(function () {
  const longestPassage = 2000;
  const invisible = /[\s\p{Z}\p{Cf}]/u;
  const article = () => document.getElementById("reader-document");
  const notes = ".story-note, .my-highlight";
  const outsideStory = node =>
    node.parentElement?.closest(`.article-footer, ${notes}`);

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

  // Where the story says this. Without an `occurrence`, it has to say it once.
  function findPassage(quote, occurrence = null, story = null) {
    const wanted = Array.from(quote).filter(c => !invisible.test(c)).join("");
    if (!article() || !wanted) return null;
    const { text, places } = story || storyCharacters(article());
    const starts = [];
    const enough = occurrence || 2;
    for (
      let at = text.indexOf(wanted);
      at >= 0 && starts.length < enough;
      at = text.indexOf(wanted, at + 1)
    ) starts.push(at);
    if (occurrence ? starts.length < occurrence : starts.length !== 1) return null;
    const start = starts[starts.length - 1];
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

  function showPassage(quote, occurrence = null) {
    const range = findPassage(quote, occurrence);
    if (!range) return;
    markPassage(range);
    scrollToRange(range);
    focusRange(range);
  }

  // A screen reader carries on from the passage.
  function focusRange(range) {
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

  // The parts of a range that belong to the story, one for each piece of text. A
  // note can stand between two paragraphs of a passage.
  function storyPieces(range) {
    const texts = document.createTreeWalker(
      range.commonAncestorContainer.nodeType === Node.TEXT_NODE
        ? range.commonAncestorContainer.parentNode
        : range.commonAncestorContainer,
      NodeFilter.SHOW_TEXT,
      node => outsideStory(node) || !range.intersectsNode(node) || !node.data.trim()
        ? NodeFilter.FILTER_REJECT : NodeFilter.FILTER_ACCEPT
    );
    const pieces = [];
    for (let node = texts.nextNode(); node; node = texts.nextNode()) {
      const piece = document.createRange();
      piece.setStart(node, node === range.startContainer ? range.startOffset : 0);
      piece.setEnd(node, node === range.endContainer ? range.endOffset : node.length);
      if (!piece.collapsed) pieces.push(piece);
    }
    return pieces;
  }

  window.rillStoryText = () => storyCharacters(article());
  window.rillStoryPieces = storyPieces;
  window.rillFindPassage = findPassage;
  window.rillShowPassage = showPassage;
  window.rillScrollToRange = scrollToRange;
  window.rillFocusRange = focusRange;

  // An answer can only name a passage. This page supplies the button. The chat
  // reuses the element for the next passage, which can be in another story.
  customElements.define("rill-passage", class extends HTMLElement {
    static observedAttributes = ["data-entry-id"];
    connectedCallback() {
      if (!this.firstChild) {
        const button = document.createElement("button");
        button.type = "button";
        button.className = "evidence-show";
        this.append(button);
      }
      this.label();
    }
    attributeChangedCallback() { this.label(); }
    label() {
      if (!this.firstChild) return;
      this.firstChild.textContent = this.dataset.entryId ? "Open story" : "Show in story";
    }
  });

  document.addEventListener("click", function (event) {
    // The chat reuses the element for the next passage, so ask it each time.
    const cited = event.target.closest?.(".evidence-show")?.closest("rill-passage");
    if (cited) {
      const { documentId, entryId, quote } = cited.dataset;
      if (entryId && documentId !== article()?.dataset.documentId) {
        document.querySelector('#reader_chat .shiny-aside-pill[aria-expanded="true"]')?.click();
        window.rillStartAtPassage(cited, () => window.rillSelectEntry(
          entryId, null, "story_list", { document_id: documentId }
        ));
        window.rillShowArticle();
        return;
      }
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

  // The selected words of the story, without any note among them.
  function storySelection(selection, range) {
    const copy = range.cloneContents();
    const among = copy.querySelectorAll(notes);
    if (!among.length) return selection.toString().trim();
    among.forEach(note => note.replaceWith(" "));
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

  // The first of a sorted list that passes, or how many there are.
  function firstPlace(places, passes) {
    let low = 0;
    let high = places.length;
    while (low < high) {
      const middle = (low + high) >> 1;
      if (passes(places[middle])) high = middle;
      else low = middle + 1;
    }
    return low;
  }

  // The selection as a highlight records it: the characters that show, and which
  // place it is when the story says the same thing more than once. It also has a
  // `range` without the spacing at its ends.
  window.rillSelectedPassage = function () {
    const selected = selectedPassage();
    if (!selected) return null;
    const { quote, range } = selected;
    const { text, places } = storyCharacters(article());
    const start = firstPlace(places, ([node, at]) => range.comparePoint(node, at) >= 0);
    const end = firstPlace(places, ([node, at]) => range.comparePoint(node, at + 1) > 0);
    if (end <= start) return null;
    const passage = text.slice(start, end);
    let occurrence = 0;
    for (let at = text.indexOf(passage); at >= 0 && at <= start; at = text.indexOf(passage, at + 1)) {
      occurrence += 1;
    }
    const exact = document.createRange();
    exact.setStart(...places[start]);
    exact.setEnd(places[end - 1][0], places[end - 1][1] + 1);
    return { quote, passage, occurrence, range: exact };
  };

  const actions = () => document.getElementById("passage-actions");

  function hideActions() {
    if (actions()) actions().hidden = true;
  }

  window.rillDropSelection = function () {
    window.getSelection().removeAllRanges();
    hideActions();
  };

  function placeActions() {
    const selected = selectedPassage();
    if (!actions() || !selected) hideActions();
    else placeMenu(actions(), Array.from(selected.range.getClientRects()));
  }

  // Shows a menu above the first of these lines, or below the last.
  function placeMenu(bar, found) {
    const lines = found.filter(line => line.width > 0);
    if (!lines.length) return;
    bar.hidden = false;
    const pane = bar.parentElement;
    const bounds = pane.getBoundingClientRect();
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
  window.rillPlaceMenu = placeMenu;

  // Pressing a button in a menu must not drop the selection it is about.
  document.addEventListener("mousedown", event => {
    if (event.target.closest?.(".passage-actions")) event.preventDefault();
  });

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
    window.rillDropSelection();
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
