// The passages behind an answer. Each number in an answer lights up its claim,
// and the words it rests on when the story is beside it. Choosing one opens a
// card and takes the story there, and closing the card takes it back.
(function () {
  const calm = () => window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  const asSheet = () => window.matchMedia("(max-width: 767.98px)").matches;
  const article = () => document.getElementById("reader-document");
  const pane = () => document.querySelector(".reader-scroll");
  const card = () => document.getElementById("passage-card");
  const part = name => card().querySelector(`[data-card="${name}"]`);
  const answerOf = mark => mark.closest(".shiny-chat-message");
  const marksIn = answer => Array.from(answer?.querySelectorAll("rill-passage") || []);
  const isHere = mark => Boolean(mark.dataset.documentId) &&
    mark.dataset.documentId === article()?.dataset.documentId;
  const isOpen = () => Boolean(card()?.matches(":popover-open"));

  // Whether the Reader can see the story while Ask Rill is open.
  const beside = () => Boolean(article()) && !article().closest("[inert]") &&
    pane().clientWidth > 0 && article().getClientRects().length > 0;

  // Lighting up -------------------------------------------------------------

  const blocks = "p, li, dd, td, th, blockquote, pre, figcaption, h1, h2, h3, h4, h5, h6";

  // The claim a number stands behind, in the paragraph before it.
  function findClaim(mark) {
    const block = mark.closest(blocks);
    const claim = window.rillBareText(mark.dataset.claim || "");
    if (!block || !claim) return null;
    const { text, places } = window.rillTextPlaces(block, node =>
      node.parentElement.closest("rill-passage") ||
      !(mark.compareDocumentPosition(node) & Node.DOCUMENT_POSITION_PRECEDING));
    const start = text.lastIndexOf(claim);
    if (start < 0) return null;
    const range = document.createRange();
    range.setStart(...places[start]);
    const [node, offset] = places[start + claim.length - 1];
    range.setEnd(node, offset + 1);
    return range;
  }

  const findQuote = (mark, story) => isHere(mark)
    ? window.rillFindPassage(mark.dataset.quote, null, story) : null;

  let lit = null;

  function light(mark) {
    if (lit === mark) return;
    dim();
    lit = mark;
    mark.classList.add("is-lit");
    const claim = window.CSS?.highlights && findClaim(mark);
    if (claim) CSS.highlights.set("rill-claim", new Highlight(claim));
    const quote = beside() && findQuote(mark);
    if (quote) window.rillMarkPassage(quote);
    used = answerOf(mark);
    if (shown === used) lightMargin();
    else schedule();
  }

  function lightMargin() {
    const number = lit && isHere(lit) && shown === answerOf(lit) && lit.dataset.number;
    marginMarks().forEach(one => one.classList.toggle("is-lit", one.textContent === number));
  }

  function dim() {
    if (!lit) return;
    lit.classList.remove("is-lit");
    lit = null;
    window.CSS?.highlights?.delete("rill-claim");
    window.CSS?.highlights?.delete("rill-passage");
    lightMargin();
  }

  // The numbers ---------------------------------------------------------------

  // An answer can only name a passage. This page supplies the button. The chat
  // reuses the element for the next passage, which can be in another story.
  customElements.define("rill-passage", class extends HTMLElement {
    static observedAttributes = ["data-number", "data-label", "data-quote"];
    connectedCallback() {
      if (!this.firstChild) {
        const button = document.createElement("button");
        button.type = "button";
        button.className = "passage-number";
        button.setAttribute("aria-haspopup", "dialog");
        // A joiner, so the number stays on the line of the words before it.
        this.append("\u2060", button);
      }
      this.draw();
    }
    attributeChangedCallback() { this.draw(); }
    disconnectedCallback() {
      if (opened === this) close(true);
      if (lit === this) dim();
      schedule();
    }
    draw() {
      if (!this.firstChild) return;
      const { number, label } = this.dataset;
      this.lastChild.textContent = number || "";
      this.lastChild.setAttribute("aria-label", `Passage ${number}. ${label}`);
      schedule();
    }
  });

  const numberAt = target => target.closest?.("rill-passage > button")?.parentElement;

  document.addEventListener("pointerover", event => {
    const mark = event.pointerType === "mouse" && numberAt(event.target);
    if (mark && !isOpen()) light(mark);
  });
  document.addEventListener("pointerout", event => {
    if (event.pointerType === "mouse" && numberAt(event.target) && !isOpen()) dim();
  });
  document.addEventListener("focusin", event => {
    const mark = numberAt(event.target);
    if (mark && !isOpen() && event.target.matches(":focus-visible")) light(mark);
  });
  document.addEventListener("focusout", event => {
    if (numberAt(event.target) && !isOpen()) dim();
  });

  // The card ------------------------------------------------------------------

  let opened = null;
  // Where the story was before the first passage, and whether the Reader has
  // moved it since.
  let reading = null;

  function open(mark) {
    opened = mark;
    fill(mark);
    if (!isOpen()) card().showPopover();
    dim();
    light(mark);
    mark.scrollIntoView({ block: "nearest" });
    place();
    visit(mark);
    part("label").focus({ preventScroll: true });
  }

  function fill(mark) {
    const { kind, label, quote, title, limits, host, url } = mark.dataset;
    const here = isHere(mark);
    const words = here ? findQuote(mark) : null;
    part("number").textContent = mark.dataset.number;
    part("label").textContent = label;
    part("quote").textContent = quote;
    // The story itself shows the words around a passage when it's in sight.
    const around = words && !beside() ? surroundings(words) : { before: "", after: "" };
    part("before").textContent = around.before;
    part("after").textContent = around.after;
    part("title").textContent = host && title !== host ? `${title} (${host})`
      : here ? "" : title || "";
    part("limits").textContent = limits || "";
    part("lost").hidden = !here || Boolean(words);
    const others = marksIn(answerOf(mark));
    ["previous", "next"].forEach(name => { part(name).hidden = others.length < 2; });
    part("highlight").hidden = !words || !window.rillHighlightRange;
    setHighlighted(words && window.rillRangeIsHighlighted?.(words));
    part("show").hidden = !words || beside();
    part("stay").hidden = !words || !beside();
    part("story").hidden = kind !== "library" || here;
    const page = part("page");
    page.hidden = !/^https?:\/\//i.test(url || "");
    if (page.hidden) page.removeAttribute("href");
    else page.href = url;
  }

  function setHighlighted(done) {
    part("highlight").disabled = Boolean(done);
    part("highlight").querySelector("span:last-child").textContent =
      done ? "Highlighted" : "Highlight";
  }

  // The rest of the paragraph on either side, cut at a word.
  function surroundings(range, most = 160) {
    const block = range.startContainer.parentElement.closest(blocks) || article();
    const text = (from, to) => {
      const side = document.createRange();
      side.selectNodeContents(block);
      if (from) side.setStart(from[0], from[1]);
      if (to) side.setEnd(to[0], to[1]);
      const copy = side.cloneContents();
      copy.querySelectorAll(".story-note, .my-highlight").forEach(note => note.remove());
      return copy.textContent.replace(/\s+/g, " ");
    };
    const before = text(null, [range.startContainer, range.startOffset]);
    const after = block.contains(range.endContainer)
      ? text([range.endContainer, range.endOffset], null) : "";
    return {
      before: before.length > most ? `… ${before.slice(-most).replace(/^\S*\s/, "")}` : before,
      after: after.length > most ? `${after.slice(0, most).replace(/\s\S*$/, "")} …` : after
    };
  }

  function place() {
    const box = card();
    if (asSheet()) box.removeAttribute("style");
    else placeBeside(box);
    // The keyboard can scroll a long passage.
    const words = box.querySelector("blockquote");
    words.toggleAttribute("tabindex", words.scrollHeight > words.clientHeight);
    if (words.hasAttribute("tabindex")) words.tabIndex = 0;
  }

  function placeBeside(box) {
    const from = opened.getBoundingClientRect();
    const panel = document.getElementById("reader_agent_sidebar").getBoundingClientRect();
    box.style.width = `${Math.min(400, panel.width - 24)}px`;
    const below = window.innerHeight - from.bottom - 16 >= box.offsetHeight;
    const top = below ? from.bottom + 8 : from.top - box.offsetHeight - 8;
    const left = Math.min(from.left - 24, panel.right - box.offsetWidth - 12);
    box.style.top = `${Math.max(8, top)}px`;
    box.style.left = `${Math.max(panel.left + 12, left)}px`;
  }

  // Take the story to the passage, unless it's already in sight.
  function visit(mark) {
    const range = beside() && findQuote(mark);
    if (!range) return;
    reading ||= { top: pane().scrollTop, moved: false };
    const at = range.getBoundingClientRect();
    const view = pane().getBoundingClientRect();
    if (at.top < view.top + 48 || at.bottom > view.bottom - 48) window.rillScrollToRange(range);
  }

  function close(stay = false) {
    if (!isOpen()) return;
    const mark = opened;
    const hadFocus = card().contains(document.activeElement);
    card().hidePopover();
    opened = null;
    if (!stay) {
      dim();
      if (reading && !reading.moved) {
        pane().scrollTo({ top: reading.top, behavior: calm() ? "auto" : "smooth" });
      }
      if (hadFocus) mark.lastChild?.focus({ preventScroll: true });
    }
    reading = null;
  }

  function step(by) {
    const marks = marksIn(answerOf(opened));
    open(marks[(marks.indexOf(opened) + by + marks.length) % marks.length]);
  }

  // The Reader took over, so leave the story where they put it.
  ["wheel", "touchmove", "keydown", "pointerdown"].forEach(type =>
    document.addEventListener(type, event => {
      if (reading && pane()?.contains(event.target)) reading.moved = true;
    }, { passive: true, capture: true }));

  // A press beside the card closes it. Under a sheet, that's all it does.
  let swallow = false;
  document.addEventListener("pointerdown", event => {
    swallow = false;
    if (!isOpen() || card().contains(event.target) || numberAt(event.target)) return;
    swallow = asSheet();
    close();
  }, true);
  document.addEventListener("click", event => {
    if (!swallow) return;
    swallow = false;
    event.preventDefault();
    event.stopImmediatePropagation();
  }, true);

  document.addEventListener("keydown", event => {
    if (!isOpen()) return;
    if (event.key === "Escape") {
      event.preventDefault();
      event.stopImmediatePropagation();
      close();
      return;
    }
    if (!card().contains(event.target)) return;
    if (event.key === "ArrowLeft" || event.key === "ArrowRight") {
      if (part("next").hidden) return;
      event.preventDefault();
      step(event.key === "ArrowLeft" ? -1 : 1);
    } else if (event.key === "Tab") {
      // Leaving the card by keyboard goes back to its number.
      const stops = Array.from(card().querySelectorAll(
        'button:not(:disabled), a[href], blockquote[tabindex="0"]'))
        .filter(one => one.getClientRects().length);
      const at = stops.indexOf(document.activeElement);
      if (event.shiftKey ? at <= 0 : at === stops.length - 1) {
        event.preventDefault();
        close();
      }
    }
  }, true);

  document.addEventListener("click", event => {
    const mark = numberAt(event.target);
    if (mark) {
      if (opened === mark) close();
      else open(mark);
      return;
    }
    const action = event.target.closest?.("#passage-card [data-card]")?.dataset.card;
    if (action === "previous") step(-1);
    else if (action === "next") step(1);
    else if (action === "close") close();
    else if (action === "stay") stayHere();
    else if (action === "show") showInStory();
    else if (action === "story") openStory();
    else if (action === "highlight") {
      const words = findQuote(opened);
      if (words) window.rillHighlightRange(words, opened.dataset.quote);
      setHighlighted(Boolean(words));
      part("label").focus({ preventScroll: true });
    }
  });

  function stayHere() {
    const range = findQuote(opened);
    close(true);
    if (range) window.rillFocusRange(range);
  }

  // Ask Rill covers the story, so it steps aside and leaves a way back.
  function showInStory() {
    const mark = opened;
    const { quote, documentId } = mark.dataset;
    close(true);
    dim();
    window.rillShowArticle();
    window.rillWhenUncovered(() => {
      if (documentId !== article()?.dataset.documentId) return;
      window.rillShowPassage(quote);
      leaveWayBack(mark);
    });
  }

  function openStory() {
    const mark = opened;
    const { entryId, documentId } = mark.dataset;
    close(true);
    dim();
    window.rillStartAtPassage(mark, () => window.rillSelectEntry(
      entryId, null, "story_list", { document_id: documentId }
    ));
    window.rillShowArticle();
  }

  // Back to the answer --------------------------------------------------------

  const wayBack = () => document.getElementById("back-to-answer");
  let cameFrom = null;

  const panelIsOpen = () =>
    Boolean(document.querySelector('.reader-agent-trigger[aria-expanded="true"]'));

  function leaveWayBack(mark) {
    if (!wayBack() || panelIsOpen()) return;
    cameFrom = { mark, documentId: article().dataset.documentId };
    wayBack().hidden = false;
  }

  function forgetWayBack() {
    cameFrom = null;
    if (wayBack()) wayBack().hidden = true;
  }

  window.rillBackToAnswer = function (button) {
    const { mark } = cameFrom || {};
    forgetWayBack();
    window.rillOpenAskRill(button);
    if (!mark?.isConnected) return;
    // Opening the panel moves focus to its title.
    const until = performance.now() + 1000;
    (function settle() {
      if (document.activeElement?.id !== "reader-agent-title" && performance.now() < until) {
        window.requestAnimationFrame(settle);
        return;
      }
      mark.scrollIntoView({ block: "center" });
      mark.lastChild.focus({ preventScroll: true });
    })();
  };

  // In the margin of the story ------------------------------------------------

  const margin = () => document.getElementById("passage-margin");
  const marginMarks = () => Array.from(margin()?.children || []);
  let shown = null;
  let newest = null;
  let used = null;
  let waiting = 0;

  function schedule() {
    if (waiting) return;
    waiting = window.requestAnimationFrame(() => {
      waiting = 0;
      drawMargin();
      document.querySelectorAll("rill-answer").forEach(answer => answer.countSources?.());
    });
  }

  // The answer whose numbers stand in the margin: the one the Reader last pointed
  // into, until a newer one quotes this story.
  function currentAnswer() {
    const quotes = answer => marksIn(answer).some(isHere);
    const last = Array.from(document.querySelectorAll("#reader_chat .shiny-chat-message"))
      .filter(quotes).pop() || null;
    if (last !== newest) used = null;
    newest = last;
    return used?.isConnected && quotes(used) ? used : newest;
  }

  function marginMark(number) {
    const button = document.createElement("button");
    button.type = "button";
    button.className = "passage-number";
    button.textContent = number;
    button.title = "Go to this claim in the answer";
    // The number in the answer does the same, and is in reading order there.
    button.tabIndex = -1;
    button.addEventListener("pointerenter", () => { if (!isOpen()) light(button.mark); });
    button.addEventListener("pointerleave", () => { if (!isOpen()) dim(); });
    button.addEventListener("click", () => {
      button.mark.scrollIntoView({ block: "center", behavior: calm() ? "auto" : "smooth" });
      button.mark.lastChild.focus({ preventScroll: true });
      light(button.mark);
    });
    return button;
  }

  function drawMargin() {
    if (!margin()) return;
    shown = panelIsOpen() && beside() ? currentAnswer() : null;
    const view = shown && pane().getBoundingClientRect();
    const room = shown && article().getBoundingClientRect().left - view.left;
    if (!shown || room < 30) {
      margin().replaceChildren();
      return;
    }
    const story = window.rillStoryText();
    const first = new Map();
    marksIn(shown).filter(isHere).forEach(mark => {
      if (!first.has(mark.dataset.number)) first.set(mark.dataset.number, mark);
    });
    const places = Array.from(first, ([number, mark]) => {
      const line = findQuote(mark, story)?.getClientRects()[0];
      return line && { number, mark, top: line.top + line.height / 2 - view.top + pane().scrollTop };
    }).filter(Boolean).sort((a, b) => a.top - b.top);
    // The same button for the same number, so the pointer stays on it.
    const buttons = new Map(marginMarks().map(one => [one.textContent, one]));
    let last = -Infinity;
    const next = places.map(({ number, mark, top }) => {
      const button = buttons.get(number) || marginMark(number);
      button.mark = mark;
      last = Math.max(top, last + 26);
      button.style.top = `${last}px`;
      button.style.left = `${Math.max(4, room - 32)}px`;
      return button;
    });
    const now = marginMarks();
    if (next.length !== now.length || next.some((one, index) => one !== now[index])) {
      margin().replaceChildren(...next);
    }
    lightMargin();
  }

  window.rillShowPassageCard = open;
  window.rillPassagesIn = marksIn;
  window.rillPassageIsHere = isHere;

  document.addEventListener("DOMContentLoaded", function () {
    if (!pane()) return;
    // Text size, images and panes all move the story's lines.
    const sizes = new ResizeObserver(() => {
      schedule();
      if (isOpen()) place();
    });
    sizes.observe(pane());
    sizes.observe(document.getElementById("reader_body"));
    window.jQuery?.(document).on("shiny:value.rillPassages", event => {
      if (event.name !== "reader_body") return;
      close(true);
      dim();
      forgetWayBack();
      window.setTimeout(schedule, 0);
    });
    // Opening Ask Rill another way leaves nothing to go back to.
    let open = panelIsOpen();
    new MutationObserver(() => {
      if (panelIsOpen() === open) return;
      open = !open;
      if (open) forgetWayBack();
      else close(true);
      schedule();
    }).observe(document.getElementById("rill-app"), {
      subtree: true, attributeFilter: ["aria-expanded"]
    });
    document.addEventListener("scroll", event => {
      if (isOpen() && !asSheet() && event.target.matches?.(".shiny-chat-messages")) place();
    }, true);
  });
})();
