// What the Reader says about an Orientation. An answer saves as soon as they tap
// it, and their words when they choose Save. The server draws the page again
// whenever a story arrives or a pick is read, so what they said and what they're
// still writing live here, by the Orientation they are about.
(function () {
  const draftKey = "rill-orientation-words";
  const nothing = { stories: null, notes: null, missed: [], words: "" };
  // `saved` is what the server has and `shown` is what the page says. `draft` is
  // text that isn't saved yet, or null. `marked` is what the Reader crossed out,
  // for when they answer "Some" again. `cleared` is what Undo brings back.
  const states = new Map();
  const waiting = new Map();
  const drawn = new WeakSet();
  const calm = window.matchMedia("(prefers-reduced-motion: reduce)");
  // Drafts from storage that no panel has yet, by the Orientation they are about.
  let kept = {};
  let reader = null;
  let current = null;
  // Words from before that the told line has now, if any.
  let behind = null;
  // The box or button the Reader is in, and the Orientation it's about.
  let last = null;

  const panels = () => Array.from(document.querySelectorAll("[data-verdict]"));
  const panelOf = element => element.closest?.("[data-verdict]");
  const isTold = panel => panel.classList.contains("verdict-told");
  const isEmpty = said => !said.stories && !said.notes && !said.words;
  // An empty draft counts, too: it's an edit that takes saved words out.
  const unsaved = state => state.draft !== null && state.draft.trim() !== state.shown.words;

  function stateFor(about) {
    if (!states.has(about)) {
      states.set(about, {
        about, saved: nothing, shown: nothing, marked: null, draft: kept[about] ?? null,
        editing: false, saving: false, problem: null, cleared: null, latest: null, sent: null,
        wasHere: false, fromTold: false
      });
    }
    return states.get(about);
  }

  // Words about an Orientation that's gone from the page. They show under the
  // question of the one that replaced it. Once they're saved or deleted, they
  // stay there until the next one, which has its own to show.
  function late() {
    const here = panels().filter(panel => !isTold(panel)).map(panel => panel.dataset.verdict);
    if (!here.length) return null;
    const isIn = state => state.about === last?.about;
    const open = state => state.saving || unsaved(state) || (state.editing && isIn(state));
    const gone = Array.from(states.values()).filter(state =>
      state.wasHere && !here.includes(state.about) &&
        (open(state) || (state.fromTold && (state.shown.words || state.cleared))));
    // There's room for one. The words the Reader is in stay, then unsaved ones.
    return gone.find(isIn) ||
      gone.find(state => state === behind && open(state)) ||
      gone.findLast(open) || gone.at(-1) || null;
  }

  function stateOf(panel) {
    return isTold(panel) && behind ? behind : stateFor(panel.dataset.verdict);
  }

  // Rill can't save words about an Orientation it no longer has, such as after
  // the page loads again. They move to the box for the one on the page.
  function adoptWords(about, words) {
    const panel = panels().find(panel => !isTold(panel) && !panel.closest(".modal"));
    const state = panel && stateFor(panel.dataset.verdict);
    // They wait while that box has other words.
    if (!state || state.about === about || state.draft?.trim() || state.shown.words) return;
    if (words.trim()) state.draft = words;
    states.delete(about);
    delete kept[about];
    keepDrafts();
  }

  // Someone else can sign in to the same tab, and what one Reader wrote is
  // neither shown to another nor saved as theirs.
  function restoreDrafts(panel) {
    reader = panel.dataset.reader;
    try {
      const stored = JSON.parse(window.sessionStorage.getItem(draftKey) || "null");
      if (stored?.reader === reader) kept = stored.words;
      else window.sessionStorage.removeItem(draftKey);
    } catch (_error) {
      // Without storage, a draft lasts as long as the page.
    }
  }

  // Drafts stay in this tab, so reloading the page doesn't lose them.
  function keepDrafts() {
    kept = Object.fromEntries(Object.entries(kept).filter(([about]) => !states.has(about)));
    states.forEach(state => { if (unsaved(state)) kept[state.about] = state.draft; });
    try {
      if (Object.keys(kept).length) {
        window.sessionStorage.setItem(draftKey, JSON.stringify({ reader, words: kept }));
      } else window.sessionStorage.removeItem(draftKey);
    } catch (_error) {
      // The draft is still in the box.
    }
  }

  // The page says what the server has. Words the Reader is writing in place of
  // those are an edit, so the box stays open.
  function showSaved(state) {
    state.shown = state.saved;
    if (unsaved(state) && state.shown.words) state.editing = true;
  }

  // Saving --------------------------------------------------------------------

  // Each change carries everything said so far, so the last one decides.
  function send(state, change) {
    const request = String(Math.random()).slice(2);
    const said = { ...(state.latest ? state.sent : state.shown), ...change };
    state.latest = request;
    state.sent = said;
    // Until the server has new words, they stay in the box.
    state.shown = state.saving ? { ...said, words: state.shown.words } : said;
    state.problem = null;
    const timer = window.setTimeout(() => finish(false), 10000);
    function finish(ok, gone = false) {
      window.clearTimeout(timer);
      waiting.delete(request);
      if (ok) state.saved = said;
      if (state.latest !== request) return;
      state.latest = null;
      if (!ok) {
        state.problem = state.saving ? "words" : "answer";
        state.cleared = null;
      } else if (state.saving) {
        state.draft = null;
        state.editing = false;
      }
      state.saving = false;
      showSaved(state);
      if (gone && state.draft) adoptWords(state.about, state.draft);
      keepDrafts();
      update();
    }
    waiting.set(request, finish);
    if (window.rillUiAudit?.().connectionState !== "connected") {
      window.setTimeout(() => finish(false));
    } else {
      window.Shiny.setInputValue(
        "orientation_verdict", { about: state.about, request, ...said }, { priority: "event" }
      );
    }
    update();
  }

  function answer(state, change) {
    state.cleared = null;
    send(state, change);
  }

  function saveWords(state, panel) {
    if (state.saving || !unsaved(state)) return;
    state.fromTold = Boolean(panel) && isTold(panel);
    // Saving an empty box deletes the words, which Undo can bring back.
    if (!state.draft.trim()) {
      takeBack(state, { words: "" });
      return;
    }
    state.saving = true;
    answer(state, { words: state.draft.trim() });
  }

  function takeBack(state, change) {
    state.draft = null;
    state.editing = false;
    state.cleared = state.shown;
    send(state, change);
  }

  // Drawing -------------------------------------------------------------------

  const put = (element, text) => { if (element.textContent !== text) element.textContent = text; };
  const hide = (element, hidden) => { if (element.hidden !== hidden) element.hidden = hidden; };
  const press = (button, on) => {
    if (button.getAttribute("aria-pressed") !== String(on)) button.setAttribute("aria-pressed", on);
  };

  function promptFor(panel, { stories, notes }) {
    const prompts = JSON.parse(panel.dataset.prompts);
    const off = value => value === "some" || value === "no";
    const name = off(stories) && off(notes) ? "both" : off(stories) ? "stories"
      : off(notes) ? "notes" : stories || notes ? "good" : "open";
    return prompts[name] || prompts.open;
  }

  // What the line under the box says, and what it offers.
  function footFor(panel, state) {
    const told = isTold(panel);
    const { saved, shown } = state;
    if (state.saving) return ["Saving…"];
    if (state.problem === "words") {
      return ["Not saved. Your words are still here.", ["save", "Try again"]];
    }
    if (state.problem) return ["Not saved. It’s back to what Rill had. Try again."];
    if (state.cleared) {
      const [doing, done] = told ? ["Deleting…", "Deleted."] : ["Clearing…", "Cleared."];
      return [state.latest ? doing : done, ["undo", "Undo"]];
    }
    const stop = state.editing || state === behind ? [["cancel", "Cancel"]] : [];
    if (told && state.editing && shown.words) stop.push(["delete", "Delete"]);
    if (unsaved(state)) {
      const answered = !told && (saved.stories || saved.notes) && !state.editing;
      return [`${answered ? "Your answers are saved. " : ""}Choose Save to keep ${
        state.editing ? "your change" : "what you wrote"}.`, ...stop];
    }
    if (state.editing) return ["", ...stop];
    if (told) return [state.fromTold && shown.words ? panel.dataset.after : ""];
    if (isEmpty(saved)) return [panel.dataset.before];
    if (isEmpty(shown)) return [""];
    return [panel.dataset.after, ["clear", "Clear"]];
  }

  function drawFoot(panel, state) {
    const foot = panel.querySelector(".verdict-foot");
    const [text, ...actions] = footFor(panel, state);
    foot.classList.toggle("is-wrong", Boolean(state.problem));
    put(foot.querySelector('[role="status"]'), text);
    const box = foot.querySelector(".verdict-foot-actions");
    const names = actions.map(([name]) => name).join(" ");
    if (box.dataset.names !== names) {
      box.dataset.names = names;
      box.replaceChildren(...actions.map(([name, label]) => {
        const button = document.createElement("button");
        button.type = "button";
        button.dataset.verdictDo = name;
        button.textContent = label;
        return button;
      }));
    }
    // It stays on the page when empty, so a screen reader hears what comes next.
    foot.classList.toggle("is-empty", !text && !actions.length);
  }

  function drawWords(panel, state) {
    const writing = state.editing || state.saving || !state.shown.words;
    const field = panel.querySelector("textarea");
    const text = state.draft ?? (state.editing ? state.shown.words : "");
    if (field.value !== text) field.value = text;
    field.readOnly = state.saving;
    const prompt = promptFor(panel, state.shown);
    if (field.placeholder !== prompt) {
      field.placeholder = prompt;
      field.setAttribute("aria-label", prompt);
    }
    hide(panel.querySelector(".verdict-save"), !unsaved(state) || state.saving);
    hide(panel.querySelector(".verdict-box"), !writing);
    hide(panel.querySelector(".verdict-said"), writing);
    const said = panel.querySelector(isTold(panel) ? "button span" : ".verdict-said > span");
    put(said, isTold(panel) && state.shown.words ? `“${state.shown.words}”` : state.shown.words);
  }

  function drawAnswers(panel, state) {
    const { shown } = state;
    panel.querySelectorAll(".verdict-answers").forEach(group => {
      const buttons = Array.from(group.children);
      const at = buttons.findIndex(({ dataset, value }) => shown[dataset.question] === value);
      buttons.forEach((button, index) => press(button, index === at));
      // The water stays where it was while it drains away.
      if (at >= 0) group.style.setProperty("--at", at);
      group.classList.toggle("is-answered", at >= 0);
    });
    const missed = panel.querySelector(".verdict-missed");
    if (!missed) return;
    hide(missed, shown.stories !== "some");
    missed.querySelectorAll("button").forEach(button => {
      press(button, shown.missed.includes(button.dataset.documentId));
    });
  }

  function draw(panel) {
    const told = isTold(panel);
    if (told && !behind && !panel.dataset.verdict) {
      hide(panel, true);
      return;
    }
    const state = stateOf(panel);
    state.wasHere = true;
    if (!told) drawAnswers(panel, state);
    drawWords(panel, state);
    drawFoot(panel, state);
    if (told) {
      hide(panel.querySelector(".verdict-late"), !behind ||
        state.about === panel.dataset.verdict || !(state.saving || unsaved(state)));
      hide(panel, !state.shown.words && !state.editing && !state.cleared && !behind);
    }
  }

  // Takes in what the server sent with a new panel. A change it hasn't answered
  // yet is newer than that.
  function read(panel) {
    drawn.add(panel);
    if (!panel.dataset.verdict) return;
    if (!isTold(panel) && !panel.closest(".modal") && panel.dataset.verdict !== current) {
      current = panel.dataset.verdict;
      states.forEach(state => { if (!state.saving) state.fromTold = false; });
    }
    const state = stateFor(panel.dataset.verdict);
    if (!state.latest) {
      state.saved = { ...nothing, ...JSON.parse(panel.dataset.saved) };
      showSaved(state);
    }
  }

  // The same place in a panel that replaced the one the Reader was in. What they
  // type next has to stay with the Orientation it's about.
  function followCursor() {
    if (!last) return;
    const { element: was, about } = last;
    if (was.isConnected) {
      last.about = stateOf(panelOf(was)).about;
      return;
    }
    last = null;
    if (document.activeElement !== document.body &&
        !document.activeElement?.classList.contains("reader-scroll")) return;
    const { question, documentId, verdictDo } = was.dataset;
    const inside = question ? `[data-question="${question}"][value="${was.value}"]`
      : documentId ? `[data-document-id="${CSS.escape(documentId)}"]`
        : verdictDo ? `[data-verdict-do="${verdictDo}"]` : "textarea";
    const placeIn = wanted => panels().filter(panel => !panel.hidden && wanted(panel))
      .flatMap(panel => Array.from(panel.querySelectorAll(inside)))
      .find(element => element.offsetParent);
    // With nothing written yet, the new question takes the place of the old one.
    const blank = question || (was.matches("textarea") && !was.value);
    const place = placeIn(panel => stateOf(panel).about === about) ||
      (blank && placeIn(panel => !isTold(panel)));
    if (!place) return;
    place.focus({ preventScroll: true });
    if (place.matches("textarea")) place.setSelectionRange(was.selectionStart, was.selectionEnd);
  }

  function update() {
    const all = panels();
    if (reader === null && all.length) restoreDrafts(all[0]);
    all.forEach(panel => { if (!drawn.has(panel)) read(panel); });
    Object.entries(kept).forEach(([about, words]) => {
      if (!states.has(about)) adoptWords(about, words);
    });
    behind = late();
    all.forEach(draw);
    followCursor();
  }

  // The Reader ---------------------------------------------------------------

  const focus = (panel, selector) =>
    panel.querySelector(selector)?.focus({ preventScroll: true });

  function choose(button, panel, state) {
    const { question } = button.dataset;
    const value = state.shown[question] === button.value ? null : button.value;
    const change = { [question]: value };
    if (question === "stories") {
      if (state.shown.stories === "some") state.marked = state.shown.missed;
      change.missed = value !== "some" ? []
        : state.marked || JSON.parse(panel.dataset.passedOn);
    }
    answer(state, change);
    if (value && !calm.matches) {
      button.classList.add("is-new");
      button.addEventListener("animationend", () => button.classList.remove("is-new"),
        { once: true });
    }
  }

  function cross(button, state) {
    const { documentId } = button.dataset;
    const { missed } = state.shown;
    answer(state, {
      missed: missed.includes(documentId)
        ? missed.filter(id => id !== documentId) : [...missed, documentId]
    });
  }

  function edit(panel, state) {
    state.editing = true;
    state.cleared = null;
    state.draft = state.shown.words;
    update();
    const field = panel.querySelector("textarea");
    field.focus({ preventScroll: true });
    field.setSelectionRange(field.value.length, field.value.length);
  }

  function cancel(panel, state) {
    state.editing = false;
    state.draft = null;
    state.problem = null;
    state.fromTold = false;
    keepDrafts();
    update();
    focus(panel, '[data-verdict-do="edit"]');
  }

  function act(name, panel, state) {
    if (name === "save") {
      saveWords(state, panel);
      // The box gives way to the words, so the cursor goes with them.
      focus(panel, state.cleared ? '[data-verdict-do="undo"]' : "textarea");
    } else if (name === "edit") edit(panel, state);
    else if (name === "cancel") cancel(panel, state);
    else if (name === "clear" || name === "delete") {
      state.marked = null;
      state.fromTold = isTold(panel);
      takeBack(state, name === "clear" ? nothing : { words: "" });
      focus(panel, '[data-verdict-do="undo"]');
    } else if (name === "undo") {
      const said = state.cleared;
      answer(state, said);
      focus(panel, isTold(panel) ? '[data-verdict-do="edit"]' : "[data-question]");
    }
  }

  document.addEventListener("click", function (event) {
    const button = event.target.closest?.("button");
    if (!button) return;
    // What the Reader wrote right above it counts, even if they didn't save it.
    if (button.matches("[data-renews-orientation]")) {
      states.forEach(state => { if (state.wasHere) saveWords(state); });
      return;
    }
    const panel = panelOf(button);
    if (!panel) return;
    const state = stateOf(panel);
    if (button.dataset.question) choose(button, panel, state);
    else if (button.dataset.documentId) cross(button, state);
    else act(button.dataset.verdictDo, panel, state);
  }, true);

  document.addEventListener("input", function (event) {
    const panel = panelOf(event.target);
    if (!panel) return;
    const state = stateOf(panel);
    state.draft = event.target.value || (state.editing ? "" : null);
    state.problem = null;
    state.cleared = null;
    keepDrafts();
    update();
  });

  document.addEventListener("keydown", function (event) {
    if (event.isComposing || !event.target.matches?.("textarea")) return;
    const panel = panelOf(event.target);
    if (!panel) return;
    const state = stateOf(panel);
    if (event.key === "Enter" && !event.shiftKey) {
      event.preventDefault();
      act("save", panel, state);
    } else if (event.key === "Escape" && state.editing) {
      event.preventDefault();
      event.stopPropagation();
      cancel(panel, state);
    }
  }, true);

  document.addEventListener("focusin", function (event) {
    const panel = panelOf(event.target);
    last = panel ? { element: event.target, about: stateOf(panel).about } : null;
  });

  document.addEventListener("DOMContentLoaded", function () {
    new MutationObserver(function (changes) {
      if (changes.some(({ addedNodes }) => Array.from(addedNodes).some(node =>
        node.matches?.("[data-verdict]") || node.querySelector?.("[data-verdict]")))) update();
    }).observe(document.body, { childList: true, subtree: true });
    window.Shiny?.addCustomMessageHandler("rill-verdict-saved", ({ request, ok, gone }) => {
      waiting.get(request)?.(ok, gone);
    });
    window.jQuery?.(document).on("shiny:disconnected.rillVerdict", () => {
      waiting.forEach(finish => finish(false));
    });
    update();
  });
})();
