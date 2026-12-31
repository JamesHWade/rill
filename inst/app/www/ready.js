// Shows the next story at once. The server sends the stories around the open one
// ahead of time. When the Reader moves to one of them, its text appears right
// away, and the server's own answer takes over when it arrives.
(function () {
  "use strict";

  const ahead = 5;
  const kept = 12;
  // Rill may have a fuller copy by now, so ask again for one this old.
  const freshFor = 10 * 60 * 1000;
  const outputs = { reader_toolbar: "toolbar", reader_header: "header", reader_body: "body" };
  const stories = new Map();
  // What this script last put in each output, until the server replaces it.
  const shown = {};
  // The last request to open a story, until the server has drawn that story.
  let opening = null;
  // The request the server refused. Its next drawing says which story is open.
  let refused = null;
  let asked = [];
  let askTimer = null;
  let extendedFrom = null;

  const article = () => document.getElementById("reader-document");
  const connected = () => window.Shiny && window.rillUiAudit?.().connectionState === "connected";

  function receive({ entry_id: id, ...story }) {
    asked = asked.filter(other => other !== id);
    stories.delete(id);
    stories.set(id, { ...story, at: Date.now() });
    while (stories.size > kept) stories.delete(stories.keys().next().value);
  }

  // Dropping a row's version makes the server's next drawing replace it.
  function selectCard(id) {
    document.querySelectorAll("#story_list .story-row").forEach(row => {
      const selected = row.dataset.entryId === id;
      if (row.classList.contains("is-selected") === selected) return;
      delete row.dataset.queueVersion;
      const card = row.querySelector(".story-card");
      row.classList.toggle("is-selected", selected);
      card.classList.toggle("is-selected", selected);
      if (selected) card.setAttribute("aria-current", "true");
      else card.removeAttribute("aria-current");
    });
  }

  function setOpening(next) {
    opening = next;
    // What still belongs to the story before this one steps aside.
    document.querySelector(".reader-surface")?.classList.toggle("is-catching-up", Boolean(next?.shown));
  }

  function forgetShown() {
    Object.keys(shown).forEach(output => { delete shown[output]; });
  }

  // Called right after the server is asked to open a story, so whatever the
  // Reader does next reaches it in order. `fromQueue` is false for the ways of
  // opening a story that only the server can resolve.
  window.rillShowReadyStory = function ({ id, request, telemetry_id: openId }, fromQueue) {
    refused = null;
    if (!fromQueue) return setOpening(null);
    const current = article()?.dataset;
    if (!connected() || !current || id === (opening?.id || current.entryId)) return;
    const story = stories.get(id);
    const there = id === current.entryId;
    setOpening({ id, request, shown: there || Boolean(story?.body), accepted: false });
    if (!opening.shown) return;
    if (!there) {
      Object.entries(outputs).forEach(([output, part]) => {
        shown[output] = story[part];
        window.Shiny.renderContent(document.getElementById(output), story[part]);
      });
    }
    if (openId) article().dataset.openId = openId;
    selectCard(id);
  };

  // The server handles requests in order and says when it reaches each one.
  window.rillSelectionAccepted = function (request) {
    if (opening?.request === request) opening.accepted = true;
  };

  function storyIn(html) {
    const template = document.createElement("template");
    template.innerHTML = html;
    const root = template.content.querySelector("#reader-document, [data-story]");
    return root && { ...root.dataset, id: root.dataset.story || root.dataset.entryId };
  }

  function skip(event) {
    event.preventDefault();
    document.getElementById(event.name).classList.remove("recalculating");
  }

  function takeOver(event) {
    if (!outputs[event.name] || !(opening || refused !== null || shown[event.name])) return;
    // This answers an earlier request, and the Reader has moved past it.
    if (opening && !opening.accepted) return skip(event);
    const html = event.value?.html || "";
    const story = storyIn(html);
    const body = event.name === "reader_body";
    const current = article()?.dataset;
    // Element ids differ between drawings, so compare what the text came from.
    const same = shown[event.name] && (body
      ? story && current && story.id === current.entryId &&
        story.documentId === current.documentId &&
        story.selectionSurface === current.selectionSurface
      : html === shown[event.name]);
    if (same) skip(event);
    else delete shown[event.name];
    if (!body) return;
    if (same && story.openId) current.openId = story.openId;
    if (refused !== null) restored(story?.id);
    setOpening(null);
  }

  // Until it hears this, the server ignores actions meant for the refused story.
  function restored(id) {
    selectCard(id);
    window.Shiny.setInputValue("refusal_seen", refused, { priority: "event" });
    refused = null;
  }

  function refuse({ entry_id: id, request }) {
    stories.delete(id);
    if (opening && opening.request !== request) return;
    refused = request;
    forgetShown();
    setOpening(null);
  }

  function neighbors() {
    if (article()?.dataset.selectionSurface !== "story_list") return [];
    const cards = Array.from(document.querySelectorAll("#story_list .story-card"));
    const index = cards.findIndex(card => card.classList.contains("is-selected"));
    if (index < 0) return [];
    // Bring in more of the queue before the Reader reaches the end of it.
    const last = cards.at(-1).dataset.entryId;
    if (index + ahead >= cards.length - 1 && last !== extendedFrom &&
        document.getElementById("queue_more")) {
      extendedFrom = last;
      window.Shiny.setInputValue("queue_more", Math.random(), { priority: "event" });
    }
    return [...cards.slice(index + 1, index + 1 + ahead), cards[index - 1]]
      .filter(Boolean).map(card => card.dataset.entryId);
  }

  function ask() {
    if (!connected()) return;
    const ids = neighbors().filter(id => !(Date.now() - stories.get(id)?.at < freshFor));
    if (ids.every(id => asked.includes(id))) return;
    asked = ids;
    window.Shiny.setInputValue("ready_stories", { ids }, { priority: "event" });
  }

  // The open story comes first, so ask once things settle.
  function askSoon() {
    clearTimeout(askTimer);
    askTimer = setTimeout(ask, 60);
  }

  function reset() {
    stories.clear();
    forgetShown();
    asked = [];
    extendedFrom = null;
    refused = null;
    setOpening(null);
  }

  let registered = false;
  function initialize() {
    if (registered || !window.Shiny) return;
    registered = true;
    window.Shiny.addCustomMessageHandler("rill-ready-story", receive);
    window.Shiny.addCustomMessageHandler("rill-selection-rejected", refuse);
  }

  document.addEventListener("DOMContentLoaded", () => {
    initialize();
    const list = document.getElementById("story_list");
    if (list) {
      new MutationObserver(() => {
        if (opening?.shown) selectCard(opening.id);
        askSoon();
      }).observe(list, { childList: true, subtree: true });
    }
    window.jQuery?.(document)
      .on("shiny:connected.rillReady", () => { initialize(); reset(); })
      .on("shiny:disconnected.rillReady", reset)
      .on("shiny:value.rillReady", takeOver)
      .on("shiny:error.rillReady", event => {
        if (!outputs[event.name]) return;
        delete shown[event.name];
        if (refused !== null && event.name === "reader_body") restored();
        setOpening(null);
      });
  });
  document.addEventListener("rill:story", ({ detail }) => { if (detail.id) askSoon(); });
})();
