// Keeps the Orientation page still under the Reader. Rill draws it again whenever
// the Library changes, so this puts what they were looking at back where it was.
// It also tells the server while they're on the page, so new picks wait.
(function () {
  "use strict";

  const streams = "#rill-orientation, #stream-after";
  // What can be at the top of the screen, from the heading to the topics.
  const landmarks = ":is(h1, h2), .orientation-step, .orientation-themes, .stream-mouth";
  const away = 2 * 60 * 1000;
  let before = null;
  let lastSeen = 0;
  let inUse = false;
  let leaving = null;

  const pane = () => document.querySelector(".reader-scroll");
  const streamIn = output => output?.querySelector(streams);
  const page = () => document.querySelector("#reader_header > #rill-orientation");
  // On a phone, the page stays behind the stories and the Library.
  const shell = () => document.getElementById("rill-app");
  const covered = () => (shell().dataset.compactSurface || "reader") !== "reader";
  const nameOf = part => part.dataset.cardId || part.id || part.classList[0];
  const placeOf = part => part.getBoundingClientRect().top - pane().getBoundingClientRect().top;
  const partsOf = stream => Array.from(stream.querySelectorAll(landmarks))
    .filter(part => !part.parentElement.closest(".orientation-step"));
  const find = (stream, name) => partsOf(stream).find(part => nameOf(part) === name);

  // A button or a summary, by its pick and its kind. IDs and classes stay the same
  // from one drawing to the next.
  function wayTo(control) {
    const card = control.closest(".orientation-step")?.dataset.cardId;
    const kind = control.matches("summary")
      ? `.${control.parentElement.classList[0]} > summary`
      : control.classList[0] && `.${CSS.escape(control.classList[0])}`;
    return kind && `${card ? `[data-card-id="${CSS.escape(card)}"] ` : ""}${kind}`;
  }

  // Which picks these are, and whether any are left to read.
  const contentOf = stream => [
    stream.querySelector(".orientation-step")?.dataset.revisionId,
    stream.dataset.after,
    Boolean(stream.querySelector(".stream"))
  ].join();

  // The first thing that starts on screen stays. Inside something longer than the
  // screen, that stays instead.
  function look(output) {
    const stream = streamIn(output);
    if (!stream || !pane()) return null;
    const parts = partsOf(stream);
    const picks = parts.filter(part => part.matches(".orientation-step"));
    const starts = part => placeOf(part) >= 0 && placeOf(part) < pane().clientHeight;
    const held = picks.find(starts) || parts.find(starts) ||
      parts.filter(part => placeOf(part) < 0).pop();
    const focused = document.activeElement;
    return {
      output,
      content: contentOf(stream),
      held: held && { name: nameOf(held), place: placeOf(held) },
      heading: pane().scrollTop < 1 && parts[0] && placeOf(parts[0]),
      open: Array.from(stream.querySelectorAll("details[open] > summary"), wayTo),
      focus: stream.id === "rill-orientation" && stream.contains(focused) && wayTo(focused)
    };
  }

  function hold(stream, { held, heading }) {
    const part = held && find(stream, held.name);
    if (!part) return;
    // At the top of the page, something new over the question is there to be seen.
    if (heading !== false && Math.abs(placeOf(partsOf(stream)[0]) - heading) > 1) return;
    pane().scrollTop += placeOf(part) - held.place;
  }

  function restore() {
    const stream = streamIn(before?.output);
    if (!stream) return;
    const was = before;
    before = null;
    if (contentOf(stream) !== was.content) {
      // Other picks start from the top.
      const other = was.content.split(",")[0] !== contentOf(stream).split(",")[0];
      if (other && stream.id === "rill-orientation") pane().scrollTop = 0;
      return;
    }
    was.open.forEach(way => stream.querySelector(way)?.parentElement.setAttribute("open", ""));
    hold(stream, was);
    window.requestAnimationFrame(function () {
      if (!stream.isConnected) return;
      const active = document.activeElement;
      if (was.focus && (!active || active === document.body)) {
        stream.querySelector(was.focus)?.focus({ preventScroll: true });
      }
    });
  }

  // On the page ----------------------------------------------------------------

  function tell() {
    window.clearTimeout(leaving);
    const left = lastSeen + away - Date.now();
    const now = left > 0 && document.visibilityState === "visible" && !covered() &&
      Boolean(page()?.querySelector(".orientation-step"));
    if (now) leaving = window.setTimeout(tell, left);
    if (now === inUse || !window.Shiny?.setInputValue) return;
    inUse = now;
    window.Shiny.setInputValue("orientation_in_use", now);
  }

  function seen(event) {
    if (!page() || covered() || !(event.type === "keydown" || pane()?.contains(event.target))) return;
    lastSeen = Date.now();
    if (!inUse) tell();
  }

  document.addEventListener("DOMContentLoaded", function () {
    const outputs = ["reader_header", "stream_after"].map(id => document.getElementById(id));
    if (!outputs[0] || !window.jQuery) return;
    window.jQuery(document).on("shiny:value.rillSteady", function (event) {
      if (outputs.includes(event.target)) before = look(event.target);
    });
    let shown = page();
    const redrawn = new MutationObserver(function () {
      restore();
      // Coming back to the page is a new visit.
      if (!shown && page()) lastSeen = 0;
      shown = page();
      tell();
    });
    outputs.filter(Boolean).forEach(output => redrawn.observe(output, { childList: true }));
    new MutationObserver(tell).observe(shell(), {
      attributes: true, attributeFilter: ["data-compact-surface"]
    });
    ["pointermove", "pointerdown", "wheel", "touchstart", "touchmove", "keydown"].forEach(type =>
      document.addEventListener(type, seen, { capture: true, passive: true }));
    document.addEventListener("visibilitychange", tell);
  });
})();
