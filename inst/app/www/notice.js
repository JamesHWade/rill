// Says what just happened, with Undo if it can be taken back. It goes away by
// itself after a few seconds, but not while someone is on it.
window.rillNotice = function (box, hidden = () => {}) {
  let timer = null;
  let remaining = 0;
  let started = 0;
  const hovers = window.matchMedia("(hover: hover)");

  function hide() {
    window.clearTimeout(timer);
    remaining = 0;
    box.hidden = true;
    hidden();
  }

  function pause() {
    window.clearTimeout(timer);
    if (started) remaining = Math.max(0, remaining - (performance.now() - started));
    started = 0;
  }

  function resume() {
    if (box.hidden || document.hidden || !remaining ||
        (hovers.matches && box.matches(":hover")) ||
        box.contains(document.activeElement)) return;
    window.clearTimeout(timer);
    started = performance.now();
    timer = window.setTimeout(hide, remaining);
  }

  function show(message, {undo = null, error = false, stays = error} = {}) {
    box.hidden = false;
    box.classList.toggle("is-error", error);
    box.querySelector(".rill-notice-message").textContent = message;
    box.querySelector(".rill-notice-undo").hidden = !undo;
    window.clearTimeout(timer);
    started = 0;
    remaining = stays ? 0 : 8000;
    resume();
  }

  box.querySelector(".rill-notice-dismiss").addEventListener("click", hide);
  box.addEventListener("mouseenter", () => { if (hovers.matches) pause(); });
  box.addEventListener("mouseleave", resume);
  box.addEventListener("focusin", pause);
  box.addEventListener("focusout", () => window.setTimeout(resume, 0));
  document.addEventListener("visibilitychange", () => {
    if (document.hidden) pause();
    else resume();
  });
  return { show, hide, pause };
};
