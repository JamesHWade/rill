// PROTOTYPE for rating an Orientation. Not production code.
window.howPanel = function (host, { picks, who = "OpenAI", state = {} }) {
  const s = { stories: null, notes: null, missed: [], words: "", saved: "", editing: false, wrong: false, ...state };
  const answers = [["yes", "Yes"], ["some", "Some"], ["no", "No"]];
  const nothing = !picks.length;
  const el = document.createElement("section");
  el.className = "how"; el.setAttribute("aria-label", "How Rill did"); host(el);
  const esc = t => t.replace(/[&<>"]/g, c => ({ "&": "&amp;", "<": "&lt;", ">": "&gt;", '"': "&quot;" })[c]);
  const prompt = () => {
    const off = v => v === "some" || v === "no";
    if (nothing) return s.stories === "no" ? "What did Rill miss?" : "Anything Rill should know?";
    if (off(s.stories) && off(s.notes)) return "What should Rill do differently?";
    if (off(s.stories)) return "What would you rather have seen?";
    if (off(s.notes)) return "What was wrong with the notes?";
    if (s.stories || s.notes) return "Anything Rill should keep doing?";
    return "Tell Rill what you want more or less of";
  };
  const row = (key, question, list) => {
    const at = list.findIndex(([v]) => v === s[key]);
    return `<div class="how-row" role="group" aria-label="${question}"><span>${question}</span>
      <div class="how-pick" style="--n:${list.length};--at:${Math.max(at, 0)}" ${at >= 0 ? "data-at" : ""}>${list.map(([v, label]) =>
        `<button type="button" data-key="${key}" data-v="${v}" aria-pressed="${s[key] === v}">${label}</button>`).join("")}</div></div>`;
  };
  const any = () => s.stories || s.notes || s.saved;
  const unsaved = () => (!s.saved || s.editing) && s.words.trim() && s.words.trim() !== s.saved;
  const foot = () => s.wrong ? "Not saved. Your words are still here." + '<button type="button" class="how-link" data-save>Try again</button>' :
    unsaved() ? `${s.stories || s.notes ? "Your answers are saved. " : ""}Choose Save to keep what you wrote.` :
    any() ? `Saved. ${who} gets this the next time Rill picks.<button type="button" class="how-link" data-clear>Clear</button>` :
    `${who} gets your answers the next time Rill picks.`;
  function draw() {
    el.innerHTML = `<div class="how-rows">
      ${nothing ? row("stories", "Is that right?", [answers[0], answers[2]]) : row("stories", "Were these the right stories?", answers)}
      ${!nothing && s.stories === "some" ? `<div class="how-miss how-in" role="group" aria-label="Which ones missed?"><span>Which ones missed?</span>${picks.map((p, i) =>
        `<button type="button" data-miss="${i}" aria-pressed="${s.missed.includes(i)}">${esc(p)}</button>`).join("")}</div>` : ""}
      ${nothing ? "" : row("notes", "Did Rill’s notes help?", answers)}</div>
      ${s.saved && !s.editing ? `<p class="how-said">${esc(s.saved)}<button type="button" class="how-link" data-edit>Edit</button></p>` :
        `<div class="how-words"><textarea rows="1" maxlength="500" aria-label="${prompt()}" placeholder="${prompt()}">${esc(s.words)}</textarea>${s.words.trim() ? '<button type="button" data-save>Save</button>' : ""}</div>`}
      <p class="how-foot ${s.wrong ? "is-wrong" : ""}" role="status">${foot()}</p>`;
  }
  draw();
  el.addEventListener("input", e => {
    s.words = e.target.value;
    const box = el.querySelector(".how-words"), b = box.querySelector("button");
    if (s.words.trim() && !b) box.insertAdjacentHTML("beforeend", '<button type="button" data-save>Save</button>');
    if (!s.words.trim() && b) b.remove();
    el.querySelector('.how-foot').innerHTML = foot();
  });
  const save = () => { s.saved = s.words.trim(); s.editing = false; s.wrong = false; draw(); el.querySelector("[data-edit]")?.focus(); };
  el.addEventListener("keydown", e => {
    if (e.target.matches("textarea") && e.key === "Enter" && !e.shiftKey) { e.preventDefault(); save(); }
    if (e.key === "Escape" && s.editing) { s.editing = false; s.words = s.saved; draw(); }
  });
  el.addEventListener("click", e => {
    const b = e.target.closest("button"); if (!b) return;
    const d = b.dataset;
    if (d.key) {
      const pickEl = b.parentElement, was = s[d.key];
      s[d.key] = was === d.v ? null : d.v;
      // Slide the water before drawing the rest.
      pickEl.style.setProperty("--at", [...pickEl.children].indexOf(b)); pickEl.toggleAttribute("data-at", !!s[d.key]);
      pickEl.querySelectorAll("button").forEach(x => x.setAttribute("aria-pressed", x === b && !!s[d.key]));
      if (s[d.key]) b.classList.add("just");
      setTimeout(() => { draw(); el.querySelector(`[data-key=${d.key}][data-v=${d.v}]`).focus({ preventScroll: true }); }, matchMedia("(prefers-reduced-motion: reduce)").matches ? 0 : 420);
    } else if (d.miss) { const i = +d.miss; s.missed = s.missed.includes(i) ? s.missed.filter(x => x !== i) : [...s.missed, i]; b.setAttribute("aria-pressed", s.missed.includes(i)); }
    else if ("save" in d) save();
    else if ("edit" in d) { s.editing = true; s.words = s.saved; draw(); const t = el.querySelector("textarea"); t.focus(); t.setSelectionRange(t.value.length, t.value.length); }
    else if ("clear" in d) { Object.assign(s, { stories: null, notes: null, missed: [], words: "", saved: "", editing: false }); draw(); }
  });
  return el;
};
