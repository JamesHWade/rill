// The vault does all matching and writing. This browser can remember a
// return link, but never receives a note title, path, block ID or contents.
(function () {
  // The link to the editor never carries the question. The reader pastes
  // only the selected words and reviews each destination before saving.
  document.addEventListener("rill:ready", () => {
    if (location.hash !== "#question") return;
    history.replaceState(null,"",location.pathname + location.search);
    window.rillShowHighlights();
    const until = performance.now() + 10000;
    function show() {
      const field = document.querySelector(".question-editor textarea");
      if (!field) {
        if (performance.now() < until) requestAnimationFrame(show);
        return;
      }
      field.closest(".reading-question").open = true;
      const editor = field.closest("details.question-editor");
      if (editor) editor.open = true;
      if (!field.value) field.placeholder = "Paste your question";
      field.select();
      field.focus();
      field.scrollIntoView({block:"center"});
    }
    requestAnimationFrame(show);
  });

  // Permission for the saved question doesn't carry over to new words.
  document.addEventListener("input", event => {
    if (!event.target.matches?.(".question-editor textarea")) return;
    const field = event.target;
    if (!field.form.dataset.version || field.dataset.edited || field.value === field.defaultValue) return;
    field.dataset.edited = "yes";
    for (const input of field.form.querySelectorAll('input[type="checkbox"]')) input.checked = false;
  });

  document.addEventListener("submit", event => {
    const form = event.target;
    if (!form.matches(".question-editor form")) return;
    event.preventDefault();
    const clear = event.submitter?.value === "clear";
    const data = new FormData(form);
    if (!clear && !data.get("question").trim()) {
      form.querySelector("textarea").focus();
      return;
    }
    window.Shiny.setInputValue("reading_question_change", {
      version: form.dataset.version, clear,
      ...(!clear ? Object.fromEntries(data) : {})
    }, {priority:"event"});
  });

  document.addEventListener("click", event => {
    const button = event.target.closest?.(".question-hit");
    if (button) window.rillSelectEntry(button.dataset.story, null);
  });

  const key = (id) => "rill-return:" + id;
  const pending = (id) => "rill-handoff:" + id;
  const token = /^[a-f0-9]{64}$/;
  const landing = /^#passage=([a-f0-9]{64})&written=1$/.exec(location.hash);
  if (landing) history.replaceState(history.state, "", "#passage=" + landing[1]);

  function read(name) {
    try { return localStorage.getItem(name); } catch { return null; }
  }

  function store(name, value) {
    try {
      if (value === null) localStorage.removeItem(name);
      else localStorage.setItem(name, value);
      return true;
    } catch { return false; }
  }

  function protocol(link, vault, record) {
    const args = new URLSearchParams({link, mode: record ? "write" : "open"});
    if (vault) args.set("vault", vault);
    if (record) {
      args.set("title", Array.from(record.title || "").slice(0, 150).join(""));
      const words = Array.from(record.passage);
      args.set("quote", words.slice(0, 420).join("") + (words.length > 420 ? "…" : ""));
      try {
        const url = new URL(record.source);
        if (/^https?:$/.test(url.protocol) && !url.username && !url.password && url.pathname.length < 440)
          args.set("source", url.origin + url.pathname);
      } catch { /* A saved passage does not need a public source. */ }
    }
    // Obsidian parses URI parameters with decodeURIComponent. A plus stays a plus.
    return "obsidian://rill-passage?" + args.toString().replaceAll("+", "%20");
  }

  document.addEventListener("rill:link-dialog", ({detail: {dialog, record, link}}) => {
    const panel = document.createElement("details");
    panel.className = "obsidian-handoff";
    panel.innerHTML = `
      <summary>Write in Obsidian</summary>
      <p>Rill Passages opens the title, source link and up to 420 characters
      of the passage in Obsidian. Your note stays in the vault.</p>
      <label>Vault on this device <input placeholder="Last active vault" autocomplete="off"></label>
      <a>Open in Obsidian ↗</a>`;
    const vault = panel.querySelector("input");
    const launch = panel.querySelector("a");
    const name = "rill-vault:" + record.reader;
    vault.value = getReturn(record.passage_id)?.vault ?? read(name) ?? "";
    const update = () => { launch.href = protocol(link, vault.value.trim(), record); };
    vault.oninput = update;
    update();
    launch.onclick = () => {
      store(name, vault.value.trim());
      store(pending(record.passage_id), JSON.stringify({time: Date.now(), vault: vault.value.trim()}));
    };
    dialog.append(panel);
  });

  function getReturn(id) {
    try { return JSON.parse(read(key(id))); } catch { return null; }
  }

  // Accept a callback only after Rill has resolved the passage for this
  // reader. On a different device or host, ask before showing a pencil.
  let offered;
  document.addEventListener("rill:passage", ({detail: record}) => {
    if (!landing || landing[1] !== record.passage_id) return;
    const id = record.passage_id;
    let handoff;
    try { handoff = JSON.parse(read(pending(id))); } catch { /* Offer confirmation. */ }
    const time = handoff?.time;
    store(pending(id), null);
    if (time && Date.now() - time < 30 * 60 * 1000) {
      store(key(id), JSON.stringify({
        scope: record.reader + ":" + record.document_id, vault: handoff.vault
      }));
    } else {
      offered = record;
    }
    render();
  });

  function render() {
    const item = document.querySelector("#story-highlights");
    const box = document.getElementById("passage-returns");
    if (!box) return;
    box.replaceChildren();
    if (!item) return;
    const {reader, documentId} = item.dataset;
    const scope = reader + ":" + documentId;
    if (offered?.reader === reader && offered.document_id === documentId) {
      const add = document.createElement("button");
      add.textContent = "Show the Obsidian return link here";
      add.onclick = () => {
        if (!store(key(offered.passage_id), JSON.stringify({scope, vault: ""}))) return;
        offered = null;
        render();
      };
      box.append(add);
    }
    let keys;
    try { keys = Object.keys(localStorage).filter(k => k.startsWith("rill-return:")); }
    catch { return; }
    for (const name of keys) {
      const id = name.slice("rill-return:".length);
      if (!token.test(id)) continue;
      const saved = getReturn(id);
      if (saved?.scope !== scope && read(name) !== scope) continue;
      const row = document.createElement("div");
      const open = document.createElement("a");
      const base = document.querySelector('meta[name="rill-link-base"]')?.content;
      const link = new URL("#passage=" + id, base || location.origin + location.pathname);
      open.href = protocol(link.href, saved?.vault || "");
      if (saved?.vault) open.title = "Open in " + saved.vault;
      open.textContent = "✎ Written about in Obsidian";
      const hide = document.createElement("button");
      hide.textContent = "Hide";
      hide.title = "Remove the return link from this browser. Keep the paragraph.";
      hide.onclick = () => { store(name, null); render(); };
      row.append(open,hide);
      box.append(row);
    }
  }
  document.addEventListener("DOMContentLoaded", () => {
    const container = document.getElementById("story_highlights");
    if (container) new MutationObserver(render).observe(container,{childList:true});
    window.addEventListener("storage", event => {
      if (!event.key || event.key.startsWith("rill-return:")) render();
    });
  });
})();
