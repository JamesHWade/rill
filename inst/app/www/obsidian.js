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

  const key = (id) => "rill-return:" + id;
  const pending = (id) => "rill-handoff:" + id;
  const token = /^[a-f0-9]{64}$/;
  let landing = /^#passage=([a-f0-9]{64})&written=1$/.exec(location.hash);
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
    return new URL("obsidian://rill-passage?" + args.toString().replaceAll("+", "%20"));
  }

  const notes = document.querySelector('meta[name="rill-notes-base"]');
  const preference = reader => "rill-destination:" + reader;

  function notesUrl(id, mode, vault = notes.dataset.vault) {
    const url = new URL(notes.content);
    if (vault) url.searchParams.set("vault", vault);
    url.hash = "rill-" + mode + "=" + id;
    return url;
  }

  // Last choice orders the launch buttons. Only a confirmed citation can
  // change where a passage returns, even if a launch is later dismissed.
  function rememberLaunch(record, destination, vault) {
    store(preference(record.reader), destination);
    store(pending(record.passage_id), JSON.stringify({time: Date.now(), destination, vault}));
  }

  function rememberReturn(id, scope, destination, vault) {
    return store(key(id), JSON.stringify({scope, destination, vault}));
  }

  // The link works by ID alone. Release the excerpt only to the exact tab
  // we opened, once the plugin has loaded there, never to a sign-in page.
  function launchNotes(event, record, link) {
    if (event.ctrlKey || event.metaKey || event.shiftKey || event.altKey) return;
    event.preventDefault();
    const id = record.passage_id;
    const url = notesUrl(id, "write");
    const dialog = event.currentTarget.closest("dialog");
    const status = dialog.querySelector('[role="status"]');
    const tab = window.open(url.href, "_blank");
    if (!tab) {
      status.textContent = "Allow pop-ups for Notes, or copy the passage link.";
      return;
    }
    status.textContent = "If sign-in opens the vault home, open the passage again.";
    const vault = notes.dataset.vault || "";
    rememberLaunch(record, "notes", vault);
    const details = Object.fromEntries(protocol(link, "", record).searchParams);
    const scope = record.reader + ":" + record.document_id;
    let sent = false;
    const cleanup = () => {
      window.removeEventListener("message", receive);
      clearTimeout(expiry);
    };
    function receive({origin, source, data}) {
      if (origin !== url.origin || source !== tab || data?.id !== id) return;
      if (!sent && data.type === "rill-ready") {
        tab.postMessage({type:"rill-excerpt", id, details}, url.origin);
        sent = true;
        status.textContent = "Passage sent to Notes.";
      } else if (sent && data.type === "rill-written") {
        cleanup();
        store(pending(id), null);
        const remembered = rememberReturn(id, scope, "notes", vault);
        // Both existing and newly added citations use this ID-only acknowledgment.
        const message = remembered ? "Linked in Notes." :
          "Linked in Notes. This browser couldn’t save the return link.";
        if (dialog.open) status.textContent = message;
        else {
          const live = document.getElementById("passage-status");
          if (live) live.textContent = message;
        }
        render();
      }
    }
    const expiry = setTimeout(cleanup, 30 * 60 * 1000);
    window.addEventListener("message", receive);
  }

  document.addEventListener("rill:link-dialog", ({detail: {dialog, record, link}}) => {
    const panel = document.createElement(notes ? "section" : "details");
    panel.className = "obsidian-handoff";
    panel.innerHTML = notes ? `
      <div class="notes-destinations">
        <a class="notes-web" target="_blank" aria-label="Open in Notes (opens in a new tab)">Open in Notes ↗</a>
        <a class="notes-app">Open in Obsidian ↗</a>
      </div>
      <details><summary>Obsidian vault</summary>
        <label>Vault on this device <input placeholder="Last active vault" autocomplete="off"></label>
      </details>` : `
      <summary>Write in Obsidian</summary>
      <p>Rill Passages opens the title, source link and up to 420 characters
      of the passage in Obsidian. Your note stays in the vault.</p>
      <label>Vault on this device <input placeholder="Last active vault" autocomplete="off"></label>
      <a>Open in Obsidian ↗</a>`;
    const vault = panel.querySelector("input");
    const launch = panel.querySelector(".notes-app") || panel.querySelector("a");
    launch.setAttribute("aria-label", "Open in Obsidian (opens the app)");
    const name = "rill-vault:" + record.reader;
    const saved = getReturn(record.passage_id);
    const appVault = saved?.destination === "notes" ? null : saved?.vault;
    vault.value = appVault ?? read(name) ?? "";
    const update = () => { launch.href = protocol(link, vault.value.trim(), record).href; };
    vault.oninput = update;
    update();
    launch.onclick = () => {
      store(name, vault.value.trim());
      rememberLaunch(record, "app", vault.value.trim());
    };
    if (notes) {
      const web = panel.querySelector(".notes-web");
      web.href = notesUrl(record.passage_id, "write").href;
      web.onclick = event => launchNotes(event, record, link);
      if (read(preference(record.reader)) === "app") launch.parentElement.prepend(launch);
    }
    dialog.append(panel);
  });

  function getReturn(id) {
    try { return JSON.parse(read(key(id))); } catch { return null; }
  }

  // Accept a callback only after Rill has resolved the passage for this
  // reader. On a different device or host, ask before showing a return link.
  let offered;
  document.addEventListener("rill:passage-located", ({detail: record}) => {
    if (!landing || landing[1] !== record.passage_id) return;
    landing = null;
    const id = record.passage_id;
    let handoff;
    try { handoff = JSON.parse(read(pending(id))); } catch { /* Offer confirmation. */ }
    const time = handoff?.time;
    store(pending(id), null);
    const scope = record.reader + ":" + record.document_id;
    if (time && Date.now() - time < 30 * 60 * 1000) {
      rememberReturn(id, scope, handoff.destination || "app", handoff.vault);
    } else if (getReturn(id)?.scope !== scope && read(key(id)) !== scope) {
      offered = record;
    }
    render();
  });

  function render() {
    // The links sit above the article. A reply can arrive mid-paragraph,
    // even after the reader has closed the dialog or switched tabs.
    const article = document.getElementById("reader-document");
    const pane = article?.closest(".reader-scroll");
    const top = pane?.scrollTop > 0 ? article.getBoundingClientRect().top : null;
    renderLinks();
    if (top !== null) {
      const shift = article.getBoundingClientRect().top - top;
      if (shift) pane.scrollTop += shift;
    }
  }

  function renderLinks() {
    const item = document.querySelector("#story-highlights");
    const box = document.getElementById("passage-returns");
    if (!box) return;
    box.replaceChildren();
    if (!item) return;
    const {reader, documentId} = item.dataset;
    const scope = reader + ":" + documentId;
    if (offered?.reader === reader && offered.document_id === documentId) {
      // A callback from another browser has no local launch to match.
      for (const destination of notes ? ["notes", "app"] : ["app"]) {
        const add = document.createElement("button");
        add.textContent = destination === "notes"
          ? "Show the Notes return link here" : "Show the Obsidian return link here";
        add.onclick = () => {
          const vault = destination === "notes" ? notes.dataset.vault : "";
          if (!rememberReturn(offered.passage_id, scope, destination, vault)) return;
          offered = null;
          render();
        };
        box.append(add);
      }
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
      if (saved?.destination === "notes") {
        if (!notes) continue;
        open.href = notesUrl(id, "open", saved.vault).href;
        open.target = "_blank";
        open.rel = "noopener noreferrer";
        open.textContent = "Open in Notes ↗";
        open.setAttribute("aria-label", "Open in Notes (opens in a new tab)");
      } else {
        open.href = protocol(link.href, saved?.vault || "").href;
        if (saved?.vault) open.title = "Open in " + saved.vault;
        open.textContent = "Open in Obsidian ↗";
        open.setAttribute("aria-label", "Open in Obsidian (opens the app)");
      }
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
    const status = document.createElement("span");
    status.id = "passage-status";
    status.className = "visually-hidden";
    status.setAttribute("role", "status");
    document.getElementById("passage-returns")?.before(status);
    window.addEventListener("storage", event => {
      if (!event.key || event.key.startsWith("rill-return:")) render();
    });
  });
})();
