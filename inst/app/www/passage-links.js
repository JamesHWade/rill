// Passage URLs contain only a reader-scoped key. Never send the query string,
// note text, or article URL to the clipboard.
(function () {
  function linkTo(id) {
    const base = document.querySelector('meta[name="rill-link-base"]')?.content;
    return new URL("#passage=" + id, base || location.origin + location.pathname).href;
  }

  // Keep a failed citation recoverable even when the reader pane is hidden.
  function unavailable(text, id) {
    document.getElementById("passage-unavailable")?.close();
    const dialog = document.createElement("dialog");
    dialog.id = "passage-unavailable";
    dialog.className = "passage-link";
    dialog.setAttribute("aria-labelledby", "passage-problem");
    dialog.setAttribute("aria-describedby", "passage-reason");
    dialog.innerHTML = `
      <h2 id="passage-problem">Passage unavailable</h2>
      <p id="passage-reason"></p>
      <div class="passage-buttons">
        <button class="passage-retry">Retry lookup</button>
        <button class="passage-close">Dismiss</button>
      </div>`;
    dialog.querySelector("p").textContent = text;
    const retry = dialog.querySelector(".passage-retry");
    if (id) {
      retry.onclick = () => {
        dialog.close();
        document.dispatchEvent(new CustomEvent("rill:retry-passage", {detail: id}));
      };
    } else retry.remove();
    dialog.querySelector(".passage-close").onclick = () => dialog.close();
    dialog.onclose = () => dialog.remove();
    document.body.append(dialog);
    dialog.showModal();
  }

  document.addEventListener("rill:passage-invalid", () => {
    unavailable("This passage link is incomplete. Copy the link again from the original highlight.");
  });

  function missing(text, id) {
    window.CSS?.highlights?.delete("rill-passage");
    document.dispatchEvent(new Event("rill:passage-missing"));
    unavailable(text, id);
  }

  function share(record) {
    document.getElementById("passage-link")?.close();
    const dialog = document.createElement("dialog");
    dialog.id = "passage-link";
    dialog.className = "passage-link";
    dialog.setAttribute("aria-labelledby", "passage-link-title");
    dialog.innerHTML = `
      <h2 id="passage-link-title">Link to passage</h2>
      <blockquote></blockquote>
      <p>Only you can open this link. It keeps this copy even if you remove the highlight.</p>
      <input readonly aria-label="Passage link">
      <div class="passage-buttons">
        <button class="passage-copy">Copy link</button>
        <button class="passage-close">Done</button>
      </div><span role="status"></span>`;
    dialog.querySelector("blockquote").textContent = record.passage;
    const field = dialog.querySelector("input");
    field.value = linkTo(record.passage_id);
    field.onclick = () => field.select();
    dialog.querySelector(".passage-copy").onclick = async () => {
      const status = dialog.querySelector('[role="status"]');
      try {
        await navigator.clipboard.writeText(field.value);
        status.textContent = "Link copied.";
      } catch {
        field.select();
        status.textContent = "Copy the selected link.";
      }
    };
    dialog.querySelector(".passage-close").onclick = () => dialog.close();
    dialog.onclose = () => dialog.remove();
    document.body.append(dialog);
    document.dispatchEvent(new CustomEvent("rill:link-dialog", {
      detail: {dialog, record, link: field.value}
    }));
    dialog.showModal();
  }

  function open(record) {
    const hash = location.hash;
    window.CSS?.highlights?.delete("rill-passage");
    document.dispatchEvent(new CustomEvent("rill:passage", {detail: record}));
    const deadline = performance.now() + 15000;
    function show() {
      if (location.hash !== hash) return;
      const article = document.getElementById("reader-document");
      if (article?.dataset.documentId !== record.document_id || !article.getClientRects().length) {
        if (performance.now() < deadline) requestAnimationFrame(show);
        else missing("Rill couldn’t open the saved copy. Check your connection and try again.", record.passage_id);
        return;
      }
      if (!window.rillFindPassage(record.passage, record.occurrence)) {
        missing("Rill couldn’t locate these words in the saved copy. The story is still open.", record.passage_id);
        return;
      }
      // Insert any return controls before measuring the passage’s final position.
      document.dispatchEvent(new CustomEvent("rill:passage-located", {detail: record}));
      window.rillShowPassage(record.passage, record.occurrence);
      const focus = document.activeElement;
      if (article.contains(focus)) {
        focus.classList.add("linked-passage");
        focus.addEventListener("blur", () => focus.classList.remove("linked-passage"), {once: true});
      }
    }
    requestAnimationFrame(show);
  }

  window.rillLinkPassage = id => {
    window.Shiny.setInputValue("passage_link", {action: "create", highlight_id: id},
      {priority: "event"});
  };
  document.addEventListener("DOMContentLoaded", () => {
    window.Shiny?.addCustomMessageHandler("rill-passage-link", result => {
      if (result.action === "open" && location.hash !== "#passage=" + result.passage_id) return;
      if (!result.record) {
        if (result.action === "open") {
          missing("Check that you’re signed in to the right Library and try again.", result.passage_id);
        } else unavailable("Reopen the highlight and choose Link to passage again.");
        return;
      }
      if (result.action === "open") open(result.record);
      else share(result.record);
    });
  });
})();
