// Passage URLs contain only a reader-scoped key. Never send the query string,
// note text, or article URL to the clipboard.
(function () {
  function linkTo(id) {
    const base = document.querySelector('meta[name="rill-link-base"]')?.content;
    return new URL("#passage=" + id, base || location.origin + location.pathname).href;
  }

  function message(text) {
    window.Shiny.notifications.show({html: text, type: "warning", duration: 6000});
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
    document.dispatchEvent(new CustomEvent("rill:passage", {detail: record}));
    const deadline = performance.now() + 15000;
    function show() {
      if (location.hash !== hash) return;
      const article = document.getElementById("reader-document");
      if (article?.dataset.documentId === record.document_id && article.getClientRects().length &&
          window.rillFindPassage(record.passage, record.occurrence)) {
        window.rillShowPassage(record.passage, record.occurrence);
      } else if (performance.now() < deadline) {
        requestAnimationFrame(show);
      } else {
        message("Rill could not locate this passage in the saved copy.");
        document.dispatchEvent(new Event("rill:passage-missing"));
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
        if (result.action === "open") document.dispatchEvent(new Event("rill:passage-missing"));
        message("This passage is unavailable in your Library.");
        return;
      }
      if (result.action === "open") open(result.record);
      else share(result.record);
    });
  });
})();
