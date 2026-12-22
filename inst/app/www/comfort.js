// Text settings and the list of shortcuts. Both stay in the browser: how large
// text should be depends on the device, not on the Library.
(function () {
  const storageKey = "rill-text-settings";
  const settings = { size: "medium", face: "serif", width: "medium" };

  try {
    const stored = JSON.parse(window.localStorage.getItem(storageKey)) || {};
    Object.keys(settings).forEach(function (name) {
      if (typeof stored[name] === "string") settings[name] = stored[name];
    });
  } catch (_error) {
    // Storage may be unavailable, or hold something Rill didn't write.
  }

  // The stylesheet has a rule for each value.
  function applySettings() {
    const root = document.documentElement;
    root.dataset.textSize = settings.size;
    root.dataset.textFace = settings.face;
    root.dataset.textWidth = settings.width;
  }

  // The toolbar re-renders with every Star and Save, so its menu catches up
  // whenever it opens.
  function syncChoices() {
    document.querySelectorAll('input[name^="rill_text_"]').forEach(function (input) {
      input.checked = settings[input.name.slice("rill_text_".length)] === input.value;
    });
  }

  applySettings();
  document.addEventListener("show.bs.dropdown", syncChoices);
  document.addEventListener("change", function (event) {
    const name = /^rill_text_(\w+)$/.exec(event.target.name || "")?.[1];
    if (!name || !(name in settings)) return;
    settings[name] = event.target.value;
    applySettings();
    try {
      window.localStorage.setItem(storageKey, JSON.stringify(settings));
    } catch (_error) {
      // The choice still applies until the page reloads.
    }
    document.dispatchEvent(new CustomEvent("rill:text-settings"));
  });

  window.rillShowShortcuts = function () {
    const dialog = document.getElementById("rill-shortcuts");
    if (dialog && !dialog.open) dialog.showModal();
  };

  document.addEventListener("click", function (event) {
    if (event.target.id === "rill-shortcuts") event.target.close();
  });
})();
