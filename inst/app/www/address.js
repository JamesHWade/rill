// Keeps the address in step with the story on screen. Back leaves a story, a
// reload returns to it, and a bookmark opens it.
(function () {
  const prefix = "#story=";
  let shown = null;
  // A story the address names that isn't on screen yet.
  let opening = addressedStory();
  let leaving = false;

  function addressedStory() {
    if (!window.location.hash.startsWith(prefix)) return null;
    try {
      return decodeURIComponent(window.location.hash.slice(prefix.length)) || null;
    } catch (_error) {
      return null;
    }
  }

  function syncAddress() {
    const addressed = addressedStory();
    if (leaving || opening || shown === addressed) return;
    if (!shown) {
      if (window.history.state?.rillStory) {
        leaving = true;
        window.history.back();
      } else {
        const { pathname, search } = window.location;
        window.history.replaceState(null, "", pathname + search);
      }
      return;
    }
    const address = prefix + encodeURIComponent(shown);
    if (addressed) {
      // The next story takes this one's place, so Back still leads to the queue.
      window.history.replaceState(window.history.state, "", address);
    } else {
      window.history.pushState({ rillStory: true }, "", address);
    }
  }

  function openAddressedStory() {
    const id = addressedStory();
    opening = id;
    if (!id) return;
    window.rillSelectEntry(id, null);
    window.setTimeout(function () {
      if (opening !== id) return;
      opening = null;
      syncAddress();
    }, 8000);
  }

  document.addEventListener("rill:ready", openAddressedStory);

  document.addEventListener("rill:story", function (event) {
    shown = event.detail.id;
    document.title = event.detail.title ? `${event.detail.title} \u00b7 Rill` : "Rill";
    if (shown) opening = null;
    syncAddress();
  });

  window.addEventListener("popstate", function () {
    if (leaving) {
      leaving = false;
      syncAddress();
      return;
    }
    const id = addressedStory();
    if (id === shown) return;
    if (id) {
      openAddressedStory();
      return;
    }
    window.rillLeaveStory();
    // Rill keeps a story open while it answers a question about it.
    window.setTimeout(syncAddress, 1000);
  });

  // Footnotes and other links within an article move the page, not the address.
  document.addEventListener("click", function (event) {
    const link = event.target.closest?.('#reader-document a[href^="#"]');
    if (!link) return;
    event.preventDefault();
    const target = document.getElementById(
      decodeURIComponent(link.getAttribute("href").slice(1))
    );
    if (!target) return;
    target.scrollIntoView({ block: "center" });
    if (!target.matches("a, button")) target.setAttribute("tabindex", "-1");
    target.focus({ preventScroll: true });
  });
})();
