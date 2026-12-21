// The search field above the queue. The server finds the stories; this decides
// when the field is there and what the keyboard does in it.
(function () {
  const elements = () => {
    const pane = document.querySelector(".story-pane");
    return { pane, field: document.getElementById("story_search") };
  };
  const isOpen = () => Boolean(elements().pane?.classList.contains("is-searching"));

  // Shiny hears the change and runs the search, or ends it.
  function setQuery(value) {
    const { field } = elements();
    if (!field || field.value === value) return;
    field.value = value;
    field.dispatchEvent(new Event("change", { bubbles: true }));
  }

  function setOpen(open) {
    elements().pane?.classList.toggle("is-searching", open);
  }

  window.rillOpenSearch = function () {
    const { field } = elements();
    if (!field) return;
    window.rillOpenQueue({ focus: false });
    setOpen(true);
    focusWhenShown(field, performance.now() + 1000);
  };

  // A queue that was folded away can't hold focus until it has opened.
  function focusWhenShown(field, deadline) {
    field.focus();
    if (document.activeElement === field) {
      field.select();
    } else if (isOpen() && performance.now() < deadline) {
      window.requestAnimationFrame(() => focusWhenShown(field, deadline));
    }
  }

  // Returns whether there was a search to close.
  window.rillCloseSearch = function (options = {}) {
    if (!isOpen()) return false;
    const { pane } = elements();
    setQuery("");
    setOpen(false);
    if (options.focus !== false) pane.querySelector(".search-open")?.focus();
    return true;
  };

  // The search whose results are on screen, or "" when none is.
  const shownSearch = () =>
    document.querySelector("#search_status [data-search]")?.dataset.search || "";
  let lastSearch = "";
  let openWhenShown = false;

  function focusFirstResult() {
    openWhenShown = false;
    document.querySelector("#story_list .story-card")?.focus();
  }

  document.addEventListener("keydown", function (event) {
    if (event.target.id !== "story_search" || event.isComposing) return;
    const field = event.target;
    if (event.key === "Escape") {
      if (field.value) setQuery("");
      else window.rillCloseSearch();
    } else if (event.key === "Enter" || event.key === "ArrowDown") {
      if (shownSearch() === field.value.trim()) {
        focusFirstResult();
      } else {
        // Search now, rather than when the Reader stops typing.
        openWhenShown = true;
        field.dispatchEvent(new Event("change", { bubbles: true }));
      }
    } else {
      openWhenShown = false;
      return;
    }
    event.preventDefault();
    event.stopPropagation();
  });

  // Choosing somewhere else in the Library ends the search. So does the server,
  // when it opens a queue of its own.
  document.addEventListener("rill:library-choice", function () {
    window.rillCloseSearch({ focus: false });
  });
  document.addEventListener("change", function (event) {
    if (event.target.name === "view") window.rillCloseSearch({ focus: false });
  });
  window.jQuery(document).on("change", "#story_search", function () {
    if (!this.value && document.activeElement !== this) setOpen(false);
  });
  window.jQuery(document).on("shiny:idle", function () {
    const search = shownSearch();
    if (search === lastSearch) return;
    lastSearch = search;
    const list = document.getElementById("story_list");
    if (list) list.scrollTop = 0;
    if (openWhenShown) focusFirstResult();
  });
})();
