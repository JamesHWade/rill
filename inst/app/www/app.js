(function () {
  const themeStorageKey = "rill-theme-mode";
  const themeModes = new Set(["system", "light", "dark"]);
  const systemDarkMode = window.matchMedia("(prefers-color-scheme: dark)");
  const compactReaderMode = window.matchMedia("(max-width: 767.98px)");
  const mediumReaderMode = window.matchMedia(
    "(min-width: 768px) and (max-width: 1099.98px)"
  );
  const wideReaderMode = window.matchMedia("(min-width: 1100px)");
  const desktopReaderMode = window.matchMedia("(min-width: 768px)");

  function storedThemeMode() {
    try {
      const stored = window.localStorage.getItem(themeStorageKey);
      return themeModes.has(stored) ? stored : "system";
    } catch (_error) {
      return "system";
    }
  }

  function resolvedTheme(mode) {
    if (mode === "system") return systemDarkMode.matches ? "dark" : "light";
    return mode;
  }

  function syncThemeControl(mode) {
    const selected = document.querySelector(
      `input[name="rill_theme_mode"][value="${mode}"]`
    );
    if (selected) selected.checked = true;
  }

  function applyThemeMode(mode, options = {}) {
    const nextMode = themeModes.has(mode) ? mode : "system";
    const persist = options.persist !== false;
    const notify = options.notify === true;

    document.documentElement.dataset.rillThemeMode = nextMode;
    document.documentElement.dataset.bsTheme = resolvedTheme(nextMode);
    document.querySelector('meta[name="theme-color"]')?.setAttribute(
      "content",
      getComputedStyle(document.documentElement).getPropertyValue("--paper").trim()
    );
    syncThemeControl(nextMode);

    if (persist) {
      try {
        window.localStorage.setItem(themeStorageKey, nextMode);
      } catch (_error) {
        // A private browsing policy may make storage unavailable.
      }
    }

    if (notify && window.Shiny) {
      window.Shiny.setInputValue("theme_mode", nextMode, {
        priority: "event"
      });
    }
  }

  applyThemeMode(storedThemeMode(), { persist: false });

  let activeEntryId = null;
  let activeDocumentId = null;
  let activeEntrySurface = null;
  let pagePlace = null;
  let pendingEntrySurface = null;
  let selectionRequests = 0;
  let pendingReaderFocus = false;
  let modalReturnsFocus = false;
  let pendingOrientationDismissal = null;
  let pendingOrientationRestore = null;
  let pendingOrientationSelectionCardId = null;
  let pendingOrientationReturnFocus = null;
  // The pick the Reader opened last, to come back to.
  let openedPick = null;
  // What has focus in the stream under a story, and the button there that the
  // server hasn't answered yet.
  let streamFocus = null;
  let askedFromStream = null;
  let openedAt = 0;
  let lastHeartbeatAt = 0;
  let accumulatedReadingMs = 0;
  let readingTelemetryPaused = false;
  let compactReadingTelemetryPaused = false;
  let askRillReadingTelemetryPaused = false;
  let linkPreviewReadingTelemetryPaused = false;
  let milestones = new Set();
  let fileResetRegistered = false;
  let chatSubmissionRegistered = false;
  let queueBrowseRegistered = false;
  let orientationActionMessagesRegistered = false;
  let chatSubmissionIndex = 0;
  let destinationModalWasOpen = null;
  let compactSurface = null;
  let compactReturnSurface = "queue";
  let pendingCompactQueue = false;
  let pendingReaderDestination = null;
  let readerDestinationSequence = 0;
  let agentReturnFocus = null;
  let agentSidebarExpanded = false;
  let agentReturnsFocus = true;
  // The story that Ask Rill is about, also while the Reader looks at a page.
  let lastStoryId = null;
  let paneObserver = null;
  let panesFoldedForAsk = [];
  let queueFolded = false;
  let readerEmpty = false;
  let readerEmptyTimer = null;
  let readerActed = false;
  let usingQueue = false;
  let readingPlace = null;
  let shownStoryId = null;
  let shownIssueId = null;
  let atQueueEnd = false;
  let agentFocusPending = false;
  let agentFocusesQuestion = false;
  const dialogOwnedEscapeEvents = new WeakSet();
  let connectionState = "starting";
  let hasConnected = false;
  let initialLoadComplete = false;
  let systemStatusTimer = null;
  let systemEventsRegistered = false;
  let inputValidityRegistered = false;
  let pendingArticleTiming = null;

  function reportArticleTextReady() {
    const pending = pendingArticleTiming;
    const article = document.getElementById("reader-document");
    if (!pending || pending.scheduled || !article ||
        article.dataset.openId !== pending.id ||
        !article.textContent.trim() || !article.getClientRects().length) return;
    pending.scheduled = true;
    const domReadyAt = performance.now();
    window.requestAnimationFrame(function () {
      window.requestAnimationFrame(function () {
        if (pendingArticleTiming !== pending) return;
        if (!article.isConnected || article.dataset.openId !== pending.id ||
            !article.getClientRects().length) {
          pending.scheduled = false;
          reportArticleTextReady();
          return;
        }
        pendingArticleTiming = null;
        window.Shiny.setInputValue("article_visible", {
          id: pending.id,
          elapsed_ms: performance.now() - pending.started,
          dom_ready_ms: domReadyAt - pending.started
        }, { priority: "event" });
      });
    });
  }

  let readerTimezone = null;

  function syncReaderTimezone(force = false) {
    if (!window.Shiny || connectionState !== "connected") return;
    let timezone = "";
    try {
      timezone = Intl.DateTimeFormat().resolvedOptions().timeZone || "";
    } catch (_error) {
      // Let the server label UTC as a fallback when the browser has no IANA zone.
    }
    if (!force && timezone === readerTimezone) return;
    readerTimezone = timezone;
    window.Shiny.setInputValue("reader_timezone", timezone, { priority: "event" });
  }

  function setAppBusy(busy) {
    const app = document.getElementById("rill-app");
    if (app) app.setAttribute("aria-busy", String(busy));
  }

  function setSystemStatus(
    state,
    title,
    detail,
    { action = false, assertive = false, hideAfter = null } = {}
  ) {
    const status = document.getElementById("rill-system-status");
    const titleNode = document.getElementById("rill-system-status-title");
    const detailNode = document.getElementById("rill-system-status-detail");
    const actionNode = document.getElementById("rill-system-status-action");
    if (!status || !titleNode || !detailNode || !actionNode) return;

    window.clearTimeout(systemStatusTimer);
    if (document.querySelector("[data-rill-access-status]")) {
      status.hidden = true;
      setAppBusy(false);
      return;
    }
    status.hidden = false;
    status.dataset.state = state;
    status.className = `rill-system-status is-${state}`;
    status.setAttribute("role", assertive ? "alert" : "status");
    status.setAttribute("aria-live", assertive ? "assertive" : "polite");
    titleNode.textContent = title;
    detailNode.textContent = detail;
    actionNode.hidden = !action;

    if (hideAfter !== null) {
      systemStatusTimer = window.setTimeout(function () {
        status.hidden = true;
      }, hideAfter);
    }
  }

  function handleShinyConnected() {
    if (connectionState === "connected") return;
    const restored = hasConnected || connectionState === "disconnected";
    hasConnected = true;
    connectionState = "connected";
    syncReaderTimezone(true);
    reportAppOpen();
    setAppBusy(true);
    if (restored) {
      setSystemStatus(
        "restored",
        "Connection restored",
        "Your Library and reading position are available again.",
        { hideAfter: 2400 }
      );
    } else {
      setSystemStatus(
        "loading",
        "Opening your Library",
        "Loading feeds, stories, and your reading position\u2026"
      );
    }
  }

  // Opening a story and bringing Rill to the front are different actions.
  // A reconnect while the same page is visible is still the same open.
  let openReported = false;
  let visit = null;
  let hiddenAt = null;
  function reportAppOpen() {
    if (document.visibilityState !== "visible") {
      if (openReported) hiddenAt = Date.now();
      openReported = false;
      return;
    }
    if (openReported || !initialLoadComplete || connectionState !== "connected" ||
        document.getElementById("rill-app")?.dataset.usage !== "on") return;
    openReported = true;
    if (!visit || (hiddenAt !== null && Date.now() - hiddenAt >= 300000)) {
      visit = crypto.getRandomValues(new Uint32Array(1))[0].toString(16).padStart(8, "0");
    }
    hiddenAt = null;
    // A finished pick keeps its original position. Only the highlighted
    // pick actually on screen can be credited with leading this visit.
    const pick = document.querySelector("#rill-orientation .orientation-step.is-next");
    const bounds = pick?.getBoundingClientRect();
    const visible = bounds?.width && bounds.top < innerHeight && bounds.bottom > 0 &&
      !pick.closest('[inert], [aria-hidden="true"]') &&
      (!compactReaderMode.matches || compactSurface === "reader");
    window.Shiny.setInputValue("app_opened", {
      device: navigator.maxTouchPoints > 0 ? "phone" : "computer",
      visit,
      pick: visible ? pick.dataset.cardId : null,
      id: eventId()
    }, { priority: "event" });
  }

  // Stories are what the Reader came for, so other panes can keep loading
  // without a notice over the page.
  function announceLibraryReady() {
    if (initialLoadComplete || connectionState !== "connected") return;
    initialLoadComplete = true;
    // Shiny announces the story list before it paints the opening page.
    window.requestAnimationFrame(reportAppOpen);
    setSystemStatus("ready", "Library ready", "Rill is ready for reading.", {
      hideAfter: 2400
    });
    document.dispatchEvent(new CustomEvent("rill:ready"));
  }

  function handleShinyDisconnected() {
    resetReaderSwipe();
    connectionState = navigator.onLine ? "disconnected" : "offline";
    setAppBusy(true);
    if (connectionState === "offline") {
      setSystemStatus(
        "offline",
        "You\u2019re offline",
        "Your place is safe. Reconnect to continue with your Library.",
        { action: true, assertive: true }
      );
    } else {
      setSystemStatus(
        "disconnected",
        "Connection interrupted",
        "Your place is safe. Rill will try to reconnect.",
        { action: true, assertive: true }
      );
    }
  }

  function matchingNodes(root, selector) {
    const nodes = [];
    if (root instanceof Element && root.matches(selector)) nodes.push(root);
    if (typeof root.querySelectorAll === "function") {
      nodes.push(...root.querySelectorAll(selector));
    }
    return nodes;
  }

  function enhanceNativeFeedback(root = document) {
    if (document.querySelector("[data-rill-access-status]")) {
      const status = document.getElementById("rill-system-status");
      if (status) status.hidden = true;
      setAppBusy(false);
    }
    matchingNodes(root, ".shiny-notification").forEach(function (notice) {
      const urgent = notice.matches(
        ".shiny-notification-error, .shiny-notification-warning"
      );
      notice.setAttribute("role", urgent ? "alert" : "status");
      notice.setAttribute("aria-live", urgent ? "assertive" : "polite");
      notice.setAttribute("aria-atomic", "true");
      const close = notice.querySelector(".shiny-notification-close");
      if (close) close.setAttribute("aria-label", "Dismiss notification");
    });

    matchingNodes(root, ".shiny-output-error").forEach(function (error) {
      error.setAttribute("role", "alert");
      error.setAttribute("aria-live", "assertive");
      error.setAttribute("aria-atomic", "true");
    });

    matchingNodes(root, ".shiny-progress .progress").forEach(
      function (progress) {
        progress.setAttribute("role", "progressbar");
        const container = progress.closest(".shiny-progress");
        const message = container && container.querySelector(".progress-message");
        progress.setAttribute(
          "aria-label",
          (message && message.textContent.trim()) || "Rill progress"
        );
      }
    );
  }

  function registerSystemEvents() {
    if (systemEventsRegistered || !window.jQuery) return;
    const events = window.jQuery(document);
    const modalReturnFocus = new WeakMap();
    events.on("show.bs.modal.rillModalFocus", function (event) {
      if (event.target.id !== "shiny-modal") return;
      modalReturnsFocus = false;
      const explicitReturnId = event.target.getAttribute("data-rill-return-focus");
      const trigger = (explicitReturnId && document.getElementById(explicitReturnId)) ||
        document.activeElement;
      if (trigger && !event.target.contains(trigger)) {
        modalReturnFocus.set(event.target, { element: trigger, id: trigger.id });
      }
    });
    events.on("hide.bs.modal.rillModalFocus", function (event) {
      modalReturnsFocus = modalReturnFocus.has(event.target);
    });
    events.on("hidden.bs.modal.rillModalFocus", function (event) {
      const saved = modalReturnFocus.get(event.target);
      modalReturnFocus.delete(event.target);
      if (!saved || event.target.hasAttribute("data-rill-destination-confirmation")) {
        modalReturnsFocus = false;
        return;
      }
      window.requestAnimationFrame(function () {
        modalReturnsFocus = false;
        const trigger = saved.element.isConnected ? saved.element :
          saved.id && document.getElementById(saved.id);
        if (trigger && trigger.getClientRects().length && !visibleDialogOwnsEscape() &&
            (focusWasLost() || event.target.contains(document.activeElement))) {
          trigger.focus({ preventScroll: true });
        }
        recoverReaderFocus();
      });
    });
    // The toolbar re-renders after Star, Save, and Mark unread. Keep an open menu
    // open, and return keyboard focus to the same control when it still exists.
    events.on("shiny:value.rillToolbarFocus", function (event) {
      if (event.name !== "reader_toolbar") return;
      const toolbar = document.getElementById("reader_toolbar");
      const active = document.activeElement;
      const id = toolbar.contains(active) ? active.id : "";
      const menuOpen = Boolean(toolbar.querySelector(".dropdown-menu.show"));
      if (!id && !menuOpen) return;
      window.requestAnimationFrame(function () {
        const trigger = toolbar.querySelector('[data-bs-toggle="dropdown"]');
        if (menuOpen && trigger) {
          window.bootstrap?.Dropdown.getOrCreateInstance(trigger).show();
        }
        // Opening a menu focuses its button.
        const control = id && document.getElementById(id);
        if (control && (menuOpen || focusWasLost())) control.focus({ preventScroll: true });
      });
    });
    events.on("shiny:connected.rillSystemStatus", handleShinyConnected);
    events.on("shiny:disconnected.rillSystemStatus", handleShinyDisconnected);
    events.on("shiny:busy.rillSystemStatus", function () {
      setAppBusy(true);
    });
    events.on("shiny:idle.rillSystemStatus", function () {
      if (connectionState !== "connected") return;
      if (!document.getElementById("list_title")?.textContent.trim()) return;
      setAppBusy(false);
      announceLibraryReady();
    });
    // A refresh replaces the Selectize input. Resume a search only if the
    // replacement took focus away from the Reader.
    events.on("shiny:updateinput.rillFeedPicker", "#managed_feed", function (event) {
      const input = document.getElementById("managed_feed-selectized");
      if (input !== document.activeElement || !event.message.options) return;
      const query = input.value;
      const active = this.selectize.$activeOption?.attr("data-value");
      window.requestAnimationFrame(() => {
        if (!this.isConnected || !focusWasLost()) return;
        const picker = this.selectize;
        picker.setTextboxValue(query);
        document.getElementById("managed_feed-selectized").focus();
        picker.refreshOptions(true);
        if (active && picker.getOption(active).length) {
          picker.setActiveOption(picker.getOption(active));
        }
        picker.trigger("type", query);
      });
    });
    // A choice about a feed swaps its buttons. Focus stays on its row.
    events.on("shiny:value.rillFeedRowFocus", function (event) {
      if (!["feed_review", "feed_suggestions"].includes(event.name)) return;
      const region = document.getElementById(event.name);
      if (!region.contains(document.activeElement)) return;
      const id = document.activeElement.closest("[data-row]")?.dataset.row;
      window.requestAnimationFrame(function () {
        if (!focusWasLost()) return;
        const row = Array.from(region.querySelectorAll("[data-row]"))
          .find(row => row.dataset.row === id);
        const next = row?.querySelector("button") || region.querySelector("button");
        next?.focus({ preventScroll: true });
      });
    });
    // "Stop looking" and a site's Feeds go away once they're used.
    events.on("shiny:value.rillFeedSearchFocus", function (event) {
      if (event.name !== "feed_search") return;
      const region = document.getElementById("feed_search");
      const pressed = document.activeElement;
      if (pressed?.dataset.input === "suggested_sites") {
        // Adding a suggested site starts a search further up the dialog.
        window.requestAnimationFrame(function () {
          if (document.activeElement !== pressed) return;
          document.getElementById("cancel_feed_search")?.focus();
        });
        return;
      }
      if (!region.contains(pressed)) return;
      window.requestAnimationFrame(function () {
        if (!focusWasLost()) return;
        const next = region.querySelector("button") || document.getElementById("new_feed_url");
        next?.focus({ preventScroll: true });
      });
    });
    events.on("shiny:value.rillLibraryReady", function (event) {
      if (event.name === "story_list") announceLibraryReady();
    });
    events.on("shiny:recalculating.rillSystemStatus", function (event) {
      if (event.target instanceof Element) {
        event.target.setAttribute("aria-busy", "true");
      }
    });
    events.on("shiny:recalculated.rillSystemStatus", function (event) {
      if (event.target instanceof Element) {
        event.target.setAttribute("aria-busy", "false");
      }
    });
    systemEventsRegistered = true;
    window.setTimeout(function () {
      if (initialLoadComplete || !["starting", "connected"].includes(connectionState)) return;
      setSystemStatus(
        "loading",
        "Still opening Rill",
        "Sign-in or Library loading is taking longer than expected. You can reload to try again.",
        { action: true }
      );
    }, 15000);

    window.setTimeout(function () {
      const socket =
        window.Shiny &&
        window.Shiny.shinyapp &&
        window.Shiny.shinyapp.$socket;
      if (socket && socket.readyState === WebSocket.OPEN) {
        handleShinyConnected();
      }
    }, 0);
  }

  function setInputValidity(message) {
    const input = document.getElementById(message.id);
    if (!input) return;
    const feedbackId = `${message.id}-feedback`;
    let feedback = document.getElementById(feedbackId);
    const describedBy = new Set(
      (input.getAttribute("aria-describedby") || "")
        .split(/\s+/)
        .filter(Boolean)
    );

    if (message.invalid) {
      input.setAttribute("aria-invalid", "true");
      if (!feedback) {
        feedback = document.createElement("p");
        feedback.id = feedbackId;
        feedback.className = "rill-input-feedback";
        input.closest(".form-group, .shiny-input-container")?.append(feedback);
      }
      feedback.textContent = message.message || "Check this value.";
      describedBy.add(feedbackId);
    } else {
      input.removeAttribute("aria-invalid");
      if (feedback) feedback.remove();
      describedBy.delete(feedbackId);
    }

    if (describedBy.size) {
      input.setAttribute("aria-describedby", [...describedBy].join(" "));
    } else {
      input.removeAttribute("aria-describedby");
    }
  }

  function registerInputValidity() {
    if (inputValidityRegistered || !window.Shiny) return;
    window.Shiny.addCustomMessageHandler("rill-input-validity", setInputValidity);
    inputValidityRegistered = true;
  }

  function registerDynamicIntegrations() {
    registerFileReset();
    registerQueueBrowse();
    registerOrientationActionMessages();
    registerChatSubmissionIds();
    registerPaneControls();
  }

  window.rillRecoverConnection = function () {
    window.location.reload();
  };

  window.rillUiAudit = function () {
    const root = document.documentElement;
    const body = document.body;
    const app = document.getElementById("rill-app");
    const selected = document.getElementById("reader-document");
    const activeSurface = app && app.dataset.compactSurface;
    return {
      viewportWidth: window.innerWidth,
      horizontalOverflow:
        root.scrollWidth > window.innerWidth + 1 ||
        body.scrollWidth > window.innerWidth + 1,
      appBusy: app && app.getAttribute("aria-busy"),
      connectionState,
      activeSurface: activeSurface || "multi-pane",
      selectedEntryId: selected && selected.dataset.entryId,
      selectedDocumentId: selected && selected.dataset.documentId,
      focusedElement:
        document.activeElement &&
        (document.activeElement.id ||
          document.activeElement.getAttribute("aria-label") ||
          document.activeElement.textContent.trim().slice(0, 80)),
      visibleDialogs: matchingNodes(document, '[role="dialog"]').filter(
        function (dialog) {
          return dialog.getClientRects().length > 0;
        }
      ).length
    };
  };

  function eventId() {
    if (window.crypto && window.crypto.randomUUID) return window.crypto.randomUUID();
    return `event-${Date.now()}-${Math.random().toString(16).slice(2)}`;
  }

  function send(type, details = {}) {
    if (!window.Shiny || !activeEntryId) return;
    window.Shiny.setInputValue(
      "client_event",
      {
        event_id: eventId(),
        type,
        entry_id: activeEntryId,
        happened_at: new Date().toISOString(),
        ...details,
        nonce: Math.random()
      },
      { priority: "event" }
    );
  }

  // These are pages of their own. They take the queue's place, and a story opened
  // from one leads back to it.
  const pages = ["orientation", "newsletter", "highlights"];

  function isPage(surface) {
    return pages.includes(surface);
  }

  function shownPage() {
    return pages.map(name => document.getElementById(`rill-${name}`)).find(Boolean) || null;
  }

  function normalizeSelectionSurface(surface) {
    return isPage(surface) ? surface : "story_list";
  }

  // Moves focus a frame later, when the pane it goes to is on screen. A Reader
  // who has gone to a text field by then stays in it. Otherwise the rest of what
  // they type would be taken as shortcuts.
  function placeFocus(place, movedOn = null) {
    const before = document.activeElement;
    window.requestAnimationFrame(function () {
      const now = document.activeElement;
      if (now !== before && isEditableTarget(now) && !focusWasLost()) movedOn?.();
      else place();
    });
  }

  function focusStory(entryId, { reveal = false, keepPlace = false } = {}) {
    function applyFocus(onlyIfLost = false) {
      if (onlyIfLost && !focusWasLost()) return;
      const selector = entryId
        ? `.story-card[data-entry-id="${CSS.escape(entryId)}"]`
        : ".story-card";
      let card =
        document.querySelector(selector) || document.querySelector(".story-card");
      const list = keepPlace && card?.closest(".story-list");
      if (list) {
        const bounds = list.getBoundingClientRect();
        const visible = element => {
          const box = element.getBoundingClientRect();
          return box.top >= bounds.top && box.top < bounds.bottom;
        };
        if (!visible(card)) {
          card = Array.from(list.querySelectorAll(".story-card")).find(visible) || card;
        }
      }
      if (!card) {
        const heading = document.querySelector(".story-pane .pane-header");
        if (!heading) return;
        heading.setAttribute("tabindex", "-1");
        heading.focus({ preventScroll: true });
        return;
      }

      if (reveal) card.scrollIntoView({ block: "nearest" });
      card.focus({ preventScroll: !reveal });
    }

    placeFocus(() => applyFocus());
    [150, 500].forEach(function (delay) {
      window.setTimeout(function () {
        applyFocus(true);
      }, delay);
    });
  }

  function focusOrientation() {
    function applyFocus(onlyIfLost = false) {
      // The list of highlights puts it back where it was.
      if (onlyIfLost && (!focusWasLost() || window.rillHighlights?.holdsFocus())) return;
      const page = shownPage();
      if (!page || returnToPagePlace(page) || returnToPick(page) ||
          document.activeElement.matches(pageLinks)) return;

      const target =
        Array.from(page.querySelectorAll("h1")).find(h1 => h1.getClientRects().length) ||
        page.querySelector(".orientation-browse") ||
        page;

      if (!target.matches("button, a, input, select, textarea, summary")) {
        target.setAttribute("tabindex", "-1");
      }
      target.focus({ preventScroll: true });
    }

    placeFocus(() => applyFocus());
    window.setTimeout(function () {
      applyFocus(true);
    }, 150);
  }

  // What opens a story from the newsletter or from the Highlights page.
  const pageLinks = "#rill-newsletter a[data-entry-id], #rill-highlights button[data-entry-id]";

  // Back from a story, a page is where the Reader left it, on what they chose.
  function returnToPagePlace(page) {
    const place = pagePlace;
    if (!place || page.id !== place.page) return false;
    // The question and the list of highlights render independently.
    const list = page.querySelector(place.questionEntry ? "#reading_question" : "#highlights_list");
    if (list && !list.firstElementChild) {
      place.waiting = true;
      return true;
    }
    // The page can arrive before the server says it's there, which places it again.
    place.waiting = false;
    if (!pendingReaderDestination) pagePlace = null;
    const pane = document.querySelector(".reader-scroll");
    if (pane) pane.scrollTop = place.top;
    const links = Array.from(page.querySelectorAll(pageLinks));
    let link = links[place.link];
    if (place.highlight) {
      link = links.find(({ dataset, className }) =>
        dataset.highlightId === place.highlight && className === place.kind);
    } else if (place.questionEntry) {
      link = links.find(({ dataset, className }) =>
        dataset.entryId === place.questionEntry && className === place.kind);
    }
    link?.focus({ preventScroll: true });
    return Boolean(link);
  }

  // Back from a pick, Orientation shows that pick and what comes after it.
  function returnToPick(page) {
    if (!openedPick) return false;
    const pane = document.querySelector(".reader-scroll");
    const step = page.querySelector(
      `.orientation-step[data-card-id="${CSS.escape(openedPick)}"]`
    );
    openedPick = null;
    pane.scrollTop = 0;
    if (!step) return false;
    const top = step.getBoundingClientRect().top - pane.getBoundingClientRect().top;
    if (top > pane.clientHeight * 0.5) pane.scrollTop = top - pane.clientHeight * 0.2;
    step.querySelector(".orientation-read, .orientation-restore")?.focus({ preventScroll: true });
    return true;
  }

  // The stream under a pick draws again as the picks change. Focus goes back to
  // the same button, or to the heading when that button has gone.
  function keepStreamFocus() {
    if (!streamFocus) return false;
    const { card, control } = streamFocus;
    placeFocus(function () {
      const title = document.getElementById("stream-after-title");
      if (!title || !focusWasLost()) return;
      const same = card && control && document.querySelector(
        `#stream-after [data-card-id="${CSS.escape(card)}"] .${CSS.escape(control)}`
      );
      (same || title).focus({ preventScroll: true });
    });
    return true;
  }

  // What comes after this story, from its top.
  function showStreamAfter() {
    const title = document.getElementById("stream-after-title");
    if (!title) return false;
    title.closest("#stream-after").scrollIntoView({
      behavior: reducedMotion.matches ? "auto" : "smooth",
      block: "start"
    });
    title.focus({ preventScroll: true });
    return true;
  }

  function focusReader({ onlyIfLost = false } = {}) {
    placeFocus(function () {
      // A closing dialog returns focus to its button, which may be next.
      if (onlyIfLost && (modalReturnsFocus || !focusWasLost())) return;
      if (window.rillOpensAtPassage?.()) {
        pendingReaderFocus = false;
        return;
      }
      const heading = window.rillKeptPlace?.() ||
        document.querySelector(".article-header h1");
      const close = document.querySelector(":is(.queue-return, .path-return)");
      const target = desktopReaderMode.matches
        ? heading || close
        : close || heading;
      if (!target || (compactReaderMode.matches && compactSurface !== "reader")) return;

      if (target === heading) target.setAttribute("tabindex", "-1");
      target.focus({ preventScroll: true });
      pendingReaderFocus = false;
    }, function () {
      pendingReaderFocus = false;
    });
  }

  function focusWasLost() {
    const active = document.activeElement;
    return Boolean(
      !active ||
        active === document.body ||
        active === document.documentElement ||
        active.closest("[inert]")
    );
  }

  function recoverReaderFocus() {
    window.setTimeout(function () {
      const documentNode = document.getElementById("reader-document");
      if (
        !documentNode ||
        !isPage(documentNode.dataset.selectionSurface) ||
        (!pendingReaderFocus && !focusWasLost())
      ) {
        return;
      }

      pendingReaderFocus = true;
      focusReader();
    }, 150);
  }

  function deferOrientationReturnFocus(entryId) {
    pendingOrientationReturnFocus = entryId;
    window.setTimeout(function () {
      if (pendingOrientationReturnFocus !== entryId) return;
      pendingOrientationReturnFocus = null;
      if (document.getElementById("reader-document")) return;
      if (shownPage()) {
        focusOrientation();
      } else {
        focusStory(entryId, {
          reveal: compactReaderMode.matches
        });
      }
    }, 300);
  }

  function restoreOrientationDismissFocus() {
    // A dismissed pick folds in place, so keep the Reader there, on Undo.
    const step = id => document.querySelector(
      `.orientation-step[data-card-id="${CSS.escape(id)}"]`
    );
    const dismissed = pendingOrientationDismissal &&
      step(pendingOrientationDismissal)?.querySelector(".orientation-restore");
    const restored = pendingOrientationRestore &&
      step(pendingOrientationRestore)?.querySelector(".orientation-dismiss");
    const target = dismissed || restored;
    if (!target) return;
    if (dismissed) pendingOrientationDismissal = null;
    else pendingOrientationRestore = null;
    window.requestAnimationFrame(() => target.focus({ preventScroll: true }));
  }

  function focusDestinationSettings(purpose) {
    window.requestAnimationFrame(function () {
      const summary = document.querySelector(
        `.data-destination-settings[data-purpose="${purpose}"] summary`
      );
      const target = summary?.getClientRects().length
        ? summary
        : document.querySelector(".settings-trigger");
      target?.focus({ preventScroll: true });
    });
  }

  // A confirmation opened from Settings returns there, however it closes.
  function destinationModalPurpose() {
    return document
      .querySelector("#shiny-modal[data-rill-destination-confirmation]")
      ?.getAttribute("data-rill-destination-confirmation");
  }

  function leaveDestinationModal() {
    const purpose = destinationModalWasOpen;
    destinationModalWasOpen = null;
    focusDestinationSettings(purpose);
  }

  function restoreDestinationModalFocus(event) {
    if (event.target.matches("#shiny-modal[data-rill-destination-confirmation]")) {
      destinationModalWasOpen = destinationModalPurpose();
      leaveDestinationModal();
    }
  }

  function syncDestinationModalFocus() {
    const purpose = destinationModalPurpose();
    if (purpose) {
      destinationModalWasOpen = purpose;
    } else if (destinationModalWasOpen) {
      leaveDestinationModal();
    }
  }

  const surfaceAccessibilityState = new WeakMap();

  function setSurfaceCovered(element, covered) {
    if (!element) return;

    if (covered) {
      if (!surfaceAccessibilityState.has(element)) {
        surfaceAccessibilityState.set(element, {
          inert: element.hasAttribute("inert"),
          ariaHidden: element.getAttribute("aria-hidden")
        });
      }
      element.setAttribute("inert", "");
      element.setAttribute("aria-hidden", "true");
      return;
    }

    const previous = surfaceAccessibilityState.get(element);
    if (!previous) return;
    element.toggleAttribute("inert", previous.inert);
    if (previous.ariaHidden === null) {
      element.removeAttribute("aria-hidden");
    } else {
      element.setAttribute("aria-hidden", previous.ariaHidden);
    }
    surfaceAccessibilityState.delete(element);
  }

  function setSidebarCovered(sidebar, covered) {
    const layout = sidebar && sidebar.parentElement;
    const elements = [
      sidebar,
      layout && layout.querySelector(":scope > .collapse-toggle"),
      layout && layout.querySelector(":scope > .bslib-sidebar-resize-handle")
    ].filter(Boolean);
    const containsFocus = elements.some(function (element) {
      return (
        element === document.activeElement ||
        element.contains(document.activeElement)
      );
    });
    elements.forEach(function (element) {
      setSurfaceCovered(element, covered);
    });
    return containsFocus;
  }

  function compactReaderAvailable(hasReader, hasOrientation) {
    return hasReader || hasOrientation;
  }

  function normalizedCompactSurface(surface, hasReader, hasOrientation) {
    if (surface === "library") return "library";
    if (
      surface === "reader" &&
      compactReaderAvailable(hasReader, hasOrientation)
    ) {
      return "reader";
    }
    return "queue";
  }

  function syncCompactSurfaceControls(shell, hasReader) {
    const surface = shell.dataset.compactSurface;
    const view = document.querySelector('input[name="view"]:checked')?.value;
    const current =
      surface === "queue" || atQueueEnd
        ? view === "saved"
          ? "saved"
          : "queue"
        : surface === "library"
          ? "library"
          // The Highlights page has no tab of its own. It's in the Library.
          : shell.dataset.page === "highlights" ? "library" : shell.dataset.page;
    document.querySelectorAll("[data-rill-nav]").forEach(function (button) {
      if (button.dataset.rillNav === current) {
        button.setAttribute("aria-current", "page");
      } else {
        button.removeAttribute("aria-current");
      }
    });
    document.querySelectorAll(".reader-return").forEach(function (button) {
      button.hidden = !hasReader;
    });
  }

  function focusLibrary() {
    placeFocus(function () {
      const heading = document.querySelector(".library-heading");
      if (!heading) return;
      heading.setAttribute("tabindex", "-1");
      heading.focus({ preventScroll: true });
    });
  }

  function focusCompactSurface(surface, hasReader) {
    if (surface === "library") {
      focusLibrary();
    } else if (surface === "reader") {
      if (hasReader) {
        focusReader();
      } else {
        focusOrientation();
      }
    } else {
      focusStory(activeEntryId, { reveal: false });
    }
  }

  function handleSkipLink(event) {
    const link =
      event.target instanceof Element && event.target.closest("[data-rill-skip]");
    if (!link) return;
    event.preventDefault();
    const destination = {
      navigation_sidebar: "library",
      story_sidebar: "queue"
    }[link.dataset.rillSkip] || "reader";
    if (destination === "queue") {
      window.rillOpenQueue({ focus: false });
      whenPaneSettles("story_sidebar", function () {
        focusStory(activeEntryId, { keepPlace: true });
      });
      return;
    }
    if (destination === "library") {
      if (compactReaderMode.matches) {
        window.rillOpenLibrary();
        return;
      }
      if (savedPaneLayout) focusPane("restore");
      setSidebarExpanded("navigation_sidebar", true);
      whenPaneSettles("navigation_sidebar", focusLibrary);
      return;
    }
    closeLibraryDrawer();
    window.rillShowArticle();
    if (compactReaderMode.matches) {
      window.rillReturnToReading();
    } else if (document.getElementById("rill-primary-surface")?.scrollTop > 0) {
      document.getElementById("rill-primary-surface").focus({ preventScroll: true });
    } else if (activeEntryId) {
      focusReader();
    } else if (shownPage()) {
      focusOrientation();
    } else {
      document.getElementById("rill-primary-surface")?.focus();
    }
  }

  function showCompactSurface(surface, options = {}) {
    if (!compactReaderMode.matches) return;

    const shell = document.querySelector(".app-shell");
    if (!shell) return;
    const hasReader = Boolean(document.getElementById("reader-document"));
    const hasOrientation = Boolean(shownPage());
    const nextSurface = normalizedCompactSurface(
      surface,
      hasReader,
      hasOrientation
    );
    if (options.remember === true && compactSurface !== nextSurface) {
      compactReturnSurface = compactSurface || "queue";
    }
    if (nextSurface === "queue") pendingCompactQueue = true;
    if (nextSurface === "reader") pendingCompactQueue = false;
    compactSurface = nextSurface;
    syncMobileSurfaces(shell, hasReader, hasOrientation);
    announceShownStory();
    reportShownIssue();
    if (options.focus !== false) {
      focusCompactSurface(nextSurface, hasReader);
    }
  }

  function readingDwellSeconds(now = Date.now()) {
    const currentSegment = openedAt > 0 ? Math.max(0, now - openedAt) : 0;
    return Math.max(
      0,
      Math.round((accumulatedReadingMs + currentSegment) / 1000)
    );
  }

  function pauseReadingTelemetryClock(flushHeartbeat = false) {
    if (!activeEntryId || openedAt === 0) return;
    const now = Date.now();
    accumulatedReadingMs += Math.max(0, now - openedAt);
    openedAt = 0;
    if (flushHeartbeat) {
      const seconds = Math.max(
        0,
        Math.round((now - lastHeartbeatAt) / 1000)
      );
      if (seconds > 0) send("dwell_heartbeat", { dwell_seconds: seconds });
    }
    lastHeartbeatAt = now;
  }

  function resumeReadingTelemetryClock() {
    if (!activeEntryId || openedAt > 0) return;
    openedAt = Date.now();
    lastHeartbeatAt = openedAt;
  }

  function setReadingTelemetryPaused(paused) {
    const nextPaused = Boolean(paused);
    if (!readingTelemetryPaused && nextPaused) {
      pauseReadingTelemetryClock(true);
    }
    readingTelemetryPaused = nextPaused;
    if (!nextPaused && document.visibilityState === "visible") {
      resumeReadingTelemetryClock();
    }
  }

  function syncReadingTelemetryPaused() {
    setReadingTelemetryPaused(
      compactReadingTelemetryPaused || askRillReadingTelemetryPaused ||
        linkPreviewReadingTelemetryPaused
    );
  }

  window.rillSetLinkPreviewReadingPaused = function (paused) {
    linkPreviewReadingTelemetryPaused = Boolean(paused);
    syncReadingTelemetryPaused();
  };

  function readingTelemetryActive() {
    return Boolean(
      activeEntryId &&
        !readingTelemetryPaused &&
        openedAt > 0 &&
        document.visibilityState === "visible"
    );
  }

  function restoreFocusFromCompactChrome(hasReader, hasOrientation) {
    const active = document.activeElement;
    if (
      !(active instanceof Element) ||
      !active.closest(
        ".compact-navigation, .reader-return, .queue-return, .path-return"
      )
    ) {
      return;
    }
    if (hasReader) {
      focusReader();
    } else if (hasOrientation) {
      focusOrientation();
    } else {
      focusStory(activeEntryId, { reveal: false });
    }
  }

  function syncMobileSurfaces(shell, hasReader, hasOrientation) {
    if (!shell) return;

    const readerPane = document.querySelector(".reader-pane");
    const navigationSidebar = document.querySelector(".nav-sidebar");
    const storyPane = document.querySelector(".story-pane");
    if (!compactReaderMode.matches) {
      hideQueueEnd();
      compactReadingTelemetryPaused = false;
      syncReadingTelemetryPaused();
      delete shell.dataset.compactSurface;
      compactSurface = null;
      setSurfaceCovered(readerPane, false);
      setSidebarCovered(navigationSidebar, false);
      setSidebarCovered(storyPane, false);
      restoreFocusFromCompactChrome(hasReader, hasOrientation);
      return;
    }

    if (!compactSurface) {
      compactSurface = compactReaderAvailable(hasReader, hasOrientation)
        ? "reader"
        : "queue";
    }
    if (compactSurface !== "library" && pendingCompactQueue && !hasReader) {
      compactSurface = "queue";
    } else if (
      compactSurface !== "library" &&
      shell.classList.contains("orientation-queue-visible") &&
      !hasReader
    ) {
      compactSurface = "queue";
    } else if (
      hasOrientation &&
      !hasReader &&
      compactSurface !== "library"
    ) {
      compactSurface = "reader";
    }
    compactSurface = normalizedCompactSurface(
      compactSurface,
      hasReader,
      hasOrientation
    );
    shell.dataset.compactSurface = compactSurface;
    if (compactSurface !== "reader") hideQueueEnd();
    compactReadingTelemetryPaused = compactSurface !== "reader" || atQueueEnd;
    syncReadingTelemetryPaused();
    syncCompactSurfaceControls(shell, hasReader);

    const navigationHadFocus = setSidebarCovered(
      navigationSidebar,
      compactSurface !== "library"
    );
    const queueHadFocus = setSidebarCovered(
      storyPane,
      compactSurface !== "queue"
    );
    const readerHadFocus = Boolean(
      readerPane &&
        (readerPane === document.activeElement ||
          readerPane.contains(document.activeElement))
    );
    setSurfaceCovered(readerPane, compactSurface !== "reader");

    if (
      (navigationHadFocus || queueHadFocus || readerHadFocus) &&
      focusWasLost()
    ) {
      focusCompactSurface(compactSurface, hasReader);
    }
  }

  function syncReader() {
    syncReaderState();
    announceShownStory();
    reportShownIssue();
    syncOrientationRoom();
  }

  ["pointerdown", "keydown", "wheel"].forEach(function (type) {
    document.addEventListener(type, function (event) {
      readerActed = true;
      usingQueue = Boolean(event.target.closest?.(".story-pane"));
    }, { capture: true, passive: true });
  });

  // One page leaves before the next arrives, so a gap between them only counts
  // once it lasts.
  function watchForEmptyReader(empty) {
    if (!empty) {
      window.clearTimeout(readerEmptyTimer);
      readerEmptyTimer = null;
      readerEmpty = false;
    } else if (!readerEmpty && readerEmptyTimer === null) {
      readerEmptyTimer = window.setTimeout(function () {
        readerEmptyTimer = null;
        if (document.documentElement.classList.contains("shiny-busy")) {
          watchForEmptyReader(true);
          return;
        }
        readerEmpty = true;
        document.querySelector(".app-shell")?.classList
          .remove("orientation-queue-visible");
        syncOrientationRoom();
      }, 800);
    }
  }

  // Orientation, and a pick opened from it, get the whole width. The queue
  // folds away until the Reader asks for it.
  function orientationWantsRoom() {
    const shell = document.querySelector(".app-shell");
    if (
      !desktopReaderMode.matches ||
      !shell ||
      shell.classList.contains("orientation-queue-visible")
    ) return false;
    if (activeEntryId) return isPage(activeEntrySurface);
    if (shownPage()) return true;
    return readerEmpty ? false : queueFolded;
  }

  function syncOrientationRoom() {
    const wanted = orientationWantsRoom();
    if (wanted === queueFolded || !paneLayout("story_sidebar")) return;
    queueFolded = wanted;
    const shell = document.querySelector(".app-shell");
    shell.classList.toggle("on-orientation", wanted);
    const saved = savedPaneLayout?.states.find(({ id }) => id === "story_sidebar");
    if (saved) {
      saved.expanded = !wanted;
      return;
    }
    panesFoldedForAsk = panesFoldedForAsk.filter(id => id !== "story_sidebar");
    // Nothing should slide about while the page is still loading.
    shell.classList.toggle("is-arriving", !readerActed);
    setSidebarExpanded("story_sidebar", !wanted);
    whenPaneSettles("story_sidebar", () => shell.classList.remove("is-arriving"));
    if (!wanted && paneExpanded("reader_agent_sidebar")) foldPanesForAsk();
  }

  // On a phone, a story can stay open behind the queue. Only one on screen
  // counts here.
  function announceShownStory() {
    const covered = compactReaderMode.matches && compactSurface !== "reader";
    const id = covered ? null : activeEntryId;
    if (id === shownStoryId) return;
    revealStory(shownStoryId, id);
    shownStoryId = id;
    const title = document.getElementById("reader-document")?.dataset.title;
    document.dispatchEvent(new CustomEvent("rill:story", {
      detail: { id, title: id ? title : null }
    }));
  }

  // An issue counts as opened once it's on screen, not when it finishes behind
  // the queue or in a background tab.
  function reportShownIssue() {
    const covered = document.visibilityState !== "visible" ||
      (compactReaderMode.matches && compactSurface !== "reader");
    const page = covered ? null : document.getElementById("rill-newsletter");
    const id = page?.dataset.issueId || null;
    if (id === shownIssueId || !window.Shiny) return;
    shownIssueId = id;
    if (id) window.Shiny.setInputValue("newsletter_issue_shown", id, { priority: "event" });
  }

  function syncReaderState() {
    reportArticleTextReady();
    const documentNode = document.getElementById("reader-document");
    const nextId = documentNode && documentNode.dataset.entryId;
    const nextDocumentId = documentNode && documentNode.dataset.documentId;
    const nextSurface =
      (documentNode && documentNode.dataset.selectionSurface) || "story_list";
    const page = shownPage();
    const hasOrientation = Boolean(page);
    const hasReader = Boolean(nextId);
    const shell = document.querySelector(".app-shell");
    const selectionChanged = Boolean(
      nextId &&
        (nextId !== activeEntryId ||
          nextDocumentId !== activeDocumentId ||
          nextSurface !== activeEntrySurface)
    );
    localizeOrientationTimes();
    syncInvitation();
    syncDestinationModalFocus();
    if (page && pagePlace?.waiting) returnToPagePlace(page);
    if (shell) {
      // Orientation arriving on its own doesn't take the queue from a Reader who
      // is using it.
      if (hasOrientation && !shell.classList.contains("has-orientation") &&
          !hasReader && usingQueue && !activeEntryId) {
        shell.classList.add("orientation-queue-visible");
      }
      shell.classList.toggle("has-reader", hasReader);
      shell.classList.toggle("has-orientation", hasOrientation);
      const name = hasReader ? nextSurface : page?.id.replace("rill-", "");
      shell.dataset.page = isPage(name) ? name : "orientation";
      watchForEmptyReader(!hasOrientation && !hasReader);
    }
    if (compactReaderMode.matches && selectionChanged && !pendingCompactQueue) {
      compactSurface = "reader";
      pendingCompactQueue = false;
    } else if (
      compactReaderMode.matches &&
      compactSurface !== "library" &&
      !nextId &&
      activeEntryId &&
      pendingEntrySurface === null
    ) {
      if (
        isPage(activeEntrySurface) &&
        hasOrientation &&
        !pendingCompactQueue
      ) {
        if (shell) shell.classList.remove("orientation-queue-visible");
        compactSurface = "reader";
      } else {
        if (shell && hasOrientation) {
          shell.classList.add("orientation-queue-visible");
        }
        compactSurface = "queue";
      }
    }
    if (selectionChanged || !nextId) hideQueueEnd();
    syncMobileSurfaces(shell, hasReader, hasOrientation);

    if (!nextId) {
      restoreOrientationDismissFocus();
      const previousId = activeEntryId;
      const previousSurface = activeEntrySurface;
      const changingSelection = pendingEntrySurface !== null;
      activeEntryId = null;
      activeDocumentId = null;
      activeEntrySurface = null;
      if (previousId && !changingSelection) {
        if (isPage(previousSurface)) {
          if (hasOrientation) {
            pendingOrientationReturnFocus = null;
            if (shell) shell.classList.remove("orientation-queue-visible");
            focusOrientation();
          } else {
            deferOrientationReturnFocus(previousId);
          }
        } else {
          focusStory(previousId);
        }
      }
      if (pendingOrientationReturnFocus !== null && hasOrientation) {
        pendingOrientationReturnFocus = null;
        if (shell) shell.classList.remove("orientation-queue-visible");
        focusOrientation();
      }
      if (
        hasOrientation &&
        shell &&
        shell.classList.contains("orientation-queue-visible") &&
        focusWasLost()
      ) {
        focusStory(null, {
          reveal: compactReaderMode.matches
        });
      }
      return;
    }
    if (
      nextId === activeEntryId &&
      nextDocumentId === activeDocumentId &&
      nextSurface === activeEntrySurface
    ) {
      const readerSurfaceVisible =
        !compactReaderMode.matches || compactSurface === "reader";
      restoreOrientationDismissFocus();
      if (askedFromStream && !askedFromStream.isConnected) {
        askedFromStream = null;
        showStreamAfter();
      }
      if (readerSurfaceVisible && pendingReaderFocus) {
        focusReader();
      } else if (
        readerSurfaceVisible &&
        isPage(nextSurface) &&
        focusWasLost() &&
        !keepStreamFocus()
      ) {
        focusReader({ onlyIfLost: true });
      }
      return;
    }

    activeEntryId = lastStoryId = nextId;
    activeDocumentId = nextDocumentId;
    activeEntrySurface = nextSurface;
    pendingReaderFocus = !pendingCompactQueue &&
      (compactReaderMode.matches || isPage(activeEntrySurface));
    pendingEntrySurface = null;
    pendingOrientationSelectionCardId = null;
    accumulatedReadingMs = 0;
    const now = Date.now();
    openedAt =
      readingTelemetryPaused || document.visibilityState !== "visible"
        ? 0
        : now;
    lastHeartbeatAt = now;
    milestones = new Set();
    readingPlace = null;
    const scrollPane = document.querySelector(".reader-scroll");
    if (scrollPane) scrollPane.scrollTop = 0;
    send("article_impression", { scroll_percent: 0, dwell_seconds: 0 });
    if (pendingReaderFocus) {
      focusReader();
      recoverReaderFocus();
    }
  }

  function localizeOrientationTimes() {
    const formatter = new Intl.DateTimeFormat(undefined, {
      month: "short",
      day: "numeric",
      hour: "numeric",
      minute: "2-digit",
      timeZoneName: "short"
    });
    document.querySelectorAll(".orientation-evaluated time[datetime]").forEach(
      function (time) {
        const instant = new Date(time.dateTime);
        if (!Number.isNaN(instant.getTime())) {
          const localized = formatter.format(instant);
          if (time.textContent !== localized) time.textContent = localized;
        }
      }
    );
  }

  window.rillSelectEntry = function (
    id,
    position,
    surface = "story_list",
    provenance = null
  ) {
    if (!window.Shiny) return;
    pendingReaderDestination = null;
    const shell = document.getElementById("rill-app");
    pendingArticleTiming = shell && shell.dataset.operationalTelemetry === "true" &&
      window.crypto && typeof window.crypto.randomUUID === "function"
      ? { id: window.crypto.randomUUID().replaceAll("-", ""), started: performance.now() }
      : null;
    pendingCompactQueue = false;
    pendingEntrySurface = normalizeSelectionSurface(surface);
    pagePlace = null;
    if (id !== lastStoryId) leaveAskRill(pendingEntrySurface);
    if (id === activeEntryId && pendingEntrySurface === activeEntrySurface &&
        (!provenance || !provenance.document_id || provenance.document_id === activeDocumentId)) {
      hideQueueEnd();
      showCompactSurface("reader");
    }
    pendingOrientationSelectionCardId =
      pendingEntrySurface === "orientation" && provenance
        ? provenance.card_id || null
        : null;
    openedPick = pendingOrientationSelectionCardId;
    const payload = {
      id,
      position,
      surface: pendingEntrySurface,
      telemetry_id: pendingArticleTiming && pendingArticleTiming.id,
      request: ++selectionRequests,
      nonce: Math.random()
    };
    if (provenance) {
      [
        "document_id",
        "card_id",
        "revision_id",
        "basis_hash",
        "rationale_hash",
        "orientation_id",
        "highlight_id",
        "passage_id"
      ].forEach(function (key) {
        if (Object.prototype.hasOwnProperty.call(provenance, key)) {
          payload[key] = provenance[key];
        }
      });
    }
    window.Shiny.setInputValue(
      "select_entry",
      payload,
      { priority: "event" }
    );
    window.rillShowReadyStory?.(payload, pendingEntrySurface === "story_list" && !provenance);
  };

  window.rillDismissOrientation = function (
    cardId,
    revisionId,
    rationaleHash
  ) {
    if (!window.Shiny || !cardId) return;
    pendingOrientationDismissal = cardId;
    window.setTimeout(function () {
      if (pendingOrientationDismissal === cardId) {
        pendingOrientationDismissal = null;
      }
    }, 5000);
    window.Shiny.setInputValue(
      "dismiss_orientation_card",
      {
        card_id: cardId,
        revision_id: revisionId,
        rationale_hash: rationaleHash,
        nonce: Math.random()
      },
      { priority: "event" }
    );
  };

  window.rillRestoreOrientation = function (cardId, revisionId) {
    if (!window.Shiny || !cardId) return;
    pendingOrientationRestore = cardId;
    window.Shiny.setInputValue(
      "restore_orientation_card",
      { card_id: cardId, revision_id: revisionId, nonce: Math.random() },
      { priority: "event" }
    );
  };

  function revealOrientationQueue(_message) {
    const shell = document.querySelector(".app-shell");
    // A Reader who has opened the Library in the meantime stays there.
    const movedOn = compactReaderMode.matches && compactSurface === "library";
    if (shell) {
      shell.classList.add("orientation-queue-visible");
      if (compactReaderMode.matches && !movedOn) {
        compactSurface = "queue";
        pendingCompactQueue = true;
      }
    }
    syncReader();
    if (movedOn) return;
    if (desktopReaderMode.matches) showQueuePane();
    const reveal = compactReaderMode.matches;
    focusStory(null, { reveal });
    window.setTimeout(function () {
      const currentShell = document.querySelector(".app-shell");
      if (
        currentShell &&
        currentShell.classList.contains("orientation-queue-visible") &&
        !document.getElementById("reader-document") &&
        focusWasLost()
      ) {
        focusStory(null, { reveal });
      }
    }, 150);
  }

  window.rillBrowseQueue = function () {
    if (!window.Shiny) return;
    pendingReaderDestination = null;
    window.Shiny.setInputValue(
      "browse_orientation_queue",
      { nonce: Math.random() },
      { priority: "event" }
    );
  };

  window.rillBrowseOrientationTheme = function (themeId) {
    if (!window.Shiny || !themeId) return;
    pendingReaderDestination = null;
    window.Shiny.setInputValue(
      "browse_orientation_theme",
      { theme_id: themeId, nonce: Math.random() },
      { priority: "event" }
    );
  };

  // A plain click on a story in the newsletter opens it in Rill. Any other
  // click, such as one for a new tab, goes to the source. On the Highlights page,
  // a passage opens its story there and a title opens it from the top.
  document.addEventListener("click", function (event) {
    const link = event.target.closest?.(pageLinks);
    if (!link || (link.matches("a") && (event.button || event.metaKey ||
        event.ctrlKey || event.shiftKey || event.altKey))) return;
    event.preventDefault();
    const { entryId, documentId = null, highlightId = null } = link.dataset;
    const surface = link.closest("#rill-highlights") ? "highlights" : "newsletter";
    const open = () => {
      window.rillSelectEntry(entryId, null, surface, {
        document_id: documentId, highlight_id: highlightId
      });
    };
    if (link.matches(".highlight-row-passage")) window.rillStartAtHighlight(link, open);
    else open();
    pagePlace = {
      page: shownPage()?.id,
      top: document.querySelector(".reader-scroll")?.scrollTop || 0,
      link: Array.from(document.querySelectorAll(pageLinks)).indexOf(link),
      highlight: highlightId,
      questionEntry: link.matches(".question-hit") ? entryId : null,
      kind: link.className
    };
  });

  // The page that offers Orientation, when it's available but off.
  const invitationKey = "rill-orientation-declined";

  function syncInvitation() {
    const page = document.querySelector(".orientation-invitation");
    if (!page) return;
    let declined = null;
    try {
      declined = window.localStorage.getItem(invitationKey);
    } catch (_error) {
      // Without storage, the offer comes back on the next visit.
    }
    page.classList.toggle(
      "is-declined",
      page.classList.contains("is-declined") || declined === page.dataset.destination
    );
  }

  function answerInvitation(declined) {
    const page = document.querySelector(".orientation-invitation");
    if (!page) return;
    try {
      if (declined) window.localStorage.setItem(invitationKey, page.dataset.destination);
      else window.localStorage.removeItem(invitationKey);
    } catch (_error) {
      // The answer still holds for this visit.
    }
    page.classList.toggle("is-declined", declined);
    const heading = page.querySelector(declined ? ".orientation-quiet h1" : ".orientation-invite h1");
    heading.setAttribute("tabindex", "-1");
    heading.focus({ preventScroll: true });
  }

  window.rillDeclineOrientation = () => answerInvitation(true);
  window.rillInviteOrientation = () => answerInvitation(false);

  // The page answers with a new one, which takes the focus that the button had.
  function askOrientation(button, name, value) {
    if (!window.Shiny) return;
    button.disabled = true;
    if (button.closest("#stream-after")) {
      askedFromStream = button;
    } else {
      document.querySelector(".app-shell")?.classList.remove("orientation-queue-visible");
      pendingOrientationReturnFocus = "";
    }
    window.setTimeout(function () {
      if (askedFromStream === button) askedFromStream = null;
      if (pendingOrientationReturnFocus === "") pendingOrientationReturnFocus = null;
      button.disabled = false;
    }, 5000);
    window.Shiny.setInputValue(name, value, { priority: "event" });
  }

  window.rillTurnOnOrientation = button => askOrientation(button, "orientation_start", Math.random());
  window.rillLookAgain = button => askOrientation(button, "look_again", Math.random());
  window.rillShowNewPicks = (button, revisionId) =>
    askOrientation(button, "show_new_picks", { revision_id: revisionId });

  function revealOrientation() {
    const shell = document.querySelector(".app-shell");
    pendingCompactQueue = false;
    if (shell) shell.classList.remove("orientation-queue-visible");
    if (compactReaderMode.matches) compactSurface = "reader";
    syncReader();
    focusOrientation();
  }

  window.rillShowOrientation = function () {
    window.rillCancelQueueNavigation?.();
    if (document.getElementById("rill-orientation")) {
      pendingReaderDestination = null;
      revealOrientation();
      return;
    }
    if (!window.Shiny) return;
    pendingReaderDestination = {destination: "orientation", request_id: String(++readerDestinationSequence)};
    pendingEntrySurface = "orientation";
    pendingCompactQueue = false;
    window.Shiny.setInputValue("show_orientation", pendingReaderDestination, {priority: "event"});
  };

  // The issue the Reader was on, the latest, or the one with this ID.
  window.rillShowNewsletter = function (issueId = null) {
    window.rillCancelQueueNavigation?.();
    if (document.getElementById("rill-newsletter") && !issueId) {
      pendingReaderDestination = null;
      revealOrientation();
      return;
    }
    if (!window.Shiny) return;
    if (issueId) pagePlace = null;
    pendingReaderDestination = {destination: "newsletter", request_id: String(++readerDestinationSequence)};
    pendingEntrySurface = "newsletter";
    pendingCompactQueue = false;
    window.Shiny.setInputValue(
      "show_newsletter",
      {...pendingReaderDestination, issue_id: issueId},
      {priority: "event"}
    );
  };

  // The stories already read leave the queue when the Reader refreshes it, except
  // the one on screen. On a phone, the Library covers that one.
  window.rillRefreshQueue = function () {
    window.Shiny?.setInputValue("refresh_queue", {
      reading: !compactReaderMode.matches
    }, { priority: "event" });
  };

  window.rillShowHighlights = function () {
    window.rillCancelQueueNavigation?.();
    if (document.getElementById("rill-highlights")) {
      pendingReaderDestination = null;
      revealOrientation();
      return;
    }
    if (!window.Shiny) return;
    pendingReaderDestination = {destination: "highlights", request_id: String(++readerDestinationSequence)};
    pendingEntrySurface = "highlights";
    pendingCompactQueue = false;
    window.Shiny.setInputValue("show_highlights", pendingReaderDestination, {priority: "event"});
  };

  window.rillReopenLastAnswer = function () {
    if (!window.Shiny) return;
    window.rillCancelQueueNavigation?.();
    pendingReaderDestination = {destination: "last_answer", request_id: String(++readerDestinationSequence)};
    pendingEntrySurface = "story_list";
    pendingCompactQueue = false;
    window.Shiny.setInputValue("reopen_last_answer", pendingReaderDestination, {priority: "event"});
  };

  window.rillOpenLibrary = function () {
    pendingReaderDestination = null;
    showCompactSurface("library", { remember: true });
  };

  window.rillCloseLibrary = function () {
    pendingReaderDestination = null;
    const destination = compactReturnSurface;
    compactReturnSurface = "queue";
    showCompactSurface(destination);
  };

  window.rillOpenQueue = function (options = {}) {
    pendingReaderDestination = null;
    window.rillCancelQueueNavigation?.();
    const shell = document.querySelector(".app-shell");
    if (
      shell &&
      (desktopReaderMode.matches || shownPage())
    ) {
      shell.classList.add("orientation-queue-visible");
    }
    if (compactReaderMode.matches) {
      showCompactSurface("queue", { ...options, remember: true });
    } else {
      closeLibraryDrawer();
      showQueuePane();
      syncOrientationRoom();
    }
  };

  window.rillReturnToReading = function () {
    pendingReaderDestination = null;
    const shell = document.querySelector(".app-shell");
    if (shell) shell.classList.remove("orientation-queue-visible");
    showCompactSurface("reader");
  };

  // Library choices all change the queue, so each one brings the queue forward.
  function selectInLibrary(input, id) {
    if (!window.Shiny) return;
    pendingReaderDestination = null;
    showQueueForLibrary();
    document.dispatchEvent(new CustomEvent("rill:library-choice"));
    window.Shiny.setInputValue(
      input,
      { id, nonce: Math.random() },
      { priority: "event" }
    );
  }

  function showQueueForLibrary() {
    const shell = document.querySelector(".app-shell");
    if (compactReaderMode.matches) pendingCompactQueue = true;
    if (
      shell &&
      (desktopReaderMode.matches || shownPage())
    ) {
      shell.classList.add("orientation-queue-visible");
    }
    showCompactSurface("queue", { focus: false });
    closeLibraryDrawer();
    if (queueFolded) {
      showQueuePane();
      syncOrientationRoom();
    }
  }

  window.rillFeedRow = function (button) {
    window.Shiny?.setInputValue(
      button.dataset.input,
      { action: button.dataset.action, ids: JSON.parse(button.dataset.ids) },
      { priority: "event" }
    );
  };

  window.rillSelectFeed = id => selectInLibrary("select_feed", id);
  window.rillSelectFolder = id => selectInLibrary("select_folder", id);
  window.rillSelectGroup = id => selectInLibrary("select_group", id);

  window.rillCloseReader = function () {
    if (!window.Shiny) return;
    pendingEntrySurface = null;
    window.Shiny.setInputValue(
      "close_reader",
      { nonce: Math.random() },
      { priority: "event" }
    );
  };

  // Back to where the story was opened from.
  function leaveCompactStory() {
    if (activeEntrySurface === "orientation") window.rillShowOrientation();
    else if (activeEntrySurface === "newsletter") window.rillShowNewsletter();
    else if (activeEntrySurface === "highlights") window.rillShowHighlights();
    else window.rillOpenQueue();
  }

  // The dialog that deleted it would return focus to a button that's gone too.
  function leaveDeletedStory(_message) {
    const entryId = activeEntryId;
    const compact = compactReaderMode.matches;
    if (compact) leaveCompactStory();
    const settle = function () {
      if (!focusWasLost()) return;
      if (compact) focusCompactSurface(compactSurface, false);
      else deferOrientationReturnFocus(entryId);
    };
    if (document.getElementById("shiny-modal")) {
      window.jQuery(document).one("hidden.bs.modal", () => window.setTimeout(settle));
    } else {
      settle();
    }
  }

  window.rillLeaveStory = function () {
    if (compactReaderMode.matches) leaveCompactStory();
    else window.rillCloseReader();
  };

  window.rillTrack = function (type) {
    send(type, {
      dwell_seconds: readingDwellSeconds()
    });
  };

  const choiceInputTypes = ["radio", "checkbox", "button", "submit", "reset"];

  function isEditableTarget(target) {
    if (!target || typeof target.closest !== "function") return false;
    if (target.isContentEditable) return true;
    const field = target.closest(
      "input, textarea, select, [contenteditable='true']"
    );
    // Letters don't type into choices such as the view radios, so shortcuts
    // keep working after choosing a view.
    return Boolean(
      field &&
        !(field.tagName === "INPUT" && choiceInputTypes.includes(field.type))
    );
  }

  // The other picks, while one of them is on screen. The queue has its own
  // order, so a Reader who came from Orientation moves between picks instead.
  function pickStones() {
    if (
      activeEntrySurface !== "orientation" ||
      (compactReaderMode.matches && compactSurface !== "reader")
    ) return [];
    return Array.from(document.querySelectorAll(".reader-path .path-stone"));
  }

  function currentStone(stones) {
    return stones.findIndex(stone => stone.getAttribute("aria-current") === "true");
  }

  // The next pick the Reader hasn't opened, starting from this one.
  function nextUnreadStone(stones) {
    const current = currentStone(stones);
    return [...stones.slice(current + 1), ...stones.slice(0, Math.max(0, current))]
      .find(stone => !stone.classList.contains("is-read"));
  }

  // The next one is the pick that the end of the story shows. After the last,
  // the end of the story is what's left.
  function movePick(stones, direction) {
    const next = direction > 0
      ? nextUnreadStone(stones)
      : stones[currentStone(stones) - 1];
    if (!next) return direction > 0 && showStreamAfter();
    next.click();
    return true;
  }

  function queuePosition() {
    const cards = Array.from(document.querySelectorAll(".story-card"));
    const index = cards.findIndex(card => card.classList.contains("is-selected"));
    return { cards, index, upcoming: index < 0 ? null : cards[index + 1] };
  }

  // The open story is the last one, with no more to load.
  function lastInQueue({ index, upcoming } = queuePosition()) {
    return index >= 0 && !upcoming && !document.querySelector("#queue_more");
  }

  function firstUnreadCard() {
    return document.querySelector(
      "#story_list .story-row:not(.is-read, .is-selected) .story-card"
    );
  }

  // The queue can change while its end is on screen.
  function describeQueueEnd() {
    const unread = document.querySelectorAll(
      "#story_list .story-row:not(.is-read, .is-selected)"
    ).length;
    const searching = document.getElementById("story_search")?.value.trim();
    const queue = searching
      ? "your search"
      : document.querySelector("#list_title h1")?.textContent || "your queue";
    const next = document.querySelector(".queue-end-next");
    const parts = [
      ["#queue-end-title", unread ? "That was the last story" : "You\u2019re all caught up"],
      [".queue-end-detail", !unread
        ? `That was the last story in ${queue}.`
        : unread === 1
          ? `1 earlier story in ${queue} is still unread.`
          : `${unread} earlier stories in ${queue} are still unread.`],
      [".queue-end-story", firstUnreadCard()?.querySelector("h3")?.textContent || ""]
    ];
    parts.forEach(function ([selector, text]) {
      const element = document.querySelector(selector);
      if (element.textContent !== text) element.textContent = text;
    });
    if (next.hidden !== !unread) next.hidden = !unread;
  }

  // A desktop shows the queue beside the story. On a phone the last story would
  // otherwise just stop, so the end gets a page of its own.
  function toggleQueueEnd(shown) {
    atQueueEnd = shown;
    document.querySelector(".app-shell")?.classList.toggle("at-queue-end", shown);
    document.getElementById("queue-end").hidden = !shown;
    [".reader-toolbar-slot", ".reader-scroll"].forEach(function (selector) {
      setSurfaceCovered(document.querySelector(selector), shown);
    });
  }

  function hideQueueEnd() {
    if (atQueueEnd) toggleQueueEnd(false);
  }

  function showQueueEnd() {
    if (!compactReaderMode.matches || compactSurface !== "reader" || !lastInQueue()) return false;
    resetReaderSwipe();
    describeQueueEnd();
    toggleQueueEnd(true);
    syncReader();
    slideIn(document.getElementById("queue-end"), "12%");
    placeFocus(() => document.getElementById("queue-end-title")?.focus({ preventScroll: true }));
    return true;
  }

  function leaveQueueEnd() {
    resetReaderSwipe();
    hideQueueEnd();
    syncReader();
    slideIn(document.querySelector(".reader-scroll"), "-12%");
    focusReader();
    return true;
  }

  window.rillLeaveQueueEnd = leaveQueueEnd;
  window.rillOpenNextUnread = function () {
    firstUnreadCard()?.click();
  };

  function moveStory(direction) {
    const shell = document.querySelector(".app-shell");
    if (compactReaderMode.matches && compactSurface === "library") {
      return false;
    }
    if (atQueueEnd) return direction < 0 && leaveQueueEnd();
    const stones = pickStones();
    if (stones.length) return movePick(stones, direction);
    if (
      shell &&
      shell.classList.contains("has-orientation") &&
      !shell.classList.contains("orientation-queue-visible") &&
      !activeEntryId
    ) {
      const pick = document.querySelector(".orientation-step.is-next .orientation-read");
      if (direction < 0 || !pick) return false;
      pick.click();
      return true;
    }

    const { cards, index: selectedIndex } = queuePosition();
    if (!cards.length) return false;

    const nextIndex =
      selectedIndex < 0
        ? direction > 0
          ? 0
          : cards.length - 1
        : Math.max(0, Math.min(cards.length - 1, selectedIndex + direction));

    if (nextIndex === selectedIndex) {
      return direction > 0 &&
        (Boolean(window.rillLoadNextStory?.(cards[selectedIndex])) || showQueueEnd());
    }

    window.rillCancelQueueNavigation?.();

    cards[nextIndex].scrollIntoView({ block: "nearest" });
    cards[nextIndex].click();
    return true;
  }

  window.rillMoveStory = moveStory;

  const reducedMotion = window.matchMedia("(prefers-reduced-motion: reduce)");
  let readerSwipe = null;
  let turningPage = null;
  let arrival = null;
  let suppressReaderClickUntil = 0;

  // Only use the titles already on this device. Peeking must not open a story.
  function swipeDestination(next) {
    if (atQueueEnd) {
      return next
        ? { label: "End of queue", unavailable: true }
        : { label: "Back", title: document.getElementById("reader-document")?.dataset.title };
    }
    if (!next) {
      const title = {
        orientation: "Orientation",
        newsletter: "Newsletter",
        highlights: "Highlights"
      }[activeEntrySurface] || "Queue";
      return { label: "Back", title };
    }
    if (document.querySelector(".reader-next")?.disabled !== false) {
      return { label: "End of queue", unavailable: true };
    }
    const stones = pickStones();
    if (stones.length) {
      const pick = nextUnreadStone(stones);
      return pick ? { label: "Next pick", title: pick.dataset.title, target: pick }
        : { label: "Back", title: "Orientation" };
    }
    const { upcoming, index } = queuePosition();
    if (index < 0) return { label: "End of queue", unavailable: true };
    if (lastInQueue()) return { label: "Next", title: "End of the queue" };
    const title = upcoming?.querySelector("h3")?.textContent;
    return { label: "Next", title: title || "More stories in this queue", target: upcoming?.dataset.entryId };
  }

  function resetReaderSwipe() {
    readerSwipe = null;
    if (!turningPage) return;
    const { surface, preview, timer } = turningPage;
    clearTimeout(timer);
    surface.classList.remove("is-reader-swiping", "is-reader-swipe-armed",
      "is-reader-opening", "is-reader-settling");
    surface.style.removeProperty("--reader-swipe-distance");
    delete surface.dataset.swipeDirection;
    delete preview.dataset.label;
    delete preview.dataset.title;
    delete preview.dataset.detail;
    turningPage = null;
  }

  function cancelReaderSwipe() {
    readerSwipe = null;
    if (!turningPage || turningPage.opening) return;
    if (reducedMotion.matches) return resetReaderSwipe();
    const { surface } = turningPage;
    surface.classList.add("is-reader-settling");
    surface.style.setProperty("--reader-swipe-distance", "0px");
    clearTimeout(turningPage.timer);
    turningPage.timer = setTimeout(resetReaderSwipe, 200);
  }

  // Keep the old page out of the way until the new story is actually on screen.
  // The toolbar and a swipe back remain available even on a slow connection.
  function finishReaderSwipe(swipe) {
    const { next, surface } = swipe;
    if (next) {
      // The queue can refresh while a finger is down.
      const destination = swipeDestination(true);
      if (destination.unavailable || destination.target !== swipe.destination.target) {
        return cancelReaderSwipe();
      }
    }
    if (atQueueEnd) return leaveQueueEnd();
    if (next && !pickStones().length && lastInQueue()) return showQueueEnd();
    swipe.opening = true;
    surface.classList.add("is-reader-opening");
    surface.style.setProperty("--reader-swipe-distance", next ? "-100%" : "100%");
    swipe.timer = setTimeout(resetReaderSwipe, 15000);
    // The old page is out of the way, so a turn after the last pick goes back.
    const stones = pickStones();
    if (!next || (stones.length && !nextUnreadStone(stones))) leaveCompactStory();
    else if (!moveStory(1)) resetReaderSwipe();
  }

  function revealStory(previousId, id) {
    const swiped = turningPage?.opening;
    arrival?.cancel();
    if (swiped && !id && compactSurface === "queue" && !reducedMotion.matches) {
      // Finish the turn while the reader fades behind the queue.
      clearTimeout(turningPage.timer);
      turningPage.timer = setTimeout(resetReaderSwipe, 200);
      return;
    }
    resetReaderSwipe();
    if (!previousId || !id) return;
    const pane = document.querySelector(".reader-scroll");
    if (swiped) slideIn(pane, "12%");
    else arrive(pane, "translateY(5px)", 140);
  }

  function arrive(pane, from, duration) {
    arrival?.cancel();
    if (reducedMotion.matches) return;
    arrival = pane?.animate?.([
      { transform: from, opacity: 0.6 },
      { transform: "none", opacity: 1 }
    ], { duration, easing: "cubic-bezier(.2,.7,.25,1)" });
  }

  function slideIn(pane, from) {
    arrive(pane, `translateX(${from})`, 190);
  }

  listenForMediaQueryChange(compactReaderMode, () => {
    resetReaderSwipe();
    syncReader();
    syncStoryNavigation();
  });
  listenForMediaQueryChange(reducedMotion, () => {
    arrival?.cancel();
    resetReaderSwipe();
  });

  document.addEventListener("pointerdown", function (event) {
    suppressReaderClickUntil = 0;
    if (readerSwipe) return cancelReaderSwipe();
    if (!compactReaderMode.matches || compactSurface !== "reader" ||
        event.pointerType === "mouse" || !event.isPrimary ||
        event.clientX < 24 || event.clientX > window.innerWidth - 24 ||
        !event.target.closest("#reader-document, #stream-after, .article-header, .reader-swipe-preview, .queue-end") ||
        event.target.closest("a, button:not(.next-story, .queue-end *), input, textarea, select, [contenteditable], pre, table, video, audio, iframe, summary") ||
        window.getSelection()?.toString() || visibleDialogOwnsEscape()) return;
    const surface = event.target.closest(".reader-surface");
    if (!surface || !activeEntryId) return;
    if (!turningPage?.opening) resetReaderSwipe();
    readerSwipe = {
      id: event.pointerId, x: event.clientX, y: event.clientY,
      lastX: event.clientX, lastTime: event.timeStamp, speed: 0,
      surface, preview: surface.querySelector(".reader-swipe-preview"),
      threshold: Math.min(88, Math.max(60, window.innerWidth * 0.2))
    };
  });

  document.addEventListener("pointermove", function (event) {
    const swipe = readerSwipe;
    if (!swipe || event.pointerId !== swipe.id) return;
    const dx = event.clientX - swipe.x;
    const dy = event.clientY - swipe.y;
    if (window.getSelection()?.toString()) return cancelReaderSwipe();
    if (!swipe.horizontal) {
      if (Math.abs(dy) > 12 && Math.abs(dy) > Math.abs(dx)) return cancelReaderSwipe();
      if (Math.abs(dx) < 12 || Math.abs(dx) < Math.abs(dy) * 1.5) return;
      swipe.horizontal = true;
      swipe.surface.setPointerCapture(event.pointerId);
      arrival?.cancel();
    }
    const elapsed = event.timeStamp - swipe.lastTime;
    if (elapsed > 0) swipe.speed = (event.clientX - swipe.lastX) / elapsed;
    swipe.lastTime = event.timeStamp;
    swipe.lastX = event.clientX;
    if (event.cancelable) event.preventDefault();
    if (turningPage?.opening) return;

    const { surface, preview } = swipe;
    const next = dx < 0;
    if (swipe.next !== next) {
      swipe.next = next;
      swipe.destination = swipeDestination(next);
      preview.dataset.label = swipe.destination.label;
      preview.dataset.title = swipe.destination.title || "";
      surface.dataset.swipeDirection = next ? "next" : "back";
    }
    turningPage = swipe;
    const unavailable = swipe.destination.unavailable;
    const distance = unavailable ? dx / (1 + Math.abs(dx) / 170) : dx;
    const width = Math.abs(distance);
    preview.dataset.detail = width >= 120 ? "title" : width >= 60 ? "label" : "arrow";
    surface.classList.add("is-reader-swiping");
    surface.classList.toggle("is-reader-swipe-armed", !unavailable && Math.abs(dx) >= swipe.threshold);
    surface.style.setProperty("--reader-swipe-distance", distance + "px");
  }, {passive: false});

  document.addEventListener("pointerup", function (event) {
    const swipe = readerSwipe;
    if (!swipe || event.pointerId !== swipe.id) return;
    readerSwipe = null;
    if (!swipe.horizontal) return;
    suppressReaderClickUntil = performance.now() + 350;
    if (event.cancelable) event.preventDefault();
    const dx = event.clientX - swipe.x;
    const flick = Math.abs(dx) >= 40 && swipe.speed * Math.sign(dx) > 0.55 &&
      event.timeStamp - swipe.lastTime < 80;
    if ((!flick && Math.abs(dx) < swipe.threshold) || window.getSelection()?.toString() ||
        visibleDialogOwnsEscape()) return cancelReaderSwipe();
    if (turningPage?.opening) {
      if (dx > 0 && turningPage.next) leaveCompactStory();
      return;
    }
    if (swipe.next !== (dx < 0) || swipe.destination.unavailable) return cancelReaderSwipe();
    finishReaderSwipe(swipe);
  });

  document.addEventListener("pointercancel", cancelReaderSwipe);
  document.addEventListener("lostpointercapture", event => {
    if (readerSwipe?.id === event.pointerId && event.target === readerSwipe.surface) cancelReaderSwipe();
  });
  document.addEventListener("touchstart", event => {
    if (event.touches.length > 1) cancelReaderSwipe();
  }, {passive: true});
  document.addEventListener("click", event => {
    if (event.detail !== 0 && performance.now() < suppressReaderClickUntil &&
        event.target.closest(".reader-scroll, .queue-end")) {
      event.preventDefault();
      event.stopImmediatePropagation();
    }
  }, true);

  function openOriginal() {
    const link = document.querySelector(".original-link");
    if (!link) return false;
    link.click();
    return true;
  }

  function toggleReaderAction(id) {
    const button = document.getElementById(id);
    if (!button) return false;
    button.click();
    return true;
  }

  // The focused story in the queue, or else the open one.
  function toggleRead() {
    const row = document.activeElement?.closest(".story-row") ||
      document.querySelector(".story-card.is-selected")?.closest(".story-row");
    const button = row?.querySelector(".story-read") ||
      document.querySelector(".reader-read-state");
    if (!button) return false;
    button.click();
    return true;
  }

  function toggleAskRillFromKeyboard() {
    const trigger = document.querySelector(".reader-agent-trigger");
    if (!trigger) return false;
    if (window.rillAskAboutPassage("ask", trigger)) return true;
    if (paneExpanded("reader_agent_sidebar")) window.rillCloseAskRill();
    else window.rillOpenAskRill(trigger, true);
    return true;
  }

  function visibleDialogOwnsEscape() {
    return matchingNodes(
      document,
      '.modal.show, dialog[open], [role="dialog"], [role="alertdialog"], [popover]'
    ).some(function (dialog) {
      return dialog.getClientRects().length > 0;
    });
  }

  function handleAskRillEscape(event) {
    if (
      event.defaultPrevented ||
      event.isComposing ||
      event.altKey ||
      event.ctrlKey ||
      event.metaKey ||
      event.shiftKey ||
      event.key.toLowerCase() !== "escape"
    ) {
      return;
    }
    if (visibleDialogOwnsEscape()) {
      dialogOwnedEscapeEvents.add(event);
      return;
    }
    if (window.rillCloseLinkPreview?.()) {
      event.preventDefault();
      return;
    }

    if (event.target.closest?.(".rill-menu")?.querySelector(".show")) return;
    if (event.target.closest?.(".my-note-editor, #highlight-actions")) return;
    if (event.target.closest?.(".queue-search")) return;
    if (closeLibraryDrawer()) {
      document.querySelector(".library-toggle")?.focus({ preventScroll: true });
      event.preventDefault();
      return;
    }
    if (savedPaneLayout) {
      focusPane("restore");
      event.preventDefault();
      return;
    }
    const { layout } = readerAgentElements();
    if (!layout || layout.classList.contains("sidebar-collapsed")) return;
    setSidebarExpanded("reader_agent_sidebar", false);
    event.preventDefault();
  }

  function submitAddress(event) {
    const button = { new_feed_url: "add_feed", new_link_url: "save_link" }[event.target.id];
    if (!button || event.key !== "Enter" || event.isComposing) return;
    event.preventDefault();
    // Shiny waits for a pause in typing unless the field says it has changed.
    event.target.dispatchEvent(new Event("change", { bubbles: true }));
    document.getElementById(button)?.click();
  }

  function handleShortcut(event) {
    if (
      event.defaultPrevented ||
      event.isComposing ||
      event.altKey ||
      event.ctrlKey ||
      event.metaKey ||
      (event.shiftKey && !["?", "/"].includes(event.key))
    ) {
      return;
    }

    const key = event.key.toLowerCase();
    if (isEditableTarget(event.target)) return;
    if (key === "escape" && dialogOwnedEscapeEvents.has(event)) return;
    // Stories behind an open dialog must not move, open, or change state.
    if (key !== "escape" && visibleDialogOwnsEscape()) return;
    if (
      key !== "escape" &&
      // Ask Rill covers a phone's screen, and A closes it again.
      ((askRillReadingTelemetryPaused && key !== "a") ||
        (compactReaderMode.matches && compactSurface === "library"))
    ) {
      return;
    }

    // The last story is out of sight, so its own shortcuts wait.
    if (atQueueEnd && !["j", "k", "escape", "/", "?"].includes(key)) return;

    let handled = false;
    if (key === "j") handled = moveStory(1);
    if (key === "k") handled = moveStory(-1);
    if (key === "n") handled = Boolean(window.rillNextNote?.());
    if (key === "h") handled = Boolean(window.rillHighlight?.());
    if (key === "o") handled = openOriginal();
    if (key === "s") handled = toggleReaderAction("toggle_save");
    if (key === "f") handled = toggleReaderAction("toggle_star");
    if (key === "m") handled = toggleRead();
    if (key === "a") handled = toggleAskRillFromKeyboard();
    if (key === "/") {
      window.rillOpenSearch();
      handled = true;
    }
    if (key === "?") {
      window.rillShowShortcuts();
      handled = true;
    }
    if (key === "escape") {
      const shell = document.querySelector(".app-shell");
      if (window.rillCloseHighlightMenu?.()) {
        handled = true;
      } else if (
        compactReaderMode.matches &&
        compactSurface === "library"
      ) {
        window.rillCloseLibrary();
        handled = true;
      } else if (
        compactReaderMode.matches &&
        compactSurface === "queue" &&
        activeEntryId
      ) {
        window.rillReturnToReading();
        handled = true;
      } else if (
        compactReaderMode.matches &&
        compactSurface === "reader" &&
        activeEntryId
      ) {
        leaveCompactStory();
        handled = true;
      } else if (activeEntryId) {
        window.rillCloseReader();
        handled = true;
      } else if (window.rillCloseSearch()) {
        handled = true;
      } else if (
        shell &&
        shell.classList.contains("has-orientation") &&
        shell.classList.contains("orientation-queue-visible")
      ) {
        window.rillShowOrientation();
        handled = true;
      }
    }

    if (handled) event.preventDefault();
  }

  // Opening or closing a pane rewraps the article. Remember which passage is at
  // the top, and how far into it, so the Reader never loses their line.
  function rememberReadingPlace(scrollPane) {
    const top = scrollPane.getBoundingClientRect().top;
    const passage = Array.from(document.querySelectorAll(
      "#reader-document :is(p, li, h2, h3, h4, pre, figure, table, blockquote)"
    )).find(node => node.getBoundingClientRect().bottom > top);
    const bounds = passage?.getBoundingClientRect();
    readingPlace = scrollPane.scrollTop > 0 && bounds && bounds.top < top + 80
      ? { passage, fraction: (top - bounds.top) / Math.max(1, bounds.height) }
      : null;
  }

  function restoreReadingPlace(scrollPane) {
    if (!readingPlace?.passage.isConnected) return;
    const bounds = readingPlace.passage.getBoundingClientRect();
    scrollPane.scrollTop += bounds.top +
      readingPlace.fraction * bounds.height -
      scrollPane.getBoundingClientRect().top;
  }

  // How much of the article is behind the Reader, from 0 to 1. What comes after
  // the article doesn't count.
  function articleProgress() {
    const scrollPane = document.querySelector(".reader-scroll");
    const article = document.getElementById("reader-document");
    if (!scrollPane || !article) return 0;
    const below = article.getBoundingClientRect().bottom -
      scrollPane.getBoundingClientRect().top - scrollPane.clientHeight;
    const total = below + scrollPane.scrollTop;
    return total > 1 ? Math.min(1, scrollPane.scrollTop / total) : 1;
  }

  window.rillArticleProgress = articleProgress;

  function watchScroll() {
    const scrollPane = document.querySelector(".reader-scroll");
    if (!scrollPane) return;
    let settled = null;
    let width = scrollPane.clientWidth;
    new ResizeObserver(function () {
      if (scrollPane.clientWidth === width) return;
      width = scrollPane.clientWidth;
      restoreReadingPlace(scrollPane);
    }).observe(scrollPane);
    document.addEventListener("rill:text-settings", function () {
      restoreReadingPlace(scrollPane);
    });
    scrollPane.addEventListener(
      "scroll",
      function () {
        window.clearTimeout(settled);
        settled = window.setTimeout(() => rememberReadingPlace(scrollPane), 120);
        if (!readingTelemetryActive()) return;
        const percent = Math.round(articleProgress() * 100);
        [25, 50, 75, 100].forEach(function (milestone) {
          if (percent >= milestone && !milestones.has(milestone)) {
            milestones.add(milestone);
            send("scroll_milestone", {
              scroll_percent: milestone,
              dwell_seconds: readingDwellSeconds()
            });
          }
        });
      },
      { passive: true }
    );
  }

  function heartbeat() {
    if (!readingTelemetryActive()) return;
    const now = Date.now();
    const seconds = Math.round((now - lastHeartbeatAt) / 1000);
    lastHeartbeatAt = now;
    send("dwell_heartbeat", { dwell_seconds: seconds });
  }

  function registerFileReset() {
    if (fileResetRegistered || !window.Shiny) return;
    window.Shiny.addCustomMessageHandler("rill-reset-file", function (id) {
      const input = document.getElementById(id);
      if (!input) return;
      input.value = "";
      const container = input.closest(".shiny-input-container");
      const filename = container && container.querySelector("input[type='text']");
      if (filename) filename.value = "";
    });
    fileResetRegistered = true;
  }

  function registerQueueBrowse() {
    if (queueBrowseRegistered || !window.Shiny) return;
    window.Shiny.addCustomMessageHandler(
      "rill-browse-queue-ready",
      revealOrientationQueue
    );
    queueBrowseRegistered = true;
  }

  function registerOrientationActionMessages() {
    if (orientationActionMessagesRegistered || !window.Shiny) return;
    window.Shiny.addCustomMessageHandler(
      "rill-orientation-action-rejected",
      function (message) {
        resetReaderSwipe();
        const cardId =
          message.action === "dismiss"
            ? pendingOrientationDismissal
            : pendingOrientationSelectionCardId;
        pendingOrientationDismissal = null;
        pendingOrientationSelectionCardId = null;
        window.rillForgetPassage?.();
        pendingEntrySurface = null;
        pendingReaderFocus = false;
        const card =
          cardId &&
          document.querySelector(
            `.orientation-step[data-card-id="${CSS.escape(cardId)}"]`
          );
        const action =
          card &&
          (card.querySelector(".orientation-read") ||
            card.querySelector(".orientation-dismiss"));
        if (action) {
          action.focus({ preventScroll: true });
        } else {
          focusOrientation();
        }
      }
    );
    window.Shiny.addCustomMessageHandler(
      "rill-reader-destination",
      function (message) {
        if (!pendingReaderDestination || pendingReaderDestination.destination !== message.destination ||
            pendingReaderDestination.request_id !== message.request_id) return;
        pendingReaderDestination = null;
        pendingEntrySurface = null;
        if (!message.ok) return resetReaderSwipe();
        if (message.destination !== "last_answer") {
          const pane = document.querySelector(".reader-scroll");
          const goingBack = pagePlace && pagePlace.page === shownPage()?.id;
          if (pane && message.destination !== "orientation" && !goingBack) pane.scrollTop = 0;
          revealOrientation();
        } else {
          const shell = document.querySelector(".app-shell");
          shell?.classList.remove("orientation-queue-visible");
          showCompactSurface("reader");
          syncReader();
          window.rillOpenAskRill(document.querySelector(".reader-agent-trigger"));
        }
      }
    );
    window.Shiny.addCustomMessageHandler(
      "rill-selection-accepted",
      function (message) {
        window.rillSelectionAccepted?.(message.request);
        pendingEntrySurface = null;
        pendingOrientationSelectionCardId = null;
        if (isPage(message.surface) && !pendingCompactQueue) {
          pendingReaderFocus = true;
          focusReader();
          recoverReaderFocus();
        } else if (
          compactReaderMode.matches &&
          !pendingCompactQueue &&
          document.getElementById("reader-document")
        ) {
          showCompactSurface("reader");
        }
        reportArticleTextReady();
      }
    );
    window.Shiny.addCustomMessageHandler("rill-story-deleted", leaveDeletedStory);
    // An open link can turn out to be a story the Library has.
    window.Shiny.addCustomMessageHandler("rill-open-story", function (message) {
      if (activeEntryId === message.instead_of) {
        window.rillSelectEntry(message.id, null);
      }
    });
    window.Shiny.addCustomMessageHandler(
      "rill-focus-data-destination",
      function (message) {
        focusDestinationSettings(message.purpose);
      }
    );
    orientationActionMessagesRegistered = true;
  }

  function registerChatSubmissionIds() {
    if (chatSubmissionRegistered || !window.jQuery || !window.Shiny) return;
    window.jQuery(document).on("shiny:inputchanged.rillChatSubmission", function (event) {
      if (
        event.name !== "reader_chat_user_input" ||
        !["", "shinychat.userInput"].includes(event.inputType)
      ) {
        return;
      }
      chatSubmissionIndex += 1;
      const sequence =
        event.value && event.value.seq != null
          ? event.value.seq
          : chatSubmissionIndex;
      window.Shiny.setInputValue(
        "reader_chat_submission_id",
        String(sequence),
        { priority: "event" }
      );
    });
    chatSubmissionRegistered = true;
  }

  function paneLayout(id) {
    return document.getElementById(id)?.parentElement;
  }

  function paneExpanded(id) {
    const layout = paneLayout(id);
    return Boolean(layout) && !layout.classList.contains("sidebar-collapsed");
  }

  // A collapsed pane isn't rendered, and some browsers forget how far its lists
  // were scrolled.
  const paneScroll = new Map();

  function setSidebarExpanded(id, expanded) {
    const layout = paneLayout(id);
    const toggle = layout && layout.querySelector(":scope > .collapse-toggle");
    if (!toggle || paneExpanded(id) === expanded) return;
    if (!expanded) {
      paneScroll.set(id, Array.from(document.querySelectorAll(
        `#${id} :is(.story-list, .feed-scroll, .shiny-chat-messages)`
      )).map(element => ({ element, top: element.scrollTop })));
    }
    toggle.click();
    syncPaneControls();
    whenPaneSettles(id, function () {
      if (!paneExpanded(id)) return;
      (paneScroll.get(id) || []).forEach(function ({ element, top }) {
        if (element.isConnected && element.scrollTop === 0) element.scrollTop = top;
      });
      paneScroll.delete(id);
    });
  }

  // bslib finishes a change when its toggle's animation ends. Finish it here
  // when the browser skipped the animation, as with reduced motion.
  function whenPaneSettles(id, then) {
    const layout = paneLayout(id);
    const deadline = performance.now() + 400;
    (function check() {
      if (layout.classList.contains("transitioning")) {
        if (performance.now() < deadline) {
          window.requestAnimationFrame(check);
          return;
        }
        layout.querySelector(":scope > .collapse-toggle .collapse-icon")
          ?.dispatchEvent(new Event("transitionend"));
      }
      then();
    })();
  }

  let savedPaneLayout = null;
  const paneIds = ["navigation_sidebar", "story_sidebar", "reader_agent_sidebar"];

  function focusPane(mode, trigger) {
    const app = document.getElementById("rill-app");
    if (mode === "restore") {
      if (!savedPaneLayout) return;
      const previous = savedPaneLayout;
      savedPaneLayout = null;
      delete app.dataset.paneFocus;
      previous.states.forEach(({ id, expanded }) => setSidebarExpanded(id, expanded));
      const before = document.activeElement;
      window.requestAnimationFrame(function () {
        // A skip link may already have moved focus into the restored layout.
        if (document.activeElement !== before && !focusWasLost()) return;
        if (document.contains(previous.trigger)) {
          previous.trigger.focus({ preventScroll: true });
        }
      });
    } else {
      savedPaneLayout ||= {
        trigger,
        states: paneIds.map(id => ({ id, expanded: paneExpanded(id) }))
      };
      app.dataset.paneFocus = mode;
      setSidebarExpanded("navigation_sidebar", false);
      setSidebarExpanded("story_sidebar", false);
      setSidebarExpanded("reader_agent_sidebar", mode === "ask");
    }
    // Focus mode alone can cover or uncover the article without changing
    // any sidebar classes for the observer to see.
    syncAskRillControls();
    syncPaneControls();
  }

  function syncPaneControls() {
    const app = document.getElementById("rill-app");
    if (!app) return;
    app.classList.toggle("library-hidden", !paneExpanded("navigation_sidebar"));
    app.classList.toggle("queue-hidden", !paneExpanded("story_sidebar"));
    document.querySelectorAll("[data-rill-pane-focus]").forEach(function (button) {
      const active = button.dataset.rillPaneFocus === app.dataset.paneFocus;
      const label = active ? "Restore layout" : button.dataset.label;
      button.setAttribute("aria-pressed", String(active));
      button.setAttribute("aria-label", label);
      button.title = label;
    });
  }

  document.addEventListener("click", function(event) {
    const button = event.target.closest("button[data-rill-pane-focus]");
    if (!button) return;
    const active = button.dataset.rillPaneFocus ===
      document.getElementById("rill-app").dataset.paneFocus;
    focusPane(active ? "restore" : button.dataset.rillPaneFocus, button);
  });

  window.rillToggleLibrary = function () {
    const expanded = !paneExpanded("navigation_sidebar");
    panesFoldedForAsk = panesFoldedForAsk.filter(id => id !== "navigation_sidebar");
    setSidebarExpanded("navigation_sidebar", expanded);
    whenPaneSettles("navigation_sidebar", function () {
      document.querySelector(expanded ? ".library-hide" : ".library-toggle")
        ?.focus({ preventScroll: true });
    });
  };

  // Between the breakpoints the Library slides over the queue, and leaves as
  // soon as the Reader chooses something.
  function closeLibraryDrawer() {
    if (!mediumReaderMode.matches || !paneExpanded("navigation_sidebar")) return false;
    setSidebarExpanded("navigation_sidebar", false);
    return true;
  }

  document.addEventListener("click", function (event) {
    if (event.isTrusted && !event.target.closest?.(
      ".nav-sidebar, .library-toggle, .modal, .dropdown-menu, .rill-skip-links"
    )) closeLibraryDrawer();
  });

  function showQueuePane() {
    if (savedPaneLayout) {
      focusPane("restore");
      if (paneExpanded("story_sidebar")) return;
    }
    // On a narrower screen the queue and Ask Rill can't both sit beside a story.
    if (paneExpanded("reader_agent_sidebar") && !wideReaderMode.matches) {
      window.rillCloseAskRill();
    }
    panesFoldedForAsk = panesFoldedForAsk.filter(id => id !== "story_sidebar");
    setSidebarExpanded("story_sidebar", true);
  }

  // Ask Rill sits beside the story and never covers it. When there isn't room
  // for both, the Library and then the queue step aside until it closes.
  const comfortableArticleWidth = 560;

  function foldPanesForAsk() {
    if (!desktopReaderMode.matches) return;
    const { sidebar, layout } = readerAgentElements();
    const wanted = Number.parseFloat(
      getComputedStyle(layout).getPropertyValue("--_sidebar-width")
    ) || sidebar.offsetWidth;
    let room = layout.getBoundingClientRect().width - wanted;
    const candidates = wideReaderMode.matches
      ? ["navigation_sidebar", "story_sidebar"]
      : ["story_sidebar"];
    candidates.forEach(function (id) {
      if (room >= comfortableArticleWidth || !paneExpanded(id)) return;
      room += document.getElementById(id).getBoundingClientRect().width;
      setSidebarExpanded(id, false);
      panesFoldedForAsk.push(id);
    });
  }

  function unfoldPanesForAsk() {
    panesFoldedForAsk.forEach(id => setSidebarExpanded(id, true));
    panesFoldedForAsk = [];
  }

  document.addEventListener("click", async function(event) {
    const button = event.target.closest("button[data-rill-copy-text]");
    if (!button) return;
    const details = button.closest("details");
    const original = details.querySelector("pre");
    const status = details.querySelector(".rill-copy-status");
    if (!original || !status) return;
    try {
      await navigator.clipboard.writeText(original.textContent);
      status.textContent = " Copied.";
    } catch (_error) {
      const range = document.createRange();
      range.selectNodeContents(original);
      const selection = window.getSelection();
      selection.removeAllRanges();
      selection.addRange(range);
      status.textContent = " Text selected. Use your browser's Copy command.";
    }
  });

  function readerAgentElements() {
    const sidebar = document.getElementById("reader_agent_sidebar");
    const layout = sidebar && sidebar.parentElement;
    const main = layout && layout.querySelector(":scope > .main");
    const toggle =
      layout && layout.querySelector(":scope > .collapse-toggle");
    return { sidebar, layout, main, toggle };
  }

  // The keyboard goes straight to the question. A button leaves the choice of
  // reading or asking, and a phone's keyboard, to the Reader.
  function focusAgentSidebar() {
    window.requestAnimationFrame(function () {
      const { sidebar } = readerAgentElements();
      const question = agentFocusesQuestion &&
        sidebar?.querySelector('[contenteditable="true"], textarea:not([disabled])');
      agentFocusesQuestion = false;
      if (question) {
        question.focus({ preventScroll: true });
        return;
      }
      const heading = sidebar && sidebar.querySelector("#reader-agent-title");
      if (!heading) return;
      heading.setAttribute("tabindex", "-1");
      heading.focus({ preventScroll: true });
    });
  }

  function restoreAgentFocus() {
    // What opened Ask Rill can be gone by now, or hidden like the buttons beside
    // a selected passage.
    const opener = agentReturnFocus;
    agentReturnFocus = null;
    function applyFocus(onlyIfDisplaced = false) {
      if (paneExpanded("reader_agent_sidebar")) return;
      const active = document.activeElement;
      // Show in story moves focus to the passage as the panel closes.
      if (active?.closest("#reader-document")) return;
      if (
        onlyIfDisplaced &&
        active &&
        active !== document.body &&
        active !== document.documentElement &&
        !active.matches(".article-header h1") &&
        !active.closest(".reader-agent-sidebar")
      ) {
        return;
      }
      // The toolbar can be redrawn while the panels settle.
      const target = opener?.isConnected && opener.getClientRects().length
        ? opener
        : document.querySelector(".reader-agent-trigger") ||
          document.querySelector(".article-header h1");
      if (!target) return;
      if (!target.matches("button, a, input, select, textarea, summary")) {
        target.setAttribute("tabindex", "-1");
      }
      target.focus({ preventScroll: true });
    }
    // The frame timestamp must not be passed as the displacement flag.
    window.requestAnimationFrame(() => applyFocus());
    window.setTimeout(function () {
      applyFocus(true);
    }, 200);
  }

  function syncAskRillControls() {
    const { layout, main } = readerAgentElements();
    if (!layout) {
      askRillReadingTelemetryPaused = false;
      syncReadingTelemetryPaused();
      return;
    }
    const expanded =
      Boolean(document.getElementById("reader-document")) &&
      !layout.classList.contains("sidebar-collapsed");
    document.querySelectorAll(".reader-agent-trigger").forEach(
      function (trigger) {
        trigger.setAttribute("aria-expanded", String(expanded));
      }
    );
    const coversMain = expanded &&
      (compactReaderMode.matches ||
        document.getElementById("rill-app").dataset.paneFocus === "ask");
    if (
      coversMain && main &&
      (main === document.activeElement || main.contains(document.activeElement))
    ) {
      agentFocusPending = true;
    }
    setSurfaceCovered(main, coversMain);
    if (expanded) document.getElementById("rill-app").removeAttribute("data-answer-ready");
    askRillReadingTelemetryPaused = coversMain;
    syncReadingTelemetryPaused();
    if (agentSidebarExpanded && !expanded) {
      if (agentReturnsFocus) restoreAgentFocus();
      agentReturnsFocus = true;
      if (!savedPaneLayout) unfoldPanesForAsk();
    }
    if (
      expanded &&
      agentFocusPending &&
      !layout.classList.contains("transitioning")
    ) {
      agentFocusPending = false;
      focusAgentSidebar();
    }
    if (!expanded) agentFocusPending = false;
    agentSidebarExpanded = expanded;
  }

  function registerPaneControls() {
    const layouts = paneIds.map(paneLayout).filter(Boolean);
    if (layouts.length !== paneIds.length) return;
    paneObserver?.disconnect();
    paneObserver = new MutationObserver(function () {
      syncAskRillControls();
      syncPaneControls();
    });
    layouts.forEach(function (layout) {
      paneObserver.observe(layout, {
        attributes: true,
        attributeFilter: ["class"]
      });
    });
    syncAskRillControls();
    syncPaneControls();
  }

  window.rillOpenAskRill = function (trigger, toQuestion = false) {
    agentFocusesQuestion = toQuestion;
    if (paneExpanded("reader_agent_sidebar")) {
      focusAgentSidebar();
      return;
    }
    agentReturnFocus = trigger || document.activeElement;
    agentReturnsFocus = true;
    agentFocusPending = true;
    if (!savedPaneLayout) foldPanesForAsk();
    setSidebarExpanded("reader_agent_sidebar", true);
  };

  window.rillCloseAskRill = function () {
    if (document.getElementById("rill-app").dataset.paneFocus === "ask") {
      focusPane("restore");
    }
    window.rillHidePastConversations();
    setSidebarExpanded("reader_agent_sidebar", false);
  };

  // Another story has a conversation of its own, so the panel closes. Focus goes
  // to that story, unless it was in the panel and nothing else would move it.
  function leaveAskRill(surface) {
    if (!paneExpanded("reader_agent_sidebar")) return;
    agentReturnsFocus = !isPage(surface) &&
      readerAgentElements().sidebar.contains(document.activeElement);
    window.rillCloseAskRill();
  }

  // Bring the article out from behind Ask Rill.
  window.rillShowArticle = function () {
    if (compactReaderMode.matches) window.rillCloseAskRill();
    else if (document.getElementById("rill-app").dataset.paneFocus === "ask") focusPane("restore");
  };

  window.rillToggleAskRill = function (trigger) {
    if (paneExpanded("reader_agent_sidebar")) window.rillCloseAskRill();
    else window.rillOpenAskRill(trigger);
  };

  function syncResponsiveSidebarState() {
    if (savedPaneLayout || !desktopReaderMode.matches) return;
    panesFoldedForAsk = [];
    setSidebarExpanded("navigation_sidebar", wideReaderMode.matches);
    syncOrientationRoom();
    setSidebarExpanded("story_sidebar", !queueFolded);
    if (paneExpanded("reader_agent_sidebar")) foldPanesForAsk();
  }

  function handleResponsiveLayoutChange() {
    if (!desktopReaderMode.matches && savedPaneLayout) focusPane("restore");
    window.setTimeout(syncResponsiveSidebarState, 0);
    syncReader();
    syncAskRillControls();
  }

  // A window can lose the room for Ask Rill without crossing a breakpoint.
  let windowWidth = window.innerWidth;
  window.addEventListener("resize", function () {
    const narrower = window.innerWidth < windowWidth;
    windowWidth = window.innerWidth;
    if (narrower && !savedPaneLayout && paneExpanded("reader_agent_sidebar")) {
      foldPanesForAsk();
    }
  });

  const observedSidebars = new WeakSet();
  const sidebarWidthObserver = new ResizeObserver(function (entries) {
    entries.forEach(function ({ target }) {
      const handle = target.parentElement.querySelector(":scope > .bslib-sidebar-resize-handle");
      if (handle) {
        const width = Math.round(target.getBoundingClientRect().width);
        handle.setAttribute("aria-valuemin", "0");
        handle.setAttribute("aria-valuemax", String(Math.round(target.parentElement.getBoundingClientRect().width)));
        handle.setAttribute("aria-valuenow", String(width));
        handle.setAttribute("aria-valuetext", `${width} pixels`);
      }
    });
  });

  function syncStoryNavigation() {
    document.querySelectorAll(".shiny-chat-messages").forEach(function (messages) {
      messages.tabIndex = 0;
      messages.setAttribute("role", "region");
      messages.setAttribute("aria-label", "Ask Rill conversation");
    });
    document.querySelectorAll("#reader-document pre").forEach(function (block) {
      block.tabIndex = 0;
    });
    if (atQueueEnd) describeQueueEnd();
    const { index, upcoming } = queuePosition();
    const last = lastInQueue({ index, upcoming });
    const previous = document.querySelector(".reader-previous");
    const next = document.querySelector(".reader-next");
    const stones = Array.from(document.querySelectorAll(".reader-path .path-stone"));
    if (stones.length) {
      if (previous) previous.disabled = currentStone(stones) <= 0;
      if (next) next.disabled = false;
      return;
    }
    if (previous) previous.disabled = index <= 0;
    if (next) next.disabled = index < 0 || (last && !compactReaderMode.matches);
    document.querySelectorAll(".next-story").forEach(function (button) {
      const more = !next || next.disabled ? null : upcoming
        ? upcoming.querySelector("h3")?.textContent
        : last ? "End of the queue" : "More stories in this queue";
      labelNextStory(button, "Next story", more);
    });
  }

  function labelNextStory(button, label, title) {
    const parts = [
      [button.querySelector("small"), label],
      [button.querySelector(".next-story-title"), title]
    ];
    if (button.hidden === Boolean(title)) button.hidden = !title;
    parts.forEach(function ([element, text]) {
      if (text && element.textContent !== text) element.textContent = text;
    });
  }

  function watchSidebars() {
    document.querySelectorAll(".bslib-sidebar-layout > .sidebar").forEach(function (sidebar) {
      if (observedSidebars.has(sidebar)) return;
      observedSidebars.add(sidebar);
      sidebarWidthObserver.observe(sidebar);
    });
  }

  function syncSelectizeControls() {
    document.querySelectorAll('.selectize-control input[role="combobox"][aria-owns]').forEach(function (input) {
      const listboxId = input.getAttribute("aria-owns");
      const listbox = document.getElementById(listboxId);
      if (listbox?.getAttribute("role") !== "listbox") return;
      if (input.getAttribute("aria-controls") !== listboxId) {
        input.setAttribute("aria-controls", listboxId);
      }
    });
  }

  function syncReaderSurfaces() {
    syncSelectizeControls();
    syncStoryNavigation();
    watchSidebars();
    syncReader();
    syncAskRillControls();
  }

  function handleLibraryChange(event) {
    if (event.target.matches('input[name="view"]')) showQueueForLibrary();
    if (event.target.matches('input[name="rill_theme_mode"]')) {
      applyThemeMode(event.target.value, { notify: true });
    }
  }

  function initializeResponsiveSidebarState() {
    if (!desktopReaderMode.matches) return;

    window.requestAnimationFrame(function () {
      syncResponsiveSidebarState();
    });
    window.setTimeout(function () {
      syncResponsiveSidebarState();
    }, 250);
  }

  function watchSidebarInitialization() {
    const shell = document.querySelector(".app-shell");
    if (!shell) return;
    new MutationObserver(function (_records, observer) {
      const initialized = [
        "navigation_sidebar",
        "story_sidebar",
        "reader_agent_sidebar"
      ].every(function (id) {
        const sidebar = document.getElementById(id);
        const layout = sidebar && sidebar.parentElement;
        return layout && !layout.hasAttribute("data-bslib-sidebar-init");
      });
      if (!initialized) return;
      observer.disconnect();
      syncResponsiveSidebarState();
    }).observe(shell, { attributes: true, subtree: true });
  }

  function handleSystemThemeChange() {
    if (document.documentElement.dataset.rillThemeMode === "system") {
      applyThemeMode("system", { persist: false });
    }
  }

  function listenForMediaQueryChange(mediaQuery, listener) {
    if (typeof mediaQuery.addEventListener === "function") {
      mediaQuery.addEventListener("change", listener);
    } else {
      mediaQuery.addListener(listener);
    }
  }

  listenForMediaQueryChange(systemDarkMode, handleSystemThemeChange);
  listenForMediaQueryChange(desktopReaderMode, handleResponsiveLayoutChange);
  listenForMediaQueryChange(mediumReaderMode, handleResponsiveLayoutChange);
  listenForMediaQueryChange(wideReaderMode, handleResponsiveLayoutChange);

  window.addEventListener("storage", function (event) {
    if (event.key === themeStorageKey) {
      applyThemeMode(event.newValue || "system", { persist: false });
    }
  });

  document.addEventListener("DOMContentLoaded", function () {
    syncThemeControl(document.documentElement.dataset.rillThemeMode || "system");
    initializeResponsiveSidebarState();
    watchSidebarInitialization();
    window.setTimeout(syncReader, 200);
    watchScroll();
    syncReader();
    registerDynamicIntegrations();
    registerSystemEvents();
    registerInputValidity();
    enhanceNativeFeedback();
    syncSelectizeControls();
    new MutationObserver(syncReaderSurfaces).observe(document.body, {
      attributes: true,
      attributeFilter: ["aria-owns"],
      childList: true,
      subtree: true
    });
    new MutationObserver(function (records) {
      records.forEach(function (record) {
        if (record.type === "attributes") {
          enhanceNativeFeedback(record.target);
        }
        record.addedNodes.forEach(function (node) {
          if (node instanceof Element) enhanceNativeFeedback(node);
        });
      });
    }).observe(document.body, {
      attributes: true,
      attributeFilter: ["class"],
      childList: true,
      subtree: true
    });
    window.setInterval(heartbeat, 15000);
  });
  document.addEventListener("hide.bs.modal", restoreDestinationModalFocus);
  document.addEventListener("hidden.bs.modal", restoreDestinationModalFocus);
  document.addEventListener("shiny:connected", function () {
    registerDynamicIntegrations();
    registerInputValidity();
  });

  window.addEventListener("offline", function () {
    if (connectionState === "disconnected") handleShinyDisconnected();
  });
  window.addEventListener("online", function () {
    if (connectionState !== "offline") return;
    connectionState = "disconnected";
    setSystemStatus(
      "reconnecting",
      "Back online",
      "Reconnecting to your Library\u2026",
      { action: true }
    );
  });
  window.addEventListener("focus", function () {
    syncReaderTimezone();
  });

  // Bootstrap claims Escape on every menu button at the document, even while
  // the menu is closed. Rill has to see the key first.
  window.addEventListener("keydown", handleAskRillEscape, true);
  document.addEventListener("keydown", handleShortcut);
  document.addEventListener("keydown", submitAddress);
  document.addEventListener("click", handleSkipLink);
  // `toggle` doesn't bubble. The server reads the open Groups when it
  // re-renders the Library, so expanded Groups survive count updates.
  document.addEventListener("toggle", function (event) {
    if (!event.target.matches?.("details[data-group-key]")) return;
    const open = matchingNodes(document, "details[data-group-key][open]").map(
      node => node.dataset.groupKey
    );
    window.Shiny?.setInputValue?.("open_feed_groups", open);
  }, true);
  document.addEventListener("change", handleLibraryChange);
  document.addEventListener("input", function (event) {
    if (
      event.target instanceof Element &&
      event.target.matches('[aria-invalid="true"]')
    ) {
      setInputValidity({ id: event.target.id, invalid: false });
    }
  });
  document.addEventListener("focusin", function (event) {
    const inStream = event.target.closest?.("#stream_after");
    streamFocus = inStream ? {
      card: event.target.closest(".orientation-step")?.dataset.cardId,
      control: event.target.classList[0]
    } : null;
  });
  document.addEventListener("pointerdown", function (event) {
    if (!event.target.closest?.("#stream_after")) streamFocus = null;
  });
  document.addEventListener("visibilitychange", function () {
    reportAppOpen();
    if (document.visibilityState === "visible") syncReaderTimezone();
    reportShownIssue();
    if (
      document.visibilityState === "hidden" &&
      activeEntryId &&
      !readingTelemetryPaused
    ) {
      pauseReadingTelemetryClock();
      send("page_hidden", {
        dwell_seconds: readingDwellSeconds()
      });
    } else if (
      document.visibilityState === "visible" &&
      activeEntryId &&
      !readingTelemetryPaused
    ) {
      resumeReadingTelemetryClock();
    }
  });
})();
