// Hover previews and in-page reading modals for links inside stories.
// Plain clicks on external links open a calm modal over the story; modifier
// clicks and middle clicks keep the browser's own new-tab behavior.
(function () {
  const hoverMedia = () => window.matchMedia("(hover: hover)");
  const reducedMotion = () =>
    window.matchMedia("(prefers-reduced-motion: reduce)").matches;

  const cardCache = new Map();
  const modalCache = new Map();
  const waiting = new Map();

  let hoverTimer = null;
  let hideTimer = null;
  let activeHover = null;
  let activeModal = null;
  let modalReturnFocus = null;
  let suppressedTitleLink = null;
  let copyTimer = null;
  let requestSequence = 0;

  const cardEl = () => document.getElementById("rill-link-preview-card");
  const dialogEl = () => document.getElementById("rill-link-preview-dialog");

  function nextRequestId() {
    requestSequence += 1;
    return `lp-${Date.now().toString(36)}-${requestSequence}`;
  }

  function stripFragment(url) {
    return String(url || "").replace(/#.*$/, "");
  }

  function extractFragment(url) {
    const hash = String(url || "").indexOf("#");
    if (hash < 0) return null;
    const raw = String(url).slice(hash + 1);
    if (!raw) return null;
    try {
      return decodeURIComponent(raw);
    } catch (_error) {
      return raw;
    }
  }

  function hostOf(url) {
    try {
      return new URL(url).hostname.replace(/^www\./i, "") || "Link";
    } catch (_error) {
      return "Link";
    }
  }

  function fallbackInitials(label) {
    const words = String(label || "")
      .replace(/^the\s+/i, "")
      .split(/[\s._-]+/)
      .filter(Boolean);
    if (words.length >= 2) {
      return (words[0][0] + words[1][0]).toUpperCase();
    }
    return String(label || "LK").slice(0, 2).toUpperCase();
  }

  function fallbackHue(label) {
    let hash = 0;
    const text = String(label || "");
    for (let i = 0; i < text.length; i += 1) {
      hash = (hash * 31 + text.charCodeAt(i)) >>> 0;
    }
    return hash % 360;
  }

  function cacheKey(target) {
    return [
      target.source || target.kind,
      target.documentId || "",
      target.entryId || "",
      stripFragment(target.href)
    ].join("|");
  }

  function cacheSet(map, key, value, limit) {
    map.delete(key);
    map.set(key, value);
    while (map.size > limit) {
      const oldest = map.keys().next().value;
      map.delete(oldest);
    }
  }

  function hasBlockingOverlay() {
    return Boolean(document.querySelector(".modal.show, dialog[open]"));
  }

  function hasActiveSelection() {
    const selection = window.getSelection?.();
    return Boolean(selection && !selection.isCollapsed && selection.toString().trim());
  }

  function previewTarget(node) {
    if (!node || typeof node.closest !== "function") return null;
    const link = node.closest("a[href]");
    if (!link) return null;

    const article = link.closest("#reader-document");
    if (article) {
      if (link.closest(".article-footer, .story-note, .my-highlight")) return null;
      const href = link.getAttribute("href") || "";
      if (href.startsWith("#") && href.length > 1) {
        return {
          kind: "anchor",
          source: "anchor",
          link,
          href,
          documentId: article.dataset.documentId || null
        };
      }
      if (/^https?:\/\//i.test(href)) {
        return {
          kind: "external",
          source: "article",
          link,
          href,
          documentId: article.dataset.documentId || null,
          entryId: article.dataset.entryId || null
        };
      }
      return null;
    }

    const newsletter = link.closest("#rill-newsletter");
    if (newsletter && link.dataset.entryId) {
      const href = link.getAttribute("href") || "";
      return {
        kind: "newsletter",
        source: "newsletter",
        link,
        href,
        entryId: link.dataset.entryId,
        documentId: link.dataset.documentId || null
      };
    }

    return null;
  }

  // Server transport ----------------------------------------------------------

  function sendCancel(mode) {
    if (!window.Shiny || typeof window.Shiny.setInputValue !== "function") return;
    window.Shiny.setInputValue(
      "link_preview_cancel",
      { mode, nonce: Math.random() },
      { priority: "event" }
    );
  }

  // Sends one request about a link. `failure` gives the answer when the server
  // doesn't.
  function ask(input, target, mode, timeoutMs, failure) {
    return new Promise(resolve => {
      if (
        !window.Shiny ||
        typeof window.Shiny.setInputValue !== "function" ||
        window.rillUiAudit?.().connectionState === "disconnected" ||
        window.rillUiAudit?.().connectionState === "offline"
      ) {
        resolve(failure("disconnected"));
        return;
      }

      const requestId = nextRequestId();
      const settle = payload => {
        window.clearTimeout(timer);
        waiting.delete(requestId);
        resolve(payload);
      };
      const timer = window.setTimeout(() => settle(failure("timeout")), timeoutMs);

      waiting.set(requestId, settle);
      window.Shiny.setInputValue(
        input,
        {
          request_id: requestId,
          mode,
          source: target.source,
          url: target.href,
          document_id: target.documentId,
          entry_id: target.entryId,
          nonce: Math.random()
        },
        { priority: "event" }
      );
    });
  }

  function requestPreview(target, mode) {
    const host = hostOf(target.href);
    return ask(
      "link_preview_request",
      target,
      mode,
      mode === "card" ? 8000 : 20000,
      reason => ({
        ok: false,
        mode,
        url: target.href,
        original_url: target.href,
        host,
        site: host,
        initials: fallbackInitials(host),
        hue: fallbackHue(host),
        title: target.link?.textContent?.trim() || host,
        kind: "page",
        can_peek: false,
        note: reason === "disconnected"
          ? "Preview isn't available while disconnected."
          : "This page took too long to answer."
      })
    );
  }

  function handleServerResult(payload) {
    if (!payload || !payload.request_id) return;
    const settle = waiting.get(payload.request_id);
    if (settle) settle(payload);
  }

  // Footnote & internal anchor previews --------------------------------------

  function extractAnchorPreview(target) {
    const id = extractFragment(target.href);
    if (!id) return null;
    const article = document.getElementById("reader-document");
    const destination = document.getElementById(id);
    if (!article || !destination || !article.contains(destination)) return null;

    const isFootnote = Boolean(
      target.link.hasAttribute("data-footnote-ref") ||
        destination.closest(".footnotes") ||
        /^user-content-fn/i.test(id)
    );

    if (isFootnote) {
      const clone = destination.cloneNode(true);
      clone
        .querySelectorAll(".footnote-backref, [data-footnote-backref]")
        .forEach(node => node.remove());
      clone.querySelectorAll("[id]").forEach(node => node.removeAttribute("id"));
      const text = clone.textContent.trim();
      if (!text) return null;
      const num = target.link.textContent.trim().replace(/[^0-9a-zA-Z*†‡]/g, "");
      return {
        ok: true,
        kind: "anchor",
        isFootnote: true,
        destination,
        site: num ? `Footnote ${num}` : "Footnote",
        initials: num ? num.slice(0, 2) : "FN",
        hue: 178,
        footnoteNodes: Array.from(clone.childNodes),
        jumpLabel: "Jump to footnote"
      };
    }

    const heading = destination.matches("h1, h2, h3, h4, h5, h6")
      ? destination
      : destination.querySelector("h1, h2, h3, h4, h5, h6");
    const title = (heading || destination).textContent.trim();
    if (!title) return null;
    let snippet = "";
    if (heading) {
      for (
        let next = heading.nextElementSibling;
        next && !next.matches("h1, h2, h3, h4, h5, h6");
        next = next.nextElementSibling
      ) {
        const text = next.textContent.trim();
        if (text.length >= 20) {
          snippet = text.length > 220 ? `${text.slice(0, 217)}…` : text;
          break;
        }
      }
    }
    return {
      ok: true,
      kind: "anchor",
      isFootnote: false,
      destination,
      site: "In this story",
      initials: "§",
      hue: 178,
      title: title.length > 140 ? `${title.slice(0, 137)}…` : title,
      description: snippet || null,
      jumpLabel: "Jump to section"
    };
  }

  // Hover card rendering & positioning ----------------------------------------

  function setSourceMark(container, initials, hue) {
    const mark = container.querySelector(".source-mark");
    if (!mark) return;
    mark.textContent = initials || "LK";
    mark.style.setProperty("--source-hue", String(Number.isFinite(hue) ? hue : 178));
  }

  function badgeLabel(payload) {
    if (payload.in_library) return "In your Library";
    if (payload.kind === "video") return "Video";
    if (payload.kind === "image") return "Image";
    if (payload.kind === "file") return "File";
    return null;
  }

  function formatMeta(payload) {
    const parts = [];
    if (payload.author) parts.push(payload.author);
    if (payload.published) parts.push(payload.published);
    if (payload.reading_minutes) parts.push(`${payload.reading_minutes} min read`);
    if (!parts.length && payload.path_hint) parts.push(payload.path_hint);
    return parts.join(" \u00b7 ");
  }

  function linkLineRect(link, pointerY = null) {
    const rects = Array.from(link.getClientRects?.() || []).filter(
      rect => rect.width > 0 && rect.height > 0
    );
    if (!rects.length) return link.getBoundingClientRect();
    if (rects.length === 1 || pointerY === null) return rects[0];
    return rects.reduce((best, rect) => {
      const dist = Math.abs((rect.top + rect.bottom) / 2 - pointerY);
      const bestDist = Math.abs((best.top + best.bottom) / 2 - pointerY);
      return dist < bestDist ? rect : best;
    }, rects[0]);
  }

  function positionCard(link, pointerY = null) {
    const card = cardEl();
    if (!card || card.hidden || !link?.isConnected) return;
    const lineRect = linkLineRect(link, pointerY);
    const fullRect = link.getBoundingClientRect();
    const margin = 12;
    const gap = 10;
    const vw = window.innerWidth;
    const vh = window.innerHeight;
    const width = card.offsetWidth || 340;
    const height = card.offsetHeight || 160;

    // Clear the full link vertically so a wrapped link is never covered by its
    // own card, while aligning horizontally to the hovered line.
    const spaceBelow = vh - fullRect.bottom - margin;
    const spaceAbove = fullRect.top - margin;
    const placeAbove = spaceBelow < height + gap && spaceAbove > spaceBelow;
    const rawTop = placeAbove ? fullRect.top - height - gap : fullRect.bottom + gap;
    const top = Math.max(margin, Math.min(vh - height - margin, rawTop));

    const idealLeft = lineRect.left + Math.min(lineRect.width / 2, 80) - width / 4;
    const left = Math.max(margin, Math.min(vw - width - margin, idealLeft));

    card.style.top = `${Math.round(top)}px`;
    card.style.left = `${Math.round(left)}px`;
    card.dataset.placement = placeAbove ? "above" : "below";
  }

  function populateCardLoading(target) {
    const card = cardEl();
    if (!card) return;
    const host = hostOf(target.href);
    const site = target.kind === "newsletter" ? "Library" : host;
    setSourceMark(card, fallbackInitials(site), fallbackHue(site));
    card.querySelector(".link-preview-site").textContent = site;

    const badge = card.querySelector(".link-preview-badge");
    if (target.kind === "newsletter") {
      badge.textContent = "In your Library";
      badge.hidden = false;
    } else {
      badge.hidden = true;
    }

    card.querySelector(".link-preview-card-loading").hidden = false;
    card.querySelector(".link-preview-card-content").hidden = true;
    card.querySelector(".link-preview-card-actions").hidden = true;
    card.classList.add("is-loading");
  }

  function populateCardAnchor(preview) {
    const card = cardEl();
    if (!card) return;
    card.classList.remove("is-loading");
    setSourceMark(card, preview.initials, preview.hue);
    card.querySelector(".link-preview-site").textContent = preview.site;
    card.querySelector(".link-preview-badge").hidden = true;
    card.querySelector(".link-preview-card-loading").hidden = true;
    card.querySelector(".link-preview-card-content").hidden = false;

    const titleBtn = card.querySelector(".link-preview-card-title");
    const excerpt = card.querySelector(".link-preview-card-excerpt");
    const footnote = card.querySelector(".link-preview-card-footnote");
    const meta = card.querySelector(".link-preview-card-meta");

    footnote.innerHTML = "";
    if (preview.isFootnote) {
      titleBtn.hidden = true;
      excerpt.hidden = true;
      preview.footnoteNodes.forEach(node => footnote.append(node.cloneNode(true)));
      footnote.hidden = false;
    } else {
      titleBtn.textContent = preview.title;
      titleBtn.dataset.linkPreviewAction = "jump-anchor";
      titleBtn.hidden = false;
      footnote.hidden = true;
      excerpt.textContent = preview.description || "";
      excerpt.hidden = !preview.description;
    }
    meta.hidden = true;

    const actions = card.querySelector(".link-preview-card-actions");
    actions.hidden = false;
    actions.querySelector('[data-link-preview-action="open-modal"]').hidden = true;
    actions.querySelector('[data-link-preview-action="open-in-rill"]').hidden = true;
    actions.querySelector('[data-link-preview-action="open-original"]').hidden = true;
    const jump = actions.querySelector('[data-link-preview-action="jump-anchor"]');
    jump.hidden = false;
    jump.querySelector("span").textContent = preview.jumpLabel;
  }

  function populateCardPayload(target, payload) {
    const card = cardEl();
    if (!card) return;
    card.classList.remove("is-loading");
    setSourceMark(card, payload.initials, payload.hue);
    card.querySelector(".link-preview-site").textContent = payload.site || payload.host;

    const badge = card.querySelector(".link-preview-badge");
    const label = badgeLabel(payload);
    badge.textContent = label || "";
    badge.hidden = !label;

    card.querySelector(".link-preview-card-loading").hidden = true;
    card.querySelector(".link-preview-card-content").hidden = false;

    const titleBtn = card.querySelector(".link-preview-card-title");
    const excerpt = card.querySelector(".link-preview-card-excerpt");
    const footnote = card.querySelector(".link-preview-card-footnote");
    const meta = card.querySelector(".link-preview-card-meta");

    footnote.hidden = true;
    footnote.innerHTML = "";

    const canPeek = payload.can_peek !== false;
    titleBtn.textContent = payload.title || payload.host || target.href;
    titleBtn.dataset.linkPreviewAction = canPeek ? "open-modal" : "open-original";
    titleBtn.hidden = false;

    const bodyText = payload.description || payload.note || "";
    excerpt.textContent = bodyText;
    excerpt.hidden = !bodyText;
    excerpt.classList.toggle("is-note", !payload.description && Boolean(payload.note));

    const metaText = formatMeta(payload);
    meta.textContent = metaText;
    meta.hidden = !metaText;

    const actions = card.querySelector(".link-preview-card-actions");
    actions.hidden = false;
    actions.querySelector('[data-link-preview-action="jump-anchor"]').hidden = true;

    const readBtn = actions.querySelector('[data-link-preview-action="open-modal"]');
    readBtn.hidden = !canPeek;
    readBtn.querySelector("span").textContent = payload.in_library ? "Peek here" : "Read here";

    const rillBtn = actions.querySelector('[data-link-preview-action="open-in-rill"]');
    const isSameOpenStory =
      payload.entry_id &&
      document.getElementById("reader-document")?.dataset.entryId === payload.entry_id;
    rillBtn.hidden = !(payload.in_library && payload.entry_id && !isSameOpenStory);

    const extLink = actions.querySelector('[data-link-preview-action="open-original"]');
    extLink.href = payload.url || target.href;
    extLink.hidden = !/^https?:\/\//i.test(extLink.href);
  }

  function restoreSuppressedTitle() {
    if (!suppressedTitleLink) return;
    const { link, title } = suppressedTitleLink;
    suppressedTitleLink = null;
    if (link?.isConnected && title !== null) {
      link.setAttribute("title", title);
    }
  }

  function suppressNativeTitle(link) {
    restoreSuppressedTitle();
    if (!link?.hasAttribute?.("title")) return;
    const title = link.getAttribute("title");
    suppressedTitleLink = { link, title };
    link.removeAttribute("title");
  }

  function hideCard(cancelRemote = false) {
    window.clearTimeout(hoverTimer);
    window.clearTimeout(hideTimer);
    hoverTimer = null;
    hideTimer = null;
    restoreSuppressedTitle();
    const card = cardEl();
    const wasVisible = Boolean(card && !card.hidden);
    if (card) {
      card.hidden = true;
      card.classList.remove("is-loading");
    }
    if (cancelRemote && activeHover?.pending) {
      sendCancel("card");
    }
    activeHover = null;
    return wasVisible;
  }

  function scheduleHideCard() {
    window.clearTimeout(hoverTimer);
    hoverTimer = null;
    window.clearTimeout(hideTimer);
    hideTimer = window.setTimeout(() => {
      hideCard(true);
    }, 220);
  }

  async function showCard(target, pointerY = null) {
    if (hasBlockingOverlay() || hasActiveSelection() || !target.link?.isConnected) return;
    const card = cardEl();
    if (!card) return;

    if (target.kind === "anchor") {
      const anchor = extractAnchorPreview(target);
      if (!anchor) return;
      suppressNativeTitle(target.link);
      activeHover = { target, payload: anchor, pending: false };
      populateCardAnchor(anchor);
      card.hidden = false;
      positionCard(target.link, pointerY);
      return;
    }

    suppressNativeTitle(target.link);
    const key = cacheKey(target);
    const cached = cardCache.get(key) || modalCache.get(key);
    if (cached) {
      activeHover = { target, payload: cached, pending: false };
      populateCardPayload(target, cached);
      card.hidden = false;
      positionCard(target.link, pointerY);
      return;
    }

    const session = { target, payload: null, pending: true };
    activeHover = session;
    populateCardLoading(target);
    card.hidden = false;
    positionCard(target.link, pointerY);

    const payload = await requestPreview(target, "card");
    if (activeHover !== session || !target.link?.isConnected) return;
    session.pending = false;
    if (payload.unauthorized) {
      hideCard(false);
      return;
    }
    session.payload = payload;
    if (payload.ok) cacheSet(cardCache, key, payload, 40);
    populateCardPayload(target, payload);
    positionCard(target.link, pointerY);
  }

  // Modal reading sheet -------------------------------------------------------

  function populateModalChrome(target, payload) {
    const dialog = dialogEl();
    if (!dialog) return;

    const host = payload?.host || hostOf(target.href);
    const site = payload?.site || host;
    const initials = payload?.initials || fallbackInitials(site);
    const hue = Number.isFinite(payload?.hue) ? payload.hue : fallbackHue(site);

    setSourceMark(dialog.querySelector(".link-preview-dialog-header"), initials, hue);
    dialog.querySelector(".link-preview-dialog-site").textContent = site;

    const badge = dialog.querySelector(".link-preview-badge");
    const label = payload ? badgeLabel(payload) : null;
    badge.textContent = label || "";
    badge.hidden = !label;

    const isSameOpenStory =
      payload?.entry_id &&
      document.getElementById("reader-document")?.dataset.entryId === payload.entry_id;
    dialog.querySelector(".link-preview-open-rill").hidden = !(
      payload?.in_library &&
      payload?.entry_id &&
      !isSameOpenStory
    );
    drawAddButton(dialog, payload);

    const destinationUrl = payload?.url || target.href;
    const ext = dialog.querySelector(".link-preview-external");
    ext.href = destinationUrl;
    ext.hidden = !/^https?:\/\//i.test(destinationUrl);

    const titleText =
      payload?.title || target.link?.textContent?.trim() || host;
    dialog.querySelector(".link-preview-dialog-title").textContent = titleText;

    const byline = dialog.querySelector(".link-preview-dialog-byline");
    byline.innerHTML = "";
    const metaParts = [];
    if (payload?.author) metaParts.push(payload.author);
    if (payload?.published) metaParts.push(payload.published);
    if (payload?.reading_minutes) {
      metaParts.push(`${payload.reading_minutes} min read`);
    }
    if (metaParts.length) {
      metaParts.forEach(part => {
        const span = document.createElement("span");
        span.textContent = part;
        byline.append(span);
      });
      byline.hidden = false;
    } else {
      byline.hidden = true;
    }

    dialog.querySelector(".link-preview-provenance").textContent =
      payload?.provenance || `Preview from ${host} \u00b7 Not saved to your Library`;
    dialog.querySelector(".link-preview-copy-status").textContent = "";
  }

  function drawAddButton(dialog, payload, adding = false) {
    const add = dialog.querySelector(".link-preview-add");
    add.hidden = !payload?.can_add || Boolean(payload.in_library);
    // Not `disabled`, which would drop the keyboard's place.
    add.setAttribute("aria-disabled", String(adding));
    add.querySelector(".link-preview-add-label").textContent = adding ? "Adding…" : "Add";
    add.querySelector(".link-preview-add-where").hidden = adding;
  }

  function scrollModalToFragment(dialog, fragment) {
    const scroll = dialog.querySelector(".link-preview-dialog-scroll");
    if (!scroll) return;
    if (fragment) {
      const target =
        dialog.querySelector(`#${CSS.escape(`preview-content-${fragment}`)}`) ||
        dialog.querySelector(`#${CSS.escape(fragment)}`);
      if (target) {
        target.scrollIntoView({
          block: "start",
          behavior: reducedMotion() ? "auto" : "smooth"
        });
        return;
      }
    }
    scroll.scrollTop = 0;
  }

  function renderModalResult(target, payload) {
    const dialog = dialogEl();
    if (!dialog) return;

    populateModalChrome(target, payload);
    const loading = dialog.querySelector(".link-preview-dialog-loading");
    const excerpt = dialog.querySelector(".link-preview-dialog-excerpt");
    const body = dialog.querySelector(".link-preview-dialog-body");
    const fallback = dialog.querySelector(".link-preview-dialog-fallback");

    loading.hidden = true;

    if (payload.html) {
      excerpt.hidden = true;
      fallback.hidden = true;
      body.innerHTML = payload.html;
      body.querySelectorAll("pre").forEach(pre => {
        pre.tabIndex = 0;
      });
      body.hidden = false;
      scrollModalToFragment(dialog, payload.fragment || extractFragment(target.href));
      return;
    }

    body.hidden = true;
    body.innerHTML = "";
    if (payload.description) {
      excerpt.textContent = payload.description;
      excerpt.hidden = false;
    } else {
      excerpt.hidden = true;
    }
    fallback.querySelector(".link-preview-fallback-note").textContent =
      payload.note || "Rill couldn't show a reading view for this page.";
    const openLink = fallback.querySelector(".link-preview-fallback-open");
    openLink.href = payload.url || target.href;
    fallback.hidden = false;
  }

  function closeModal() {
    const dialog = dialogEl();
    if (!dialog || !dialog.open) return false;
    if (activeModal?.pending) sendCancel("modal");
    dialog.close();
    return true;
  }

  function cleanupAfterModalClose() {
    const dialog = dialogEl();
    if (dialog) {
      // Drop any embedded player so audio/video stops immediately on close.
      const body = dialog.querySelector(".link-preview-dialog-body");
      if (body) {
        body.innerHTML = "";
        body.hidden = true;
      }
    }
    activeModal = null;
    window.rillSetLinkPreviewReadingPaused?.(false);
    window.clearTimeout(copyTimer);
    const opener = modalReturnFocus;
    modalReturnFocus = null;
    window.requestAnimationFrame(() => {
      if (opener?.isConnected && opener.getClientRects().length) {
        opener.focus({ preventScroll: true });
      } else {
        document.querySelector(".reader-scroll")?.focus({ preventScroll: true });
      }
    });
  }

  async function openModal(target, returnFocusTo = null) {
    const dialog = dialogEl();
    if (!dialog) return;

    hideCard(true);
    modalReturnFocus = returnFocusTo || target.link || document.activeElement;

    const key = cacheKey(target);
    const cachedModal = modalCache.get(key);
    const cachedCard = cardCache.get(key);
    const session = {
      target,
      payload: cachedModal || cachedCard || null,
      pending: !cachedModal
    };
    activeModal = session;

    const loading = dialog.querySelector(".link-preview-dialog-loading");
    const excerpt = dialog.querySelector(".link-preview-dialog-excerpt");
    const body = dialog.querySelector(".link-preview-dialog-body");
    const fallback = dialog.querySelector(".link-preview-dialog-fallback");

    if (cachedModal) {
      if (!dialog.open) dialog.showModal();
      window.rillSetLinkPreviewReadingPaused?.(true);
      renderModalResult(target, {
        ...cachedModal,
        original_url: target.href,
        fragment: extractFragment(target.href)
      });
      dialog
        .querySelector(".link-preview-dialog-scroll")
        ?.focus({ preventScroll: true });
      return;
    }

    populateModalChrome(target, cachedCard);
    body.hidden = true;
    body.innerHTML = "";
    fallback.hidden = true;
    if (cachedCard?.description) {
      excerpt.textContent = cachedCard.description;
      excerpt.hidden = false;
    } else {
      excerpt.hidden = true;
    }
    loading.hidden = false;
    dialog.querySelector(".link-preview-dialog-scroll").scrollTop = 0;

    if (!dialog.open) dialog.showModal();
    window.rillSetLinkPreviewReadingPaused?.(true);
    dialog
      .querySelector(".link-preview-dialog-scroll")
      ?.focus({ preventScroll: true });

    const payload = await requestPreview(target, "modal");
    if (activeModal !== session || !dialog.open) return;
    session.pending = false;
    if (payload.unauthorized) {
      closeModal();
      return;
    }
    session.payload = payload;
    if (payload.ok && payload.html) {
      cacheSet(modalCache, key, payload, 12);
    }
    if (payload.ok && !cardCache.has(key)) {
      cacheSet(cardCache, key, { ...payload, mode: "card", html: null, can_add: false }, 40);
    }
    renderModalResult(target, payload);
  }

  // Actions -------------------------------------------------------------------

  function openInRill(payload, source = null) {
    if (!payload?.entry_id || typeof window.rillSelectEntry !== "function") return;
    const entryId = payload.entry_id;
    const documentId = payload.document_id || null;
    const surface = source === "newsletter" ? "newsletter" : "story_list";
    hideCard(false);
    modalReturnFocus = null;
    if (dialogEl()?.open) dialogEl().close();
    window.rillSelectEntry(
      entryId,
      null,
      surface,
      documentId ? { document_id: documentId } : null
    );
  }

  function jumpToAnchor(destination) {
    hideCard(false);
    if (!destination?.isConnected) return;
    destination.scrollIntoView({
      block: "center",
      behavior: reducedMotion() ? "auto" : "smooth"
    });
    if (!destination.matches("a, button")) destination.setAttribute("tabindex", "-1");
    destination.focus({ preventScroll: true });
  }

  async function copyModalLink() {
    const dialog = dialogEl();
    const status = dialog?.querySelector(".link-preview-copy-status");
    const url = activeModal?.payload?.url || activeModal?.target?.href;
    if (!url || !status) return;
    window.clearTimeout(copyTimer);
    try {
      await navigator.clipboard.writeText(url);
      status.textContent = "Link copied.";
    } catch (_error) {
      status.textContent = "Your browser blocked copying.";
    }
    copyTimer = window.setTimeout(() => {
      if (status) status.textContent = "";
    }, 2400);
  }

  // Every link to this page says that it's in the Library now.
  function markInLibrary(payload, { entry_id, document_id, provenance }) {
    const { url } = payload;
    [payload, ...cardCache.values(), ...modalCache.values()]
      .filter(one => one.url === url)
      .forEach(one => {
        Object.assign(one, { in_library: true, entry_id, document_id, provenance });
      });
  }

  // The page stays open where the Reader is in it.
  async function addToLibrary() {
    const session = activeModal;
    const dialog = dialogEl();
    if (!dialog || !session?.payload?.can_add || session.adding) return;
    const { target, payload } = session;
    const status = dialog.querySelector(".link-preview-copy-status");
    window.clearTimeout(copyTimer);
    session.adding = true;
    status.textContent = "";
    drawAddButton(dialog, payload, true);

    const result = await ask("link_preview_add", target, "modal", 15000, () => ({ ok: false }));
    session.adding = false;
    const added = Boolean(result.ok && result.in_library);
    if (added) markInLibrary(payload, result);
    else if (result.expired) modalCache.delete(cacheKey(target));
    if (activeModal !== session || !dialog.open) return;

    window.clearTimeout(copyTimer);
    if (!added) {
      drawAddButton(dialog, payload);
      status.textContent = result.message || "Rill couldn't add this page. Try again.";
      return;
    }
    const focused = document.activeElement === dialog.querySelector(".link-preview-add");
    populateModalChrome(target, payload);
    status.textContent = "Added to your Library.";
    if (focused) {
      dialog.querySelector(".link-preview-open-rill").focus({ preventScroll: true });
    }
  }

  // Event wiring --------------------------------------------------------------

  function handlePointerOver(event) {
    if (!hoverMedia().matches || event.pointerType === "touch") return;
    if (cardEl()?.contains(event.target)) {
      window.clearTimeout(hideTimer);
      hideTimer = null;
      return;
    }
    const target = previewTarget(event.target);
    if (!target) return;
    if (activeHover?.target?.link === target.link) {
      window.clearTimeout(hideTimer);
      hideTimer = null;
      return;
    }
    window.clearTimeout(hoverTimer);
    window.clearTimeout(hideTimer);
    const delay =
      target.kind === "anchor" ? 180 : target.kind === "newsletter" ? 260 : 300;
    const pointerY = event.clientY;
    hoverTimer = window.setTimeout(() => {
      hoverTimer = null;
      showCard(target, pointerY);
    }, delay);
  }

  function handlePointerOut(event) {
    if (!hoverMedia().matches || event.pointerType === "touch") return;
    const next = event.relatedTarget;
    const card = cardEl();
    const leaving = previewTarget(event.target);
    if (next instanceof Node) {
      if (card?.contains(next)) return;
      if (leaving && leaving.link.contains(next)) return;
      if (activeHover?.target?.link?.contains(next)) return;
      const entering = previewTarget(next);
      if (entering && entering.link === activeHover?.target?.link) return;
    }
    if (leaving || (card && card.contains(event.target))) {
      scheduleHideCard();
    }
  }

  function handleDocumentClick(event) {
    // Action buttons inside the hover card or modal.
    const actionEl = event.target.closest?.("[data-link-preview-action]");
    if (actionEl) {
      const action = actionEl.dataset.linkPreviewAction;
      if (action === "open-modal") {
        event.preventDefault();
        if (activeHover?.target) {
          openModal(activeHover.target, activeHover.target.link);
        }
        return;
      }
      if (action === "open-in-rill") {
        event.preventDefault();
        const payload = activeModal?.payload || activeHover?.payload;
        const source = activeModal?.target?.source || activeHover?.target?.source;
        openInRill(payload, source);
        return;
      }
      if (action === "jump-anchor") {
        event.preventDefault();
        if (activeHover?.payload?.destination) {
          jumpToAnchor(activeHover.payload.destination);
        }
        return;
      }
      if (action === "add-to-library") {
        event.preventDefault();
        addToLibrary();
        return;
      }
      if (action === "copy-link") {
        event.preventDefault();
        copyModalLink();
        return;
      }
      if (action === "close-modal") {
        event.preventDefault();
        closeModal();
        return;
      }
      if (action === "open-original") {
        if (actionEl.tagName === "BUTTON") {
          event.preventDefault();
          const link = cardEl()?.querySelector(".link-preview-btn-link");
          if (link && !link.hidden) link.click();
        }
        hideCard(false);
        return;
      }
    }

    // Internal fragment links inside the preview modal stay inside the modal.
    const modalAnchor = event.target.closest?.(
      '#rill-link-preview-dialog .link-preview-dialog-body a[href^="#"]'
    );
    if (modalAnchor) {
      event.preventDefault();
      const fragment = extractFragment(modalAnchor.getAttribute("href"));
      scrollModalToFragment(dialogEl(), fragment);
      return;
    }

    // Backdrop click on the modal dialog closes it.
    const dialog = dialogEl();
    if (dialog && event.target === dialog && dialog.open) {
      closeModal();
      return;
    }

    // Clicking outside the hover card dismisses it.
    if (cardEl() && !cardEl().hidden && !cardEl().contains(event.target)) {
      const clickedTarget = previewTarget(event.target);
      if (!clickedTarget || clickedTarget.link !== activeHover?.target?.link) {
        hideCard(true);
      }
    }

    // Plain click on an external link inside an article opens the reading modal.
    if (
      event.defaultPrevented ||
      event.button !== 0 ||
      event.metaKey ||
      event.ctrlKey ||
      event.shiftKey ||
      event.altKey ||
      hasActiveSelection()
    ) {
      return;
    }
    const target = previewTarget(event.target);
    if (!target || target.kind !== "external") return;
    event.preventDefault();
    openModal(target, target.link);
  }

  window.rillCloseLinkPreview = function () {
    return hideCard(true);
  };

  window.rillLinkPreview = {
    previewTarget,
    extractAnchorPreview,
    handleServerResult,
    hideCard,
    closeModal,
    openModal
  };

  document.addEventListener("pointerover", handlePointerOver);
  document.addEventListener("pointerout", handlePointerOut);
  document.addEventListener("click", handleDocumentClick);

  document.addEventListener("rill:story", () => {
    hideCard(true);
  });

  window.addEventListener("resize", () => {
    if (activeHover?.target?.link && cardEl() && !cardEl().hidden) {
      positionCard(activeHover.target.link);
    }
  });

  document.addEventListener("DOMContentLoaded", () => {
    const dialog = dialogEl();
    if (dialog) {
      dialog.addEventListener("close", cleanupAfterModalClose);
    }
    const scrollPane = document.querySelector(".reader-scroll");
    if (scrollPane) {
      scrollPane.addEventListener("scroll", () => hideCard(true), {
        passive: true
      });
    }
    window.Shiny?.addCustomMessageHandler("rill-link-preview", handleServerResult);
    window.jQuery?.(document).on("shiny:disconnected.rillLinkPreview", () => {
      waiting.forEach(settle => {
        settle({
          ok: false,
          kind: "page",
          can_peek: false,
          note: "Preview isn't available while disconnected."
        });
      });
      waiting.clear();
    });
  });
})();
