testthat::test_that("Orientation browser actions preserve their source surface", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(
    javascript,
    'surface = "story_list",',
    fixed = TRUE
  )
  testthat::expect_match(javascript, "provenance = null", fixed = TRUE)
  for (field in c(
    "document_id",
    "card_id",
    "revision_id",
    "basis_hash",
    "rationale_hash",
    "orientation_id"
  )) {
    testthat::expect_match(javascript, paste0('"', field, '"'), fixed = TRUE)
  }
  testthat::expect_match(
    javascript,
    '"dismiss_orientation_card"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "window.rillBrowseQueue",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    '"browse_orientation_queue"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    '"rill-browse-queue-ready"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "function revealOrientationQueue(_message)",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "window.rillShowOrientation",
    fixed = TRUE
  )
  testthat::expect_match(javascript, "pendingReaderFocus", fixed = TRUE)
  testthat::expect_match(
    javascript,
    "window.rillOpenAskRill",
    fixed = TRUE
  )
  testthat::expect_match(javascript, "restoreAgentFocus", fixed = TRUE)
  testthat::expect_match(javascript, "whenPaneSettles", fixed = TRUE)
  testthat::expect_match(javascript, "function focusReader(", fixed = TRUE)
  testthat::expect_match(
    javascript,
    "function recoverReaderFocus()",
    fixed = TRUE
  )
  testthat::expect_match(javascript, ".article-header h1", fixed = TRUE)
  testthat::expect_match(
    javascript,
    "pendingOrientationDismissal",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "function restoreOrientationDismissFocus()",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'querySelector(".orientation-restore")',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    '"restore_orientation_card"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "focusStory(null, {",
    fixed = TRUE
  )
  testthat::expect_no_match(
    javascript,
    ".orientation-dismiss, .orientation-evidence summary",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "const hasOrientation = Boolean(orientation);",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'scrollIntoView({ block: "nearest" })',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "revision_id: revisionId",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "rationale_hash: rationaleHash",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "function setSurfaceCovered(element, covered)",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "function setSidebarCovered(sidebar, covered)",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "navigationHadFocus = setSidebarCovered",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "const queueHadFocus = setSidebarCovered(",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'compactSurface !== "queue"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'setSurfaceCovered(readerPane, compactSurface !== "reader")',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'element.setAttribute("aria-hidden", "true")',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'element.toggleAttribute("inert", previous.inert)',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'element.removeAttribute("aria-hidden")',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'document.addEventListener("hide.bs.modal", restoreDestinationModalFocus)',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'document.addEventListener("hidden.bs.modal", restoreDestinationModalFocus)',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'document.querySelectorAll(".orientation-evaluated time[datetime]")',
    fixed = TRUE
  )
  testthat::expect_no_match(javascript, "syncAgentSidebar", fixed = TRUE)
})

testthat::test_that("Orientation participates in the compact surface router", {
  styles <- paste(
    readLines(rill_package_file("app", "www", "styles.css"), warn = FALSE),
    collapse = "\n"
  )
  compact_styles <- gsub("[[:space:]]+", " ", styles)

  testthat::expect_match(styles, ".orientation-canvas", fixed = TRUE)
  testthat::expect_match(styles, ".orientation-evidence", fixed = TRUE)
  testthat::expect_match(
    compact_styles,
    paste(
      ".app-shell:not(.has-reader)",
      ".bslib-sidebar-layout:has(> .reader-agent-sidebar)"
    ),
    fixed = TRUE
  )
  testthat::expect_match(
    styles,
    "grid-template-columns: minmax(0, 1fr) 0 !important",
    fixed = TRUE
  )
  testthat::expect_match(
    styles,
    '.app-shell[data-compact-surface="queue"] .story-pane',
    fixed = TRUE
  )
  testthat::expect_match(
    compact_styles,
    paste(
      '.app-shell[data-compact-surface="reader"]',
      ".reader-pane {"
    ),
    fixed = TRUE
  )
  testthat::expect_match(
    compact_styles,
    paste(
      ":is(.app-shell, .reading-shell) > .bslib-sidebar-layout",
      "> .bslib-sidebar-resize-handle"
    ),
    fixed = TRUE
  )
})

testthat::test_that("compact surfaces retain reader state across navigation", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )
  styles <- paste(
    readLines(rill_package_file("app", "www", "styles.css"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(
    javascript,
    'window.matchMedia("(max-width: 767.98px)")',
    fixed = TRUE
  )
  testthat::expect_match(javascript, "window.rillOpenLibrary", fixed = TRUE)
  testthat::expect_match(javascript, "window.rillCloseLibrary", fixed = TRUE)
  testthat::expect_match(javascript, "window.rillOpenQueue", fixed = TRUE)
  testthat::expect_match(
    javascript,
    "window.rillReturnToReading",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'shell.dataset.compactSurface = compactSurface',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "restoreFocusFromCompactChrome(hasReader, hasOrientation)",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    '".compact-navigation, .reader-return, .queue-return, .path-return"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'compactReadingTelemetryPaused = compactSurface !== "reader"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "syncReadingTelemetryPaused()",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'document.getElementById("reader-document")',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'showCompactSurface("reader")',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "let pendingCompactQueue = false",
    fixed = TRUE
  )
  testthat::expect_match(javascript, "!pendingCompactQueue", fixed = TRUE)
  testthat::expect_match(
    javascript,
    "pendingCompactQueue = false",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'compactSurface === "library"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'key !== "escape"',
    fixed = TRUE
  )
  testthat::expect_match(styles, "@media (max-width: 767.98px)", fixed = TRUE)
  testthat::expect_match(styles, "min-height: 2.75rem", fixed = TRUE)
})

testthat::test_that("Ask Rill sits beside the story and folds other panes to fit", {
  node <- Sys.which("node")
  testthat::skip_if(
    !nzchar(node),
    "Node.js is required for browser logic tests"
  )
  log <- withr::local_tempfile()

  status <- system2(
    node,
    shQuote(c(
      testthat::test_path("fixtures", "fold-panes.cjs"),
      rill_package_file("app", "www", "app.js")
    )),
    stdout = log,
    stderr = log
  )

  testthat::expect_identical(
    status,
    0L,
    info = paste(readLines(log, warn = FALSE), collapse = "\n")
  )
})

testthat::test_that("the queue folds for Orientation until the Reader asks for it", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )
  testthat::expect_match(
    javascript,
    'setSidebarExpanded("story_sidebar", !queueFolded);',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'if (activeEntryId) return activeEntrySurface === "orientation";',
    fixed = TRUE
  )
  testthat::expect_match(javascript, '"orientation_start"', fixed = TRUE)
})

testthat::test_that("the stream finds the page's own parts", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "stream.js"), warn = FALSE),
    collapse = "\n"
  )
  store <- local_orientation_backend_store("memory", "reader-1")
  seed_orientation_backend(store, "reader-1")
  state <- orientation_status(store, "reader-1")
  html <- as.character(orientation_ui(state$orientation, state$candidates))

  for (class in c(
    "stream-spring",
    "stream-mouth",
    "stream-otter",
    "orientation-step",
    "river",
    "stone"
  )) {
    testthat::expect_match(javascript, paste0(".", class), fixed = TRUE)
    testthat::expect_match(html, class, fixed = TRUE)
  }
  testthat::expect_match(html, "data-stream", fixed = TRUE)
})
