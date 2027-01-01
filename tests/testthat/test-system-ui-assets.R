testthat::test_that("system status starts with an accessible recovery contract", {
  status <- htmltools::renderTags(rill_system_status_ui())$html
  skip <- htmltools::renderTags(rill_skip_links_ui())$html
  reader <- htmltools::renderTags(reader_pane_ui(list(
    agent_model = "openai/gpt-5.6-sol",
    agent_base_url = ""
  )))$html

  testthat::expect_match(status, 'id="rill-system-status"', fixed = TRUE)
  testthat::expect_match(status, 'role="status"', fixed = TRUE)
  testthat::expect_match(status, 'aria-live="polite"', fixed = TRUE)
  testthat::expect_match(status, "Opening Rill", fixed = TRUE)
  testthat::expect_match(status, "Reload Rill", fixed = TRUE)
  testthat::expect_match(
    skip,
    'href="#rill-primary-surface"',
    fixed = TRUE
  )
  testthat::expect_match(skip, "Skip to reading", fixed = TRUE)
  testthat::expect_match(
    reader,
    'id="rill-primary-surface"',
    fixed = TRUE
  )
  testthat::expect_match(reader, 'tabindex="-1"', fixed = TRUE)
})

testthat::test_that("browser feedback distinguishes connection states", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )

  for (event in c(
    "shiny:connected",
    "shiny:disconnected",
    "shiny:busy",
    "shiny:idle",
    "shiny:recalculating",
    "shiny:recalculated"
  )) {
    testthat::expect_match(javascript, event, fixed = TRUE)
  }
  testthat::expect_match(
    javascript,
    'window.addEventListener("offline"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'window.addEventListener("online"',
    fixed = TRUE
  )
  testthat::expect_match(javascript, "Your place is safe", fixed = TRUE)
  testthat::expect_match(javascript, "rillRecoverConnection", fixed = TRUE)
  testthat::expect_match(javascript, "rillUiAudit", fixed = TRUE)
  testthat::expect_match(javascript, "horizontalOverflow", fixed = TRUE)
})

testthat::test_that("browser time zone reporting preserves unavailable zones", {
  node <- Sys.which("node")
  testthat::skip_if(
    !nzchar(node),
    "Node.js is required for browser logic tests"
  )
  log <- withr::local_tempfile()

  status <- system2(
    node,
    shQuote(c(
      testthat::test_path("fixtures", "reader-timezone.cjs"),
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

testthat::test_that("native Shiny feedback receives durable semantics", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(javascript, "enhanceNativeFeedback", fixed = TRUE)
  testthat::expect_match(javascript, ".shiny-notification-error", fixed = TRUE)
  testthat::expect_match(javascript, ".shiny-output-error", fixed = TRUE)
  testthat::expect_match(
    javascript,
    'urgent ? "alert" : "status"',
    fixed = TRUE
  )
  testthat::expect_match(javascript, "Dismiss notification", fixed = TRUE)
  testthat::expect_match(javascript, 'role", "progressbar"', fixed = TRUE)
  testthat::expect_match(javascript, "aria-busy", fixed = TRUE)
  testthat::expect_match(javascript, "rill-input-validity", fixed = TRUE)
  testthat::expect_match(javascript, 'aria-invalid", "true"', fixed = TRUE)
})

testthat::test_that("system styles cover reflow and user display preferences", {
  styles <- paste(
    readLines(rill_package_file("app", "www", "styles.css"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(styles, ".rill-skip-link", fixed = TRUE)
  testthat::expect_match(styles, ".rill-system-status", fixed = TRUE)
  testthat::expect_match(styles, ".shiny-notification-error", fixed = TRUE)
  testthat::expect_match(styles, ".shiny-output-error", fixed = TRUE)
  testthat::expect_match(styles, ".shiny-progress .progress", fixed = TRUE)
  testthat::expect_match(styles, ".modal-content", fixed = TRUE)
  testthat::expect_match(styles, "#shiny-notification-panel", fixed = TRUE)
  testthat::expect_match(styles, ".modal-footer .btn", fixed = TRUE)
  testthat::expect_match(
    styles,
    "@media (prefers-reduced-motion: reduce)",
    fixed = TRUE
  )
  testthat::expect_match(styles, "@media (forced-colors: active)", fixed = TRUE)
  testthat::expect_match(styles, "env(safe-area-inset-bottom)", fixed = TRUE)
})

testthat::test_that("styles and scripts share two documented breakpoints", {
  read_asset <- function(name) {
    paste(
      readLines(rill_package_file("app", "www", name), warn = FALSE),
      collapse = "\n"
    )
  }
  widths <- function(text) {
    matches <- regmatches(
      text,
      gregexpr("\\((min|max)-width: [0-9.]+(px|rem)\\)", text)
    )[[1L]]
    sort(unique(matches))
  }
  styles <- read_asset("styles.css")
  media <- regmatches(styles, gregexpr("@media[^{]*", styles))[[1L]]
  breakpoints <- c(
    "(max-width: 1099.98px)",
    "(max-width: 767.98px)",
    "(min-width: 1100px)",
    "(min-width: 768px)"
  )

  testthat::expect_setequal(widths(read_asset("app.js")), breakpoints)
  testthat::expect_setequal(
    widths(paste(media, collapse = " ")),
    setdiff(breakpoints, "(min-width: 1100px)")
  )
})

testthat::test_that("type never drops below 12px and scales with the Reader's setting", {
  styles <- readLines(rill_package_file("app", "www", "styles.css"))
  sizes <- grep("font-size:", styles, value = TRUE)
  rem <- as.numeric(sub(".*font-size: ([0-9.]+)rem;.*", "\\1", sizes)) |>
    suppressWarnings()

  testthat::expect_length(grep("font-size: [0-9.]+px", sizes), 0L)
  # Source marks are decorative initials beside the source's full name.
  testthat::expect_identical(rem[!is.na(rem) & rem < 0.75], 0.625)
})

testthat::test_that("every action in the page has a script behind it", {
  scripts <- paste(
    unlist(lapply(
      c(
        "app.js",
        "comfort.js",
        "queue.js",
        "ready.js",
        "search.js",
        "ask-rill.js",
        "passage.js",
        "highlights.js",
        "notes.js",
        "stream.js",
        "verdict.js"
      ),
      function(name) {
        readLines(rill_package_file("app", "www", name), warn = FALSE)
      }
    )),
    collapse = "\n"
  )
  data <- sample_rill_data()
  entry <- as.list(data$entries[1, , drop = FALSE])
  entry$library_access <- TRUE
  entry$read_at <- NA_character_
  document <- data$documents[[1L]]
  html <- paste(
    as.character(rill_ui(rill_config())),
    as.character(reader_toolbar_ui(entry, document)),
    as.character(reader_document_ui(document, "entry", "story_list")),
    as.character(story_card(entry, 1L)),
    as.character(copy_answer_ui(list(response_text = "An answer."))),
    as.character(ask_rill_ready_ui("A story")),
    as.character(library_link_ui("Feed", 1L, FALSE, "rillSelectFeed", "id")),
    collapse = "\n"
  )
  called <- unique(sub(
    "\\($",
    "",
    regmatches(html, gregexpr("rill[A-Z][A-Za-z]+\\(", html))[[1L]]
  ))

  testthat::expect_gt(length(called), 8L)
  missing <- Filter(
    \(name) !grepl(paste0("window.", name, " = "), scripts, fixed = TRUE),
    called
  )
  testthat::expect_identical(missing, character())
})

testthat::test_that("the shortcut list matches the keys the page handles", {
  script <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )
  handled <- regmatches(script, gregexpr('key === "[a-z?/]+"', script))[[1L]]
  help <- as.character(shortcut_help_ui())
  listed <- regmatches(help, gregexpr("(?<=<kbd>)[^<]+", help, perl = TRUE))
  listed <- sub("^esc$", "escape", tolower(listed[[1L]]))

  testthat::expect_setequal(listed, gsub('key === |"', "", unique(handled)))
})

testthat::test_that("every text setting has a style", {
  styles <- paste(
    readLines(rill_package_file("app", "www", "styles.css"), warn = FALSE),
    collapse = "\n"
  )
  html <- as.character(text_settings_ui())
  ids <- regmatches(
    html,
    gregexpr('(?<= id="rill_text_)[a-z]+-[a-z]+', html, perl = TRUE)
  )[[1L]]
  selectors <- sprintf(
    '[data-text-%s="%s"]',
    sub("-.*", "", ids),
    sub(".*-", "", ids)
  )
  styled <- vapply(selectors, \(x) grepl(x, styles, fixed = TRUE), logical(1))

  testthat::expect_length(ids, 9L)
  testthat::expect_identical(
    sub(".*-", "", ids[!styled]),
    c("medium", "serif", "medium")
  )
})

testthat::test_that("core text colors meet WCAG AA contrast", {
  styles <- paste(
    readLines(rill_package_file("app", "www", "styles.css"), warn = FALSE),
    collapse = "\n"
  )
  token <- function(name, occurrence = 1L) {
    pattern <- paste0("--", name, ": #[0-9a-f]{6}")
    matches <- gregexpr(pattern, styles, perl = TRUE)
    declarations <- regmatches(styles, matches)[[1]]
    sub(".*: ", "", declarations[[occurrence]])
  }
  luminance <- function(color) {
    channels <- grDevices::col2rgb(color) / 255
    channels <- ifelse(
      channels <= 0.04045,
      channels / 12.92,
      ((channels + 0.055) / 1.055)^2.4
    )
    sum(c(0.2126, 0.7152, 0.0722) * channels)
  }
  contrast <- function(foreground, background) {
    values <- sort(c(luminance(foreground), luminance(background)))
    (values[[2]] + 0.05) / (values[[1]] + 0.05)
  }
  pairs <- list(
    c(token("ink"), token("paper")),
    c(token("muted"), token("queue")),
    c(token("sidebar-muted"), token("river-mist")),
    c(token("on-primary"), token("green")),
    c(token("danger"), token("paper")),
    c(token("ink", 2L), token("paper", 2L)),
    c(token("muted", 2L), token("paper", 2L)),
    c(token("on-primary", 2L), token("green", 2L)),
    # Highlighted text, and the passage the Reader is on.
    c(token("ink"), token("mark-strong")),
    c(token("ink"), token("water")),
    c(token("reader-copy", 2L), token("mark", 2L)),
    c(token("ink", 2L), token("mark-strong", 2L)),
    c(token("ink", 2L), token("water", 2L))
  )

  ratios <- vapply(
    pairs,
    \(pair) contrast(pair[[1]], pair[[2]]),
    numeric(1)
  )
  testthat::expect_gte(min(ratios), 4.5)
})

testthat::test_that("shortcuts work from view choices but not behind dialogs", {
  node <- Sys.which("node")
  testthat::skip_if(
    !nzchar(node),
    "Node.js is required for browser logic tests"
  )
  log <- withr::local_tempfile()

  status <- system2(
    node,
    shQuote(c(
      testthat::test_path("fixtures", "keyboard-shortcuts.cjs"),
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

testthat::test_that("re-rendered Library and header keep the Reader's place", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(
    javascript,
    'setInputValue?.("open_feed_groups", open)',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'events.on("shiny:value.rillToolbarFocus"',
    fixed = TRUE
  )
})

testthat::test_that("Escape preserves compact Reading before leaving it", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )
  shortcut <- strsplit(
    javascript,
    "function handleShortcut(event)",
    fixed = TRUE
  )[[1]][[2]]

  compact_reader <- regexpr(
    'compactSurface === "reader"',
    shortcut,
    fixed = TRUE
  )[[1]]
  queue_open <- regexpr("leaveCompactStory()", shortcut, fixed = TRUE)[[1]]
  reader_close <- regexpr("window.rillCloseReader\\(\\)", shortcut)[[1]]

  testthat::expect_match(
    javascript,
    "function handleAskRillEscape(event)",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'window.addEventListener("keydown", handleAskRillEscape, true)',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "function visibleDialogOwnsEscape()",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "dialogOwnedEscapeEvents.add(event)",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'key === "escape" && dialogOwnedEscapeEvents.has(event)',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "(askRillReadingTelemetryPaused && key !== \"a\") ||",
    fixed = TRUE
  )
  testthat::expect_gt(compact_reader, 0L)
  testthat::expect_gt(queue_open, compact_reader)
  testthat::expect_gt(reader_close, queue_open)
})

testthat::test_that("reading telemetry follows the visible reader surface", {
  javascript <- paste(
    readLines(rill_package_file("app", "www", "app.js"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(
    javascript,
    "function readingTelemetryActive()",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "if (!readingTelemetryActive()) return;",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "!readingTelemetryPaused",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "compactReadingTelemetryPaused || askRillReadingTelemetryPaused",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "askRillReadingTelemetryPaused = coversMain",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'readingTelemetryPaused || document.visibilityState !== "visible"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "new MutationObserver(syncReaderSurfaces)",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "pauseReadingTelemetryClock(true);",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "accumulatedReadingMs +=",
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    'send("dwell_heartbeat", { dwell_seconds: seconds })',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    "resumeReadingTelemetryClock();",
    fixed = TRUE
  )
})
