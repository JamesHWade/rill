testthat::test_that("usage is off without a private durable reader and a folder", {
  withr::local_envvar(RILL_USAGE_DIR = NA, DATABASE_URL = "")
  config <- rill_config()
  config$demo_mode <- FALSE
  testthat::expect_identical(usage_enabled(config), FALSE)
  testthat::expect_identical(export_usage(NULL, "reader", ""), 0L)
  config$usage_dir <- withr::local_tempdir()
  for (mode in c("local", "tailscale", "auth0", "oidc_proxy")) {
    config$identity_mode <- mode
    testthat::expect_identical(
      usage_enabled(config),
      mode %in% c("local", "tailscale")
    )
  }
  config$identity_mode <- "local"
  testthat::local_mocked_bindings(start_worker = function(...) stop("failed"))
  testthat::expect_null(start_usage_export(config)())
  config$demo_mode <- TRUE
  testthat::expect_identical(usage_enabled(config), FALSE)
})

testthat::test_that("only visible opens and failed saves add new kinds of history", {
  withr::local_envvar(
    DATABASE_URL = "",
    RILL_IDENTITY_MODE = "local",
    RILL_USAGE_DIR = withr::local_tempdir()
  )
  config <- rill_config()
  store <- rill_store(config)
  config$demo_mode <- FALSE
  shiny::testServer(rill_server(config, store), {
    session$setInputs(view = "all")
    session$setInputs(
      app_opened = list(device = "private text", id = "invalid")
    )
    opened <- list(device = "phone", id = "one", visit = "4b3c1a23")
    session$setInputs(app_opened = opened)
    session$setInputs(app_opened = opened)
    opened$id <- "two"
    session$setInputs(app_opened = opened)
    events <- store$memory$events
    testthat::expect_identical(events$event_type, c("app_opened", "app_opened"))
    testthat::expect_all_true(is.na(events$entry_id))
    session$setInputs(select_entry = list(id = "sample-entry-2"))
    testthat::local_mocked_bindings(
      store_set_entry_flag = function(...) stop("private failure")
    )
    session$setInputs(toggle_save = 1)
    session$setInputs(
      queue_action = list(
        id = "save",
        entry_id = "sample-entry-2",
        action = "save"
      )
    )
    testthat::expect_identical(
      store$memory$events$event_type,
      c(
        "app_opened",
        "app_opened",
        "entry_opened",
        "save_failed",
        "save_failed"
      )
    )
  })
})

testthat::test_that("usage appends whole lines even after an interrupted write", {
  folder <- withr::local_tempdir()
  path <- file.path(folder, "rill-2026-12.jsonl")
  writeBin(charToRaw('{"partial":'), path)
  testthat::expect_identical(usage_append(path, c("{}", "{}")), 1L)
  testthat::expect_identical(usage_append(path, c("{}", '{"next":1}')), 1L)
  testthat::expect_identical(
    readLines(path),
    c('{"partial":', "{}", '{"next":1}')
  )
})

testthat::test_that("usage is private, repeatable and split by Detroit month", {
  store <- local_orientation_backend_store("postgres", "mine")
  store_ensure_reader(store, "other")
  directory <- file.path(withr::local_tempdir(), "usage")
  december <- file.path(directory, "rill-2026-12.jsonl")
  january <- file.path(directory, "rill-2027-01.jsonl")
  export <- \() export_usage(store$pool, "mine", directory)
  add <- function(
    type,
    at = "2027-01-01T05:00:00.000Z",
    reader = "mine",
    surface = "reader",
    visit = NULL,
    pick = NULL,
    session = "private-session",
    value = TRUE
  ) {
    store_record_event(
      store,
      list(
        event_id = rill_id("private", type, at, reader, value, stats::runif(1)),
        reader_id = reader,
        session_id = session,
        event_type = type,
        happened_at = at,
        surface = surface,
        payload = list(
          visit = visit,
          pick = pick,
          card_id = "private-card",
          value = value,
          read = FALSE,
          device = "computer",
          scroll_percent = 50,
          title = "private title",
          quote = "private passage",
          query = "private",
          url = "https://example.invalid",
          feed_id = "private-feed"
        )
      )
    )
  }

  add(
    "app_opened",
    "2027-01-01T04:59:59.999Z",
    visit = "a89f3c01",
    pick = "private-card"
  )
  add("entry_opened")
  add("entry_opened", reader = "other", at = "2026-11-10T12:05:00Z")
  add("private")
  add("save_changed", value = "private")
  for (type in c(
    "reading_time",
    "star_changed",
    "save_changed",
    "read_state_changed",
    "feed_filter",
    "save_failed",
    "scroll_milestone",
    "page_hidden"
  )) {
    add(type)
  }
  add("orientation_card_dismissed", surface = "orientation")
  add("entry_opened", surface = "orientation")
  add(
    "orientation_card_dismissed",
    surface = "orientation",
    session = "another"
  )
  # A failed second month leaves the first intact and does not advance the cursor.
  dir.create(january, recursive = TRUE)
  testthat::expect_error(export(), class = "simpleError")
  testthat::expect_identical(
    list.files(directory, pattern = "through", all.files = TRUE),
    character()
  )
  unlink(january, recursive = TRUE)
  testthat::expect_identical(export(), 12L)
  testthat::expect_setequal(
    list.files(directory),
    basename(c(december, january))
  )
  testthat::expect_identical(
    jsonlite::fromJSON(readLines(december)[1]),
    list(
      app = "rill",
      at = "2027-01-01T04:59:59.999Z",
      event = "open",
      visit = "a89f3c01",
      device = "computer"
    )
  )
  testthat::expect_identical(
    jsonlite::fromJSON(readLines(december)[2])$what,
    "orientation:pick"
  )
  lines <- readLines(january)
  testthat::expect_identical(
    grep("private|https|session|payload|reader_id", lines),
    integer()
  )
  records <- jsonlite::stream_in(textConnection(lines), verbose = FALSE)
  testthat::expect_setequal(
    names(records),
    c("app", "event", "at", "what", "visit", "device")
  )
  testthat::expect_identical(
    records$visit[records$what == "lead:skip"],
    "a89f3c01"
  )
  testthat::expect_identical(
    records$visit[records$what == "orientation:dismiss"],
    NA_character_
  )
  testthat::expect_all_equal(records$at, "2027-01-01T05:00:00.000Z")
  testthat::expect_setequal(
    records$what,
    c(
      "entry:open",
      "entry:reading",
      "entry:star",
      "entry:save",
      "entry:unread",
      "feed:filter",
      "scroll:50",
      "entry:hide",
      "orientation:dismiss",
      "lead:skip",
      "lead:open"
    )
  )
  testthat::expect_identical(
    records$what[records$event == "failed"],
    "entry:save"
  )
  testthat::expect_identical(export(), 0L)
  # Retrying after a lost checkpoint cannot duplicate a month.
  unlink(file.path(directory, ".rill-through"))
  testthat::expect_identical(export(), 0L)
  add("save_changed", at = "2026-12-10T00:00:00.123Z", value = FALSE)
  testthat::expect_identical(export(), 1L)
  testthat::expect_length(readLines(december), 3L)
  testthat::expect_identical(readLines(january), lines)
  if (.Platform$OS.type == "unix") {
    testthat::expect_identical(format(file.mode(directory)), "700")
    testthat::expect_identical(format(file.mode(january)), "600")
  }
})
