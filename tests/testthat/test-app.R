testthat::test_that("the package exposes a focused application API", {
  testthat::expect_setequal(
    getNamespaceExports("rill"),
    c(
      "approve_reader_admission",
      "chatgpt_login",
      "chatgpt_logout",
      "chatgpt_models",
      "evaluate_reader_feedback",
      "list_reader_admissions",
      "list_reader_feedback",
      "poll_feeds",
      "prepare_today",
      "read_opml",
      "reader_feedback_samples",
      "rill_app",
      "write_opml"
    )
  )
})

testthat::test_that("rill_app creates a Shiny application in demo mode", {
  withr::local_envvar(DATABASE_URL = "")
  withr::local_options(ellmer_timeout_s = NULL, ellmer_max_tries = NULL)

  app <- rill_app()

  testthat::expect_s3_class(app, "shiny.appobj")
  testthat::expect_identical(getOption("ellmer_max_tries"), 1)
  testthat::expect_type(app$serverFuncSource, "closure")
})

testthat::test_that("failed application initialization closes the store", {
  withr::local_envvar(DATABASE_URL = "")
  store <- rill_store(list(demo_mode = TRUE))
  closed <- list()
  testthat::local_mocked_bindings(
    rill_store = \(config) store,
    reader_identity_adapter = function(...) {
      cli::cli_abort(
        "Identity fixture.",
        class = "rill_identity_config_invalid"
      )
    },
    rill_store_close = function(store) {
      closed[[length(closed) + 1L]] <<- store
    }
  )

  testthat::expect_error(rill_app(), class = "rill_identity_config_invalid")
  testthat::expect_identical(closed, list(store))
})

testthat::test_that("rill_app interrupts Agent Runs orphaned by a restart", {
  withr::local_envvar(DATABASE_URL = "")
  store <- rill_store(list(demo_mode = TRUE))
  recovered_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  statuses <- c("pending", "running", "cancelling", "running")

  for (index in seq_along(statuses)) {
    reader_id <- paste0("reader-", index)
    run <- store_start_agent_run(
      store,
      reader_id = reader_id,
      kind = "question",
      request_key = paste0("question-", index),
      pinned_inputs = list(document_id = paste0("document-", index)),
      requested_at = recovered_at - 60
    )
    if (!identical(statuses[[index]], "pending")) {
      run <- store_claim_agent_run(
        store,
        reader_id = reader_id,
        run_id = run$run_id,
        worker_id = "previous-process",
        started_at = recovered_at - 30,
        lease_expires_at = if (index < 4L) {
          recovered_at - 1
        } else {
          recovered_at + 60
        }
      )
    }
    if (identical(statuses[[index]], "cancelling")) {
      store_request_agent_run_cancel(
        store,
        reader_id = reader_id,
        run_id = run$run_id,
        requested_at = recovered_at - 10
      )
    }
  }

  testthat::local_mocked_bindings(
    rill_store = \(config) store,
    utc_now = \() recovered_at
  )

  rill_app()

  runs <- Filter(
    \(run) !identical(run$terminal_reason, "bundled_demo"),
    unname(store$memory$agent_runs)
  )
  testthat::expect_identical(
    vapply(runs, `[[`, character(1), "status"),
    rep("interrupted", 4L)
  )
  testthat::expect_identical(
    vapply(runs, `[[`, character(1), "terminal_reason"),
    rep("process_restarted", 4L)
  )
  testthat::expect_identical(
    lapply(runs, `[[`, "terminal_at"),
    rep(list(recovered_at), 4L)
  )
})

testthat::test_that("rill_app mounts the capture route", {
  withr::local_envvar(c(
    DATABASE_URL = "",
    RILL_CAPTURE_TOKEN = "test-secret"
  ))
  app <- rill_app()
  request <- list2env(
    list(
      PATH_INFO = capture_endpoint_path,
      REQUEST_METHOD = "POST",
      HTTP_AUTHORIZATION = "Bearer wrong-secret"
    ),
    parent = emptyenv()
  )

  response <- app$httpHandler(request)

  testthat::expect_identical(response$status, 401L)
})

testthat::test_that("installed runtime assets are available", {
  assets <- c(
    rill_package_file("app", "_brand.yml"),
    rill_package_file("app", "www", "app.js"),
    rill_package_file("app", "www", "rill-otter-reading.png"),
    rill_package_file("app", "www", "app.json"),
    rill_package_file("app", "www", "favicon-32.png"),
    rill_package_file("app", "www", "apple-touch-icon.png"),
    rill_package_file("app", "www", "styles.css"),
    rill_package_file("sql", "001_init.sql"),
    rill_package_file("sql", "002_agent_runs.sql"),
    rill_package_file("sql", "003_agent_run_question_kind.sql"),
    rill_package_file("sql", "004_orientations.sql"),
    rill_package_file("sql", "005_orientation_data_destination_settings.sql"),
    rill_package_file("sql", "006_deferred_reader_questions.sql"),
    rill_package_file("sql", "007_agent_run_response.sql"),
    rill_package_file("sql", "008_reader_identities.sql"),
    rill_package_file("sql", "009_reader_library.sql"),
    rill_package_file("sql", "010_reader_documents.sql"),
    rill_package_file("sql", "011_feed_polling.sql"),
    rill_package_file("sql", "020_agent_run_kinds.sql"),
    rill_package_file("sql", "021_answer_evidence.sql")
  )

  testthat::expect_length(assets, 20L)
  testthat::expect_identical(file.exists(assets), rep(TRUE, 20L))
})

testthat::test_that("Rill packages the advertised sizes for regular and masked icons", {
  manifest <- jsonlite::read_json(
    rill_package_file("app", "www", "app.json"),
    simplifyVector = TRUE
  )
  testthat::expect_identical(manifest$name, "Rill")
  testthat::expect_identical(manifest$display, "standalone")
  testthat::expect_identical(
    manifest$icons$src,
    c("icon-192.png", "icon-512.png")
  )
  testthat::expect_identical(manifest$icons$sizes, c("192x192", "512x512"))
  testthat::expect_identical(manifest$icons$type, rep("image/png", 2L))
  testthat::expect_identical(manifest$icons$purpose, rep("any maskable", 2L))

  sizes <- c(
    "favicon-32.png" = 32L,
    "apple-touch-icon.png" = 180L,
    "icon-192.png" = 192L,
    "icon-512.png" = 512L,
    "icon-1024.png" = 1024L
  )
  for (name in names(sizes)) {
    header <- readBin(rill_package_file("app", "www", name), "raw", 26L)
    # The first two fields of the PNG's IHDR chunk are width and height.
    dimensions <- readBin(header[17:24], "integer", 2L, endian = "big")
    testthat::expect_identical(dimensions, rep(sizes[[name]], 2L), label = name)
    # Only the tab icon has an alpha channel, which is color type 6.
    testthat::expect_identical(
      header[[26L]] == as.raw(6L),
      name == "favicon-32.png",
      label = name
    )
  }
})

testthat::test_that("chat submissions receive an idempotency token", {
  javascript <- readLines(
    rill_package_file("app", "www", "app.js"),
    warn = FALSE
  )
  javascript <- paste(javascript, collapse = "\n")

  testthat::expect_match(
    javascript,
    'event.name !== "reader_chat_user_input"',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    '["", "shinychat.userInput"].includes(event.inputType)',
    fixed = TRUE
  )
  testthat::expect_match(
    javascript,
    '"reader_chat_submission_id"',
    fixed = TRUE
  )
})

testthat::test_that("polling requires durable configuration", {
  withr::local_envvar(DATABASE_URL = "")

  testthat::expect_snapshot(poll_feeds(), error = TRUE)
})

testthat::test_that("preparing today requires durable configuration", {
  withr::local_envvar(DATABASE_URL = "")

  testthat::expect_snapshot(prepare_today(), error = TRUE)
})

testthat::test_that("CLI preparation reports safe Library loading failures", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  config$demo_mode <- FALSE
  store <- preparation_test_store()
  testthat::local_mocked_bindings(
    rill_config = \() config,
    rill_store = \(config) store,
    store_list_documents = function(...) {
      stop("postgresql://user:private-token@db")
    }
  )

  logs <- testthat::capture_messages({
    error <- testthat::expect_error(
      prepare_today(),
      class = "rill_preparation_failed"
    )
  })

  testthat::expect_identical(error$diagnostic$stage, "library")
  testthat::expect_match(logs, error$diagnostic$reference, fixed = TRUE)
  testthat::expect_match(
    conditionMessage(error),
    error$diagnostic$reference,
    fixed = TRUE
  )
  testthat::expect_no_match(conditionMessage(error), "postgresql|private-token")
  testthat::expect_null(error$parent)
})
