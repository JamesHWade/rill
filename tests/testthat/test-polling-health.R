testthat::test_that("polling health reports when no completed run exists", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))

  health <- polling_health_check(
    store,
    now = "2026-09-03 12:00:00 UTC",
    stale_after_minutes = 60L
  )

  testthat::expect_identical(health$status, "no_run")
  testthat::expect_identical(polling_health_exit_status(health), 1L)
  testthat::expect_identical(health$running_count, 0L)
  testthat::expect_null(health$last_run)
  testthat::expect_match(format_polling_health(health), "last run: none")
})

testthat::test_that("polling health reports a stale completed run", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  store_start_feed_poll_run(
    store,
    "health-stale",
    started_at = "2026-09-03 09:00:00 UTC",
    due_count = 2L,
    failure_threshold = 5L
  )
  store_finish_feed_poll_run(
    store,
    "health-stale",
    status = "succeeded",
    succeeded_count = 2L,
    failed_count = 0L,
    completed_at = "2026-09-03 09:01:00 UTC"
  )

  health <- polling_health_check(
    store,
    now = "2026-09-03 12:01:00 UTC",
    stale_after_minutes = 60L
  )

  testthat::expect_identical(health$status, "stale")
  testthat::expect_equal(health$last_run$age_minutes, 180)
  testthat::expect_identical(polling_health_exit_status(health), 1L)
  testthat::expect_identical(health$last_run$due_count, 2L)
})

testthat::test_that("polling health detects a hung run from its start age", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  store_start_feed_poll_run(
    store,
    "health-hung",
    started_at = "2026-09-03 09:00:00 UTC",
    due_count = 2L,
    failure_threshold = 5L
  )

  health <- polling_health_check(
    store,
    now = "2026-09-03 12:01:00 UTC",
    stale_after_minutes = 60L
  )

  testthat::expect_identical(health$status, "stale")
  testthat::expect_identical(health$running_count, 1L)
  testthat::expect_equal(health$running_age_minutes, 181)
  testthat::expect_equal(health$heartbeat_age_minutes, 181)
  testthat::expect_match(
    format_polling_health(health),
    "active run age (minutes): 181",
    fixed = TRUE
  )
})

testthat::test_that("polling health distinguishes a recent run with no work due", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  store_start_feed_poll_run(
    store,
    "health-no-due",
    started_at = "2026-09-03 11:30:00 UTC",
    due_count = 0L,
    failure_threshold = 5L
  )
  store_finish_feed_poll_run(
    store,
    "health-no-due",
    status = "succeeded",
    succeeded_count = 0L,
    failed_count = 0L,
    completed_at = "2026-09-03 11:31:00 UTC"
  )

  health <- polling_health_check(
    store,
    now = "2026-09-03 12:00:00 UTC",
    stale_after_minutes = 60L
  )

  testthat::expect_identical(health$status, "no_due")
  testthat::expect_identical(health$last_run$due_count, 0L)
  testthat::expect_identical(polling_health_exit_status(health), 0L)
})

testthat::test_that("polling health preserves partial counts with coarse failure categories", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  feed_ids <- store_list_feeds(store, "reader")$feed_id[1:2]
  store_start_feed_poll_run(
    store,
    "health-partial",
    started_at = "2026-09-03 11:00:00 UTC",
    due_count = 2L,
    failure_threshold = 5L
  )
  store_record_feed_poll_outcome(
    store,
    list(
      run_id = "health-partial",
      feed_id = feed_ids[[1L]],
      status = "failed",
      added_count = 0L,
      error_class = "httr2_http_403",
      error_message = "private source detail"
    ),
    started_at = "2026-09-03 11:01:00 UTC",
    completed_at = "2026-09-03 11:02:00 UTC"
  )
  store_record_feed_poll_outcome(
    store,
    list(
      run_id = "health-partial",
      feed_id = feed_ids[[2L]],
      status = "not_modified",
      added_count = 0L,
      error_class = NA_character_,
      error_message = NA_character_
    ),
    started_at = "2026-09-03 11:03:00 UTC",
    completed_at = "2026-09-03 11:04:00 UTC"
  )
  store_finish_feed_poll_run(
    store,
    "health-partial",
    status = "partial",
    succeeded_count = 1L,
    failed_count = 1L,
    completed_at = "2026-09-03 11:04:00 UTC"
  )

  health <- polling_health_check(
    store,
    now = "2026-09-03 11:20:00 UTC",
    stale_after_minutes = 60L
  )
  report <- format_polling_health(health)

  testthat::expect_identical(health$status, "partial")
  testthat::expect_identical(polling_health_exit_status(health), 0L)
  testthat::expect_identical(health$last_run$due_count, 2L)
  testthat::expect_identical(health$last_run$succeeded_count, 1L)
  testthat::expect_identical(health$last_run$failed_count, 1L)
  testthat::expect_identical(
    as.integer(health$last_run$failure_categories[["persistent_denial"]]),
    1L
  )
  testthat::expect_match(report, "persistent_denial=1", fixed = TRUE)
  testthat::expect_no_match(
    report,
    "private source detail|https?://|health-partial"
  )
})

testthat::test_that("polling health reports outstanding article preparation failures", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  store_start_feed_poll_run(
    store,
    "health-preparation",
    started_at = "2026-09-03 11:00:00 UTC",
    due_count = 1L,
    failure_threshold = 5L
  )
  store_finish_feed_poll_run(
    store,
    "health-preparation",
    status = "succeeded",
    succeeded_count = 1L,
    failed_count = 0L,
    completed_at = "2026-09-03 11:05:00 UTC"
  )
  store$memory$article_preparations[["private-entry"]] <- list(
    entry_id = "private-entry",
    token = "private-token",
    attempts = 1L,
    status = "failed",
    next_attempt_at = "2026-09-03 12:00:00 UTC",
    failure = list(stage = "extraction")
  )

  health <- polling_health_check(
    store,
    now = "2026-09-03 11:20:00 UTC",
    stale_after_minutes = 60L
  )
  report <- format_polling_health(health)

  testthat::expect_identical(health$status, "preparation_failed")
  testthat::expect_identical(polling_health_exit_status(health), 0L)
  testthat::expect_identical(health$preparation$failed_count, 1L)
  testthat::expect_match(
    report,
    "article preparation: 0 succeeded; 1 failed; 0 running"
  )
  testthat::expect_no_match(report, "private-entry|private-token|https?://")
})

testthat::test_that("Feed acquisition failure remains visible with preparation failure", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  store_start_feed_poll_run(
    store,
    "health-mixed-failure",
    started_at = "2026-09-03 11:00:00 UTC",
    due_count = 1L,
    failure_threshold = 1L
  )
  store_finish_feed_poll_run(
    store,
    "health-mixed-failure",
    status = "failed",
    succeeded_count = 0L,
    failed_count = 1L,
    completed_at = "2026-09-03 11:05:00 UTC"
  )
  store$memory$article_preparations[["mixed-entry"]] <- list(
    entry_id = "mixed-entry",
    token = "mixed-token",
    attempts = 1L,
    status = "failed",
    next_attempt_at = "2026-09-03 12:00:00 UTC",
    failure = list(stage = "extraction")
  )

  health <- polling_health_check(
    store,
    now = "2026-09-03 11:20:00 UTC",
    stale_after_minutes = 60L
  )
  report <- format_polling_health(health)

  testthat::expect_identical(health$status, "failed")
  testthat::expect_identical(polling_health_exit_status(health), 1L)
  testthat::expect_match(report, "last run: failed", fixed = TRUE)
  testthat::expect_match(
    report,
    "article preparation: 0 succeeded; 1 failed; 0 running",
    fixed = TRUE
  )
  testthat::expect_no_match(report, "mixed-entry|mixed-token|https?://")
})

testthat::test_that("the read-only health check reports PostgreSQL polling history", {
  url <- local_startup_database_url()
  store <- rill_store(list(
    demo_mode = FALSE,
    database_url = url,
    actor_id = "reader"
  ))
  withr::defer(rill_store_close(store))
  store_start_feed_poll_run(
    store,
    "private-id",
    "2026-09-03 11:00:00 UTC",
    0L,
    5L
  )
  store_finish_feed_poll_run(
    store,
    "private-id",
    "succeeded",
    0L,
    0L,
    completed_at = "2026-09-03 11:05:00 UTC"
  )
  health <- polling_health_database(url, now = "2026-09-03 11:20:00 UTC")
  testthat::expect_identical(health$status, "no_due")
  testthat::expect_equal(health$heartbeat_age_minutes, 15)
  testthat::expect_no_match(
    format_polling_health(health),
    "private-id|postgresql"
  )
  testthat::expect_identical(
    DBI::dbGetQuery(
      store$pool,
      "SELECT count(*)::int AS n FROM feed_poll_runs"
    )$n,
    1L
  )
})

testthat::test_that("the hourly schedule stays healthy until it misses a check", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  store_start_feed_poll_run(
    store,
    "health-hourly",
    started_at = "2026-09-03 09:17:00 UTC",
    due_count = 1L,
    failure_threshold = 5L
  )
  store_finish_feed_poll_run(
    store,
    "health-hourly",
    status = "succeeded",
    succeeded_count = 1L,
    failed_count = 0L,
    completed_at = "2026-09-03 09:18:00 UTC"
  )

  # The next run is due at 10:17 but can wait for the network first.
  before <- polling_health_check(store, now = "2026-09-03 10:19:00 UTC")
  missed <- polling_health_check(store, now = "2026-09-03 11:19:00 UTC")

  testthat::expect_identical(before$status, "healthy")
  testthat::expect_identical(missed$status, "stale")
})

testthat::test_that("a Reader's refresh doesn't count as a scheduled run", {
  stores <- list(
    memory = rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  )
  if (nzchar(Sys.getenv("RILL_TEST_DATABASE_URL"))) {
    stores$postgres <- rill_store(list(
      demo_mode = FALSE,
      database_url = local_startup_database_url(),
      actor_id = "reader"
    ))
    withr::defer(rill_store_close(stores$postgres))
  }
  no_feeds <- \(...) list()

  for (store in stores) {
    refresh_reader_feeds(store, "reader", character(), fetch = no_feeds)
    refreshed <- polling_health_check(store)
    run_due_feed_polling(
      store,
      interval_minutes = 60L,
      failure_threshold = 5L,
      fetch = function(feeds) {
        lapply(seq_len(nrow(feeds)), \(i) simpleError("offline"))
      },
      now = "2026-09-03 09:17:00 UTC"
    )
    scheduled <- polling_health_check(store)

    testthat::expect_identical(refreshed$status, "no_run")
    testthat::expect_type(scheduled$last_run, "list")
  }
})
