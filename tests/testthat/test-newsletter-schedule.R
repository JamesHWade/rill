testthat::test_that("both stores say who is due, and what went wrong", {
  for (backend in c("memory", "postgres")) {
    expect_newsletter_schedule_contract(newsletter_test_store(backend))
  }
})

testthat::test_that("an issue is due on Sunday morning", {
  due_after <- function(written_at, timezone = "America/Detroit") {
    store <- newsletter_test_store(count = 0L)
    written_at <- as.POSIXct(written_at, tz = timezone)
    # The database gives its times in UTC.
    issue <- newsletter_test_issue(
      written_at = .POSIXct(as.numeric(written_at), tz = "UTC")
    )
    store_save_newsletter_issue(store, issue)
    testthat::expect_no_warning(
      due_at <- newsletter_due_at(store, "reader-1", timezone, Sys.time())
    )
    due_at <- newsletter_due_at(store, "reader-1", timezone, now = written_at)
    format(due_at, "%Y-%m-%d %H:%M %Z")
  }

  # Written on a Tuesday, a Thursday, and the Sunday before.
  testthat::expect_identical(
    due_after("2026-12-22 09:00"),
    "2026-12-27 05:00 EST"
  )
  testthat::expect_identical(
    due_after("2026-12-24 09:00"),
    "2027-01-03 05:00 EST"
  )
  testthat::expect_identical(
    due_after("2026-12-20 05:01"),
    "2026-12-27 05:00 EST"
  )
  # The clocks change on March 14.
  testthat::expect_identical(
    due_after("2027-03-07 05:01"),
    "2027-03-14 05:00 EDT"
  )
})

testthat::test_that("Rill that runs all the time keeps its own time", {
  withr::local_timezone("Asia/Tokyo")
  testthat::expect_identical(
    newsletter_timezone(list(always_on = TRUE), "America/Detroit"),
    "Asia/Tokyo"
  )
  testthat::expect_identical(
    newsletter_timezone(list(always_on = FALSE), "America/Detroit"),
    "America/Detroit"
  )
})

testthat::test_that("a failed issue is tried again twice, six hours apart", {
  store <- newsletter_test_store(count = 0L)
  sunday <- as.POSIXct("2026-12-27 05:00:00", tz = "UTC")
  due <- \(now) newsletter_due_at(store, "reader-1", "UTC", now)
  fail <- function(at, reason = "checks_failed") {
    run_id <- rill_id(at)
    store$memory$agent_runs[[run_id]] <- list(
      run_id = run_id,
      reader_id = "reader-1",
      kind = "newsletter",
      status = "failed",
      terminal_reason = reason,
      requested_at = at,
      terminal_at = at + 60
    )
  }
  hours <- \(count) count * 3600
  testthat::expect_lt(due(sunday), sunday)

  store_save_newsletter_issue(
    store,
    newsletter_test_issue(written_at = sunday - 7 * 86400)
  )
  # Last week's failures are over.
  fail(sunday - hours(100))
  testthat::expect_equal(due(sunday), sunday)

  fail(sunday)
  testthat::expect_equal(due(sunday + hours(1)), sunday + 60 + hours(6))
  fail(sunday + hours(7))
  testthat::expect_equal(due(sunday + hours(8)), sunday + 60 + hours(13))
  fail(sunday + hours(14))
  testthat::expect_equal(due(sunday + hours(15)), sunday + 7 * 86400)
  testthat::expect_equal(due(sunday + 8 * 86400), sunday)
})

testthat::test_that("a missing sign-in isn't tried again until Sunday", {
  store <- newsletter_test_store(count = 0L)
  sunday <- as.POSIXct("2026-12-27 05:00:00", tz = "UTC")
  due_after <- function(reason) {
    store$memory$agent_runs <- list(
      failed = list(
        run_id = "failed",
        reader_id = "reader-1",
        kind = "newsletter",
        status = "failed",
        terminal_reason = reason,
        requested_at = sunday,
        terminal_at = sunday
      )
    )
    newsletter_due_at(store, "reader-1", "UTC", sunday + 3600)
  }

  signed_out <- "agent_error:rill_chatgpt_signed_out"
  testthat::expect_equal(due_after(signed_out), sunday + 7 * 86400)
  testthat::expect_equal(
    due_after("agent_error:httr2_http_401"),
    sunday + 7 * 86400
  )
  testthat::expect_equal(
    due_after("agent_error:httr2_http_503"),
    sunday + 6 * 3600
  )
})

testthat::test_that("an issue is written while nobody has Rill open", {
  store <- newsletter_test_store()
  config <- newsletter_test_config(always_on = TRUE)
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  agents <- newsletter_test_agents()
  local_newsletter_agents(agents)
  now <- Sys.time()
  look <- \() start_due_newsletters(store, config, "schedule", now)

  # First the feeds have to be checked.
  testthat::expect_equal(look(), now + 300)
  testthat::expect_length(agents$log$steps, 0L)

  add_test_feed_check(store, now)
  testthat::expect_equal(look(), now + 3600)
  look()
  wait_until(\() is.null(live_agent_run(store, "reader-1", "newsletter")))
  look()
  testthat::expect_length(
    store_list_newsletter_issues(store, "reader-1"),
    1L
  )
  testthat::expect_identical(agents$log$steps, c("pick", "write", "edit"))
})

testthat::test_that("an overdue issue also waits for Sunday's stories", {
  store <- newsletter_test_store()
  config <- newsletter_test_config(always_on = TRUE)
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  local_newsletter_agents(newsletter_test_agents())
  now <- Sys.time()
  store_save_newsletter_issue(
    store,
    newsletter_test_issue(written_at = now - 30 * 86400)
  )
  start <- function(returning) {
    start_due_newsletter(
      store,
      "reader-1",
      "schedule",
      config,
      returning = returning,
      now = now
    )
  }

  # It was due weeks ago, and Rill last checked the feeds on Saturday.
  sunday <- newsletter_edition(now, newsletter_timezone(config))
  add_test_feed_check(store, sunday - 3600)
  testthat::expect_identical(start(FALSE)$status, "waiting")
  testthat::expect_identical(start(TRUE)$status, "waiting")

  add_test_feed_check(store, now)
  control <- start(FALSE)
  testthat::expect_identical(control$status, "running")
  testthat::expect_null(await_orientation(control)$error)
})

testthat::test_that("nothing is sent for a newsletter that is off", {
  store <- newsletter_test_store()
  config <- newsletter_test_config(always_on = TRUE)
  agents <- newsletter_test_agents()
  local_newsletter_agents(agents)
  add_test_feed_check(store)

  start <- function(config) {
    start_due_newsletter(store, "reader-1", "schedule", config)$status
  }
  testthat::expect_identical(start(config), "off")
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  # Agreeing to one provider isn't agreeing to the next.
  moved <- newsletter_test_config(
    always_on = TRUE,
    base_url = "https://elsewhere.example.com/v1"
  )
  testthat::expect_identical(start(moved), "off")
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  testthat::expect_identical(start(config), "off")
  testthat::expect_length(agents$log$steps, 0L)
})

testthat::test_that("two unopened issues stop it until the Reader is back", {
  store <- newsletter_test_store()
  config <- newsletter_test_config(always_on = TRUE)
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  agents <- newsletter_test_agents()
  local_newsletter_agents(agents)
  add_test_feed_check(store)
  now <- Sys.time()
  start <- function(returning = FALSE) {
    start_due_newsletter(
      store,
      "reader-1",
      "schedule",
      config,
      returning = returning
    )
  }
  add_issue <- function(id, weeks, ...) {
    written_at <- now - weeks * 7 * 86400 - 3 * 86400
    store_save_newsletter_issue(
      store,
      newsletter_test_issue(issue_id = id, written_at = written_at, ...)
    )
  }
  add_issue("older", 3)
  add_issue("newer", 2)
  # A week that gave no issue doesn't count.
  add_issue("skipped", 1, title = NULL, body = NULL, skipped = "Quiet.")
  testthat::expect_identical(newsletter_unopened(store, "reader-1"), TRUE)
  testthat::expect_identical(start()$status, "unopened")

  control <- start(returning = TRUE)
  testthat::expect_identical(control$status, "running")
  ended <- await_orientation(control)
  covered <- difftime(now, ended$issue$covers_from, units = "days")
  testthat::expect_equal(as.numeric(covered), 14, tolerance = 0.01)

  testthat::expect_identical(newsletter_unopened(store, "reader-1"), TRUE)
  store_open_newsletter_issue(store, "reader-1", ended$run$run_id, now)
  testthat::expect_identical(newsletter_unopened(store, "reader-1"), FALSE)
})

testthat::test_that("a run that can't start doesn't stop the schedule", {
  store <- newsletter_test_store(count = 0L)
  config <- newsletter_test_config(always_on = TRUE)
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  now <- Sys.time()
  testthat::local_mocked_bindings(
    newsletter_due_at = \(...) stop("The database is away.")
  )
  testthat::expect_equal(
    start_due_newsletters(store, config, "schedule", now),
    now + 3600
  )
})

testthat::test_that("the schedule runs only where Rill is always on", {
  store <- newsletter_test_store(count = 0L)
  looks <- 0L
  testthat::local_mocked_bindings(
    start_due_newsletters = function(store, config, worker_id, now) {
      looks <<- looks + 1L
      if (looks == 1L) stop("The database is away.") else now
    }
  )
  for (config in list(
    newsletter_test_config(),
    newsletter_test_config(demo_mode = TRUE, always_on = TRUE)
  )) {
    stop_schedule <- schedule_newsletters(store, config, every = 0)
    later::run_now(0.05)
    stop_schedule()
  }
  testthat::expect_identical(looks, 0L)

  config <- newsletter_test_config(always_on = TRUE)
  stop_schedule <- schedule_newsletters(store, config, every = 0)
  withr::defer(stop_schedule())
  for (turn in 1:5) {
    later::run_now(0.05)
  }
  # After an error it waits an hour.
  testthat::expect_identical(looks, 1L)
})
