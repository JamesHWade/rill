expect_newsletter_store_contract <- function(store) {
  now <- as.POSIXct("2026-12-27 15:00:00", tz = "UTC")
  store_save_newsletter_issue(store, newsletter_test_issue(written_at = now))
  store_save_newsletter_issue(
    store,
    newsletter_test_issue(
      issue_id = "issue-2",
      written_at = now + 60,
      title = NULL,
      body = NULL,
      sources = NULL,
      skipped = "Nothing stood out."
    )
  )

  issues <- store_list_newsletter_issues(store, "reader-1")
  testthat::expect_identical(
    vapply(issues, `[[`, "", "issue_id"),
    c("issue-2", "issue-1")
  )
  testthat::expect_identical(issues[[1L]]$skipped, "Nothing stood out.")
  testthat::expect_null(issues[[2L]]$body)
  testthat::expect_length(
    store_list_newsletter_issues(store, "reader-1", limit = 1L),
    1L
  )
  testthat::expect_length(store_list_newsletter_issues(store, "reader-2"), 0L)

  issue <- store_get_newsletter_issue(store, "reader-1", "issue-1")
  testthat::expect_identical(issue$body, "A goat [ate 41 ledgers](S1).")
  testthat::expect_identical(issue$sources[[1L]]$entry_id, "story-1")
  testthat::expect_equal(issue$written_at, now)
  testthat::expect_null(issue$opened_at)
  testthat::expect_null(store_get_newsletter_issue(
    store,
    "reader-2",
    "issue-1"
  ))

  store_open_newsletter_issue(store, "reader-1", "issue-1", now + 5)
  store_open_newsletter_issue(store, "reader-1", "issue-1", now + 500)
  issue <- store_get_newsletter_issue(store, "reader-1", "issue-1")
  testthat::expect_equal(issue$opened_at, now + 5)
}

testthat::test_that("memory keeps newsletter issues", {
  expect_newsletter_store_contract(newsletter_test_store(count = 0L))
})

testthat::test_that("PostgreSQL keeps newsletter issues", {
  expect_newsletter_store_contract(
    newsletter_test_store("postgres", count = 0L)
  )
})

testthat::test_that("the newsletter is off until the Reader agrees", {
  store <- newsletter_test_store(count = 0L)
  config <- newsletter_test_config()
  status <- \(config) {
    newsletter_destination_state(store, "reader-1", config)$status
  }

  testthat::expect_identical(status(config), "unconfirmed")
  testthat::expect_identical(
    status(newsletter_test_config("ollama/llama3.3")),
    "unconfirmed"
  )
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  testthat::expect_identical(status(config), "on")
  testthat::expect_identical(
    status(newsletter_test_config(base_url = "https://gateway.example/v1")),
    "unconfirmed"
  )
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  testthat::expect_identical(status(config), "off")
})

testthat::test_that("the newsletter can't start without a policy or in the demo", {
  store <- newsletter_test_store(count = 0L)
  missing <- newsletter_test_config(policy_url = "")
  demo <- newsletter_test_config(demo_mode = TRUE)

  testthat::expect_identical(
    newsletter_destination_state(store, "reader-1", missing)$missing,
    "RILL_AGENT_POLICY_URL"
  )
  testthat::expect_error(
    set_newsletter_enabled(store, "reader-1", TRUE, missing),
    class = "rill_newsletter_unconfigured"
  )
  testthat::expect_error(
    set_newsletter_enabled(store, "reader-1", TRUE, demo),
    class = "rill_newsletter_unavailable"
  )
})

testthat::test_that("an edition is due on Sunday morning where the Reader is", {
  next_edition <- function(written_at, timezone = "America/Detroit") {
    edition <- newsletter_next_edition(
      as.POSIXct(written_at, tz = timezone),
      timezone
    )
    format(edition, "%Y-%m-%d %H:%M %Z")
  }

  # Written on a Tuesday, a Thursday, and the Sunday before.
  testthat::expect_identical(
    next_edition("2026-12-22 09:00"),
    "2026-12-27 05:00 EST"
  )
  testthat::expect_identical(
    next_edition("2026-12-24 09:00"),
    "2027-01-03 05:00 EST"
  )
  testthat::expect_identical(
    next_edition("2026-12-20 05:01"),
    "2026-12-27 05:00 EST"
  )
  # The clocks change on March 14.
  testthat::expect_identical(
    next_edition("2027-03-07 05:01"),
    "2027-03-14 05:00 EDT"
  )
})

testthat::test_that("a failed attempt waits before Rill tries again", {
  store <- newsletter_test_store(count = 0L)
  due <- \() newsletter_due_at(store, "reader-1", "UTC")
  testthat::expect_lt(due(), Sys.time())

  written_at <- as.POSIXct("2026-12-20 09:00:00", tz = "UTC")
  store_save_newsletter_issue(
    store,
    newsletter_test_issue(written_at = written_at)
  )
  sunday <- as.POSIXct("2026-12-27 05:00:00", tz = "UTC")
  testthat::expect_equal(due(), sunday)

  store$memory$agent_runs$failed <- list(
    run_id = "failed",
    reader_id = "reader-1",
    kind = "newsletter",
    status = "failed",
    requested_at = sunday,
    terminal_at = sunday + 60
  )
  testthat::expect_equal(due(), sunday + 60 + 6 * 3600)
})

testthat::test_that("styles take turns", {
  issues <- \(...) lapply(c(...), \(style) list(style = style))

  testthat::expect_identical(newsletter_next_style(list()), "levine")
  testthat::expect_identical(newsletter_next_style(issues("levine")), "cowen")
  testthat::expect_identical(
    newsletter_next_style(issues(rev(names(newsletter_styles())))),
    "levine"
  )
  testthat::expect_identical(
    newsletter_next_style(issues(
      "levine",
      "thompson",
      "johngreen",
      "collison",
      "hankgreen",
      "cowen",
      "levine"
    )),
    "cowen"
  )
})

testthat::test_that("an issue covers the week, less what the last one covered", {
  now <- as.POSIXct("2026-12-27 05:00:00", tz = "UTC")
  issue <- \(days, ...) list(written_at = now - days * 86400, ...)

  testthat::expect_equal(newsletter_covers_from(list(), now), now - 7 * 86400)
  testthat::expect_equal(
    newsletter_covers_from(list(issue(4)), now),
    now - 4 * 86400
  )
  testthat::expect_equal(
    newsletter_covers_from(list(issue(20)), now),
    now - 7 * 86400
  )
  testthat::expect_equal(
    newsletter_covers_from(list(issue(1, skipped = "Weak."), issue(5)), now),
    now - 5 * 86400
  )
})

expect_newsletter_stories_contract <- function(store) {
  now <- Sys.time()
  add_newsletter_test_story(store, 1L, now - 3600)
  add_newsletter_test_story(store, 2L, now - 9 * 86400)
  add_newsletter_test_story(store, 3L, now - 7200, words = 20L)
  add_newsletter_test_story(store, 4L, now - 1800)
  store_mark_opened(store, "reader-1", "story-1")

  stories <- newsletter_stories(store, "reader-1", now - 7 * 86400)

  testthat::expect_identical(
    vapply(stories, `[[`, "", "entry_id"),
    c("story-4", "story-1")
  )
  testthat::expect_identical(stories[[1L]]$title, "Story 4")
  testthat::expect_identical(stories[[1L]]$url, "https://example.com/4")
  testthat::expect_gt(stories[[1L]]$words, 200L)
}

testthat::test_that("memory finds the week's stories, read or not", {
  expect_newsletter_stories_contract(newsletter_test_store(count = 0L))
})

testthat::test_that("PostgreSQL finds the week's stories, read or not", {
  expect_newsletter_stories_contract(
    newsletter_test_store("postgres", count = 0L)
  )
})
