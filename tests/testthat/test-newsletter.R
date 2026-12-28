testthat::test_that("memory keeps newsletter issues", {
  expect_newsletter_store_contract(newsletter_test_store(count = 0L))
})

testthat::test_that("PostgreSQL keeps newsletter issues", {
  expect_newsletter_store_contract(
    newsletter_test_store("postgres", count = 0L)
  )
})

testthat::test_that("memory keeps an issue's sources after archiving", {
  expect_newsletter_pin_contract(newsletter_test_store())
})

testthat::test_that("PostgreSQL keeps an issue's sources after archiving", {
  expect_newsletter_pin_contract(newsletter_test_store("postgres"))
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

testthat::test_that("an issue covers what came in since the last one", {
  now <- as.POSIXct("2026-12-27 05:00:00", tz = "UTC")
  issue <- function(days, ...) {
    covers_to <- now - days * 86400
    list(covers_to = covers_to, written_at = covers_to + 300, ...)
  }
  days <- function(...) {
    from <- newsletter_covers_from(list(...), now)
    as.numeric(difftime(now, from, units = "days"))
  }

  testthat::expect_equal(days(), 7)
  testthat::expect_equal(days(issue(4)), 4)
  testthat::expect_equal(days(issue(7.2)), 7.2)
  testthat::expect_equal(days(issue(20)), 14)
  testthat::expect_equal(days(issue(1, skipped = "Weak."), issue(5)), 5)
})

testthat::test_that("memory finds the week's stories, read or not", {
  expect_newsletter_stories_contract(newsletter_test_store(count = 0L))
})

testthat::test_that("PostgreSQL finds the week's stories, read or not", {
  expect_newsletter_stories_contract(
    newsletter_test_store("postgres", count = 0L)
  )
})
