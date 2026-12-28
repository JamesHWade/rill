testthat::test_that("an issue's links open its stories, and only those", {
  issue <- newsletter_test_issue(
    body = paste(
      "A goat [ate 41 *ledgers*](S1), says [a stranger](S7).^1^",
      "\n\n---\n\n1. <script>alert(1)</script> [Click](javascript:alert)"
    )
  )
  html <- as.character(newsletter_body_html(issue))

  testthat::expect_match(
    html,
    'data-entry-id="story-1" data-document-id="document-1"',
    fixed = TRUE
  )
  testthat::expect_match(html, 'href="https://example.com/1"', fixed = TRUE)
  testthat::expect_match(html, "ate 41 <em>ledgers</em></a>", fixed = TRUE)
  testthat::expect_match(html, "<span>a stranger</span>", fixed = TRUE)
  testthat::expect_match(html, "<sup>1</sup>", fixed = TRUE)
  testthat::expect_no_match(html, "script|newsletter.invalid|S7")

  issue$sources[[1L]]$document_id <- NULL
  gone <- as.character(newsletter_body_html(issue))
  testthat::expect_no_match(gone, "data-entry-id")
  testthat::expect_match(gone, 'href="https://example.com/1"', fixed = TRUE)
})

testthat::test_that("a source without a web address isn't a link", {
  source <- list(url = "javascript:alert(1)", entry_id = "story-1")
  testthat::expect_null(newsletter_link_attributes(source))
  testthat::expect_null(newsletter_link_attributes(NULL))
})

testthat::test_that("an issue says who wrote it and who didn't", {
  written_at <- as.POSIXct("2024-03-03 04:30:00", tz = "UTC")
  html <- render_newsletter(
    newsletter_test_state(
      issue = newsletter_test_issue(written_at = written_at),
      issues = list(
        newsletter_test_issue(written_at = written_at),
        newsletter_test_issue(
          issue_id = "issue-0",
          title = "An earlier one",
          style = "cowen",
          written_at = written_at - 7 * 86400
        )
      )
    ),
    timezone = "America/Detroit",
    next_at = as.POSIXct("2024-03-10 10:00:00", tz = "UTC")
  )

  testthat::expect_match(html, "Saturday, March 2, 2024", fixed = TRUE)
  testthat::expect_match(html, "In the manner of Matt Levine", fixed = TRUE)
  testthat::expect_match(
    html,
    "Written by gpt-test from 1 of the 6 stories that came in after",
    fixed = TRUE
  )
  testthat::expect_match(html, "Matt Levine had nothing to do with it")
  testthat::expect_match(html, "The next issue is due Sunday, March 10, 2024.")
  testthat::expect_match(html, 'data-issue-id="issue-0"', fixed = TRUE)
  testthat::expect_match(html, "Tyler Cowen", fixed = TRUE)
})

testthat::test_that("the page says when Rill writes without being open", {
  page <- function(status, always_on, issue = NULL) {
    state <- newsletter_test_state(status, issue = issue)
    state$destination$always_on <- always_on
    render_newsletter(
      state,
      next_at = as.POSIXct("2024-03-10 10:00:00", tz = "UTC")
    )
  }
  issue <- newsletter_test_issue()
  promise <- "whether or not"

  testthat::expect_match(
    page("on", TRUE, issue),
    "due Sunday, March 10, 2024, whether or not Rill is open."
  )
  testthat::expect_match(
    page("unconfirmed", TRUE),
    "writes early on Sunday, whether or not you have it open."
  )
  testthat::expect_no_match(page("on", FALSE, issue), promise)
  testthat::expect_no_match(page("unconfirmed", FALSE), promise)
})

testthat::test_that("the invitation says what is sent, and to whom", {
  html <- render_newsletter(newsletter_test_state("unconfirmed"))

  testthat::expect_match(html, "Goes to OpenAI", fixed = TRUE)
  testthat::expect_match(html, "Endpoint <code>https://", fixed = TRUE)
  testthat::expect_match(html, "every story that came in, up to 600")
  testthat::expect_match(html, "the text of up to 14 that OpenAI picks")
  testthat::expect_match(html, "https://provider.example/privacy", fixed = TRUE)
  testthat::expect_match(html, 'id="newsletter_start"', fixed = TRUE)

  missing <- render_newsletter(
    newsletter_test_state("unconfigured", missing = "RILL_AGENT_POLICY_URL")
  )
  testthat::expect_match(missing, "Set RILL_AGENT_POLICY_URL to OpenAI")
  testthat::expect_no_match(missing, "newsletter_start")
})

testthat::test_that("each state offers what the Reader can do next", {
  issue <- newsletter_test_issue()
  page <- function(status = "on", ..., step = NULL, problem = NULL) {
    render_newsletter(
      newsletter_test_state(status, problem = problem, ...),
      step = step
    )
  }
  problem <- \(kind) list(kind = kind, message = "Here is why.")

  testthat::expect_match(page(step = "write"), "Writing from the stories")
  testthat::expect_match(page(), "Write one now")
  testthat::expect_match(page(problem = problem("quiet")), "Check again")
  testthat::expect_match(
    page(problem = problem("skipped"), issue = issue),
    "no new issue this week.*Here is why.*Try another writer.*goat"
  )
  testthat::expect_match(
    page(problem = problem("failed"), issue = issue),
    "Here is why.*Try again.*goat"
  )
  testthat::expect_match(
    page(step = "edit", issue = issue),
    "writing a new issue.*Checking the draft.*goat"
  )
  testthat::expect_match(page("off", issue = issue), "Turn it on again")
  testthat::expect_match(
    page("unavailable", issue = issue),
    "This is a sample"
  )
})

testthat::test_that("Settings turn the newsletter off, and send setup to its page", {
  settings <- function(...) {
    ui <- newsletter_destination_settings_ui(
      newsletter_test_state(...)$destination
    )
    as.character(htmltools::renderTags(ui)$html)
  }

  testthat::expect_match(settings("on"), 'id="newsletter_disable"')
  testthat::expect_match(settings("on"), "outside this installation")
  testthat::expect_match(settings("off"), "rillShowNewsletter()", fixed = TRUE)
  testthat::expect_match(settings("unconfirmed"), "Set up the newsletter")
  testthat::expect_match(
    settings("unconfigured", missing = "RILL_AGENT_BASE_URL"),
    "Endpoint needed"
  )
  testthat::expect_match(settings("unavailable"), "Nothing is sent to a model")
})

testthat::test_that("the demo's issue passes the checks for a real one", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader-1"))
  check <- newsletter_check(
    sample_newsletter_text(),
    sample_newsletter_sources(store, "reader-1")
  )
  testthat::expect_identical(check, list(errors = NULL, warnings = NULL))

  issue <- sample_newsletter_issue(store, "reader-1")
  testthat::expect_identical(
    unique(vapply(issue$sources, `[[`, "", "entry_id")),
    paste0("sample-entry-", c(1, 5, 2, 3, 4, 6))
  )
})
