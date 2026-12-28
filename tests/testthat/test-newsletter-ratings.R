testthat::test_that("an issue can be rated, changed and withdrawn", {
  for (backend in c("memory", "postgres")) {
    expect_newsletter_rating_contract(newsletter_test_store(
      backend,
      count = 0L
    ))
  }
})

testthat::test_that("changing a rating keeps the Reader's reasons and comment", {
  store <- newsletter_test_store(count = 0L)
  issue <- newsletter_test_issue()
  newsletter_rate(store, "reader-1", issue, "helpful")
  saved <- newsletter_ratings(store, "reader-1")[[1L]]
  feedback_save(
    store,
    "reader-1",
    saved[c("target_id", "snapshot")],
    "helpful",
    reasons = "clarity",
    comment = "Goats."
  )

  newsletter_rate(store, "reader-1", issue, "not_helpful")
  saved <- newsletter_ratings(store, "reader-1")[[1L]]
  testthat::expect_identical(saved$rating, "not_helpful")
  testthat::expect_identical(saved$comment, "Goats.")
  testthat::expect_identical(unlist(saved$reasons), "clarity")
})

testthat::test_that("the latest rating of each writer counts", {
  store <- newsletter_test_store(count = 0L)
  # Each rating is a minute newer than the ones before it.
  rate <- function(id, style, rating) {
    issue <- newsletter_test_issue(issue_id = id, style = style)
    older <- lapply(
      store$memory$reader_feedback[["reader-1"]],
      function(record) {
        updated_at <- as.POSIXct(record$updated_at, tz = "UTC") - 60
        record$updated_at <- format(updated_at, tz = "UTC", usetz = TRUE)
        record
      }
    )
    store$memory$reader_feedback[["reader-1"]] <- older
    newsletter_rate(store, "reader-1", issue, rating)
  }
  rate("a", "levine", "helpful")
  rate("b", "cowen", "helpful")
  rate("c", "levine", "not_helpful")

  ratings <- newsletter_style_ratings(newsletter_ratings(store, "reader-1"))
  testthat::expect_identical(
    ratings,
    c(levine = "not_helpful", cowen = "helpful")
  )
  testthat::expect_length(newsletter_style_ratings(list()), 0L)
})

testthat::test_that("ratings change how soon a writer returns", {
  gaps <- function(style, ratings, weeks = 48L) {
    issues <- list()
    for (week in seq_len(weeks)) {
      following <- newsletter_next_style(issues, ratings)
      issues <- c(list(list(style = following)), issues)
    }
    used <- rev(vapply(issues, `[[`, "", "style"))
    testthat::expect_setequal(used, names(newsletter_styles()))
    diff(which(used == style))
  }

  testthat::expect_all_equal(gaps("levine", character()), 6L)
  testthat::expect_in(gaps("levine", c(levine = "helpful")), 3:4)
  testthat::expect_in(gaps("levine", c(levine = "not_helpful")), 9:12)
  # Liking them all is the same as liking none.
  everyone <- stats::setNames(
    rep("helpful", length(newsletter_styles())),
    names(newsletter_styles())
  )
  testthat::expect_all_equal(gaps("levine", everyone), 6L)
})

testthat::test_that("the page says when the writer will really return", {
  issues <- list(list(style = "levine"))
  text <- function(rating, ratings = character()) {
    turns <- newsletter_turns("levine", issues, ratings)
    newsletter_turn_text("Matt Levine", turns, rating)
  }
  others <- setdiff(names(newsletter_styles()), "levine")
  liked <- stats::setNames(rep("helpful", length(others)), others)

  testthat::expect_identical(
    c(
      text("helpful"),
      text("not_helpful"),
      text("helpful", liked),
      text("helpful", c(levine = "not_helpful"))
    ),
    c(
      "Matt Levine will be back in about three weeks instead of six.",
      "Matt Levine will sit out the next round.",
      "Matt Levine will be back in about six weeks instead of eleven.",
      "Matt Levine will be back in about three weeks instead of six."
    )
  )
  testthat::expect_identical(
    newsletter_turn_text(
      "Matt Levine",
      c(unrated = 2, helpful = 1, not_helpful = 2),
      "helpful"
    ),
    "Matt Levine will be back next week."
  )
  testthat::expect_identical(
    newsletter_turn_text(
      "Matt Levine",
      c(unrated = 2, helpful = 1, not_helpful = 2),
      "not_helpful"
    ),
    "Matt Levine will be back in about two weeks."
  )
})

testthat::test_that("the page counts turns the way the next issue does", {
  config <- newsletter_server_config()
  store <- newsletter_test_store()
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  now <- Sys.time()
  styles <- names(newsletter_styles())
  for (week in seq_along(styles)) {
    quiet <- if (week > 1L) list(title = NULL, body = NULL, skipped = "Quiet.")
    issue <- newsletter_test_issue(
      issue_id = paste0("issue-", week),
      style = styles[[week]],
      written_at = now - (length(styles) - week) * 7 * 86400
    )
    store_save_newsletter_issue(store, utils::modifyList(issue, as.list(quiet)))
  }
  issues <- store_list_newsletter_issues(store, "reader-1")
  testthat::expect_identical(newsletter_next_style(issues), "levine")

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    testthat::expect_match(
      newsletter_page_html(output),
      "Matt Levine will be back next week."
    )
  })
})

testthat::test_that("recent ratings go along when stories are picked", {
  store <- newsletter_test_store()
  agents <- newsletter_test_agents()
  newsletter_rate(store, "reader-1", newsletter_test_issue(), "helpful")
  saved <- newsletter_ratings(store, "reader-1")[[1L]]
  feedback_save(
    store,
    "reader-1",
    saved[c("target_id", "snapshot")],
    "helpful",
    comment = "Private words"
  )

  control <- write_test_newsletter(store, agents)
  wait_until(control$live$ended)

  testthat::expect_match(
    agents$log$prompts[[1L]],
    paste0(
      '{"less_like":[],"more_like":[{"stories":["Story 1"],',
      '"title":"The goat had receipts"}]}'
    ),
    fixed = TRUE
  )
  testthat::expect_no_match(
    paste(agents$log$prompts, collapse = " "),
    "Private words"
  )
  # The writer and the editor work from the stories.
  testthat::expect_no_match(
    paste(agents$log$prompts[-1L], collapse = " "),
    "more_like"
  )
  run <- store_get_latest_agent_run(store, "reader-1", "newsletter")
  testthat::expect_identical(
    as.character(unlist(run$pinned_inputs$reader_ratings)),
    saved$target_id
  )
})

testthat::test_that("an issue starts after one rating, or several", {
  for (backend in c("memory", "postgres")) {
    for (count in 1:2) {
      store <- newsletter_test_store(backend)
      for (id in paste0("issue-", seq_len(count))) {
        issue <- newsletter_test_issue(issue_id = id)
        newsletter_rate(store, "reader-1", issue, "helpful")
      }
      ended <- await_orientation(write_test_newsletter(store))
      testthat::expect_null(ended$error)
      testthat::expect_length(ended$run$pinned_inputs$reader_ratings, count)
    }
  }
})

testthat::test_that("without recent ratings the request is as it was", {
  store <- newsletter_test_store(count = 0L)
  stories <- list(list(title = "Story", site = "Rill", words = 200))
  newsletter_rate(store, "reader-1", newsletter_test_issue(), "helpful")
  records <- newsletter_ratings(store, "reader-1")

  testthat::expect_null(newsletter_steering(list()))
  testthat::expect_null(newsletter_steering(records, Sys.time() + 61 * 86400))
  testthat::expect_identical(
    newsletter_pick_prompt(stories, "The form", NULL),
    "<titles>\n1. Story (Rill, 200 words)\n</titles>\n\nThe form"
  )
})

testthat::test_that("the question says what a tap does and who will see it", {
  issue <- newsletter_test_issue()
  page <- function(consent, rating = NULL) {
    state <- newsletter_rating_state(list(), issue, list(issue))
    state$rating <- rating
    as.character(newsletter_rating_ui(issue, state, consent))
  }
  consent <- newsletter_destination_state(
    newsletter_test_store(count = 0L),
    "reader-1",
    newsletter_test_config()
  )
  consent$status <- "on"
  html <- page(consent)
  testthat::expect_match(html, "how soon Matt Levine\u2019s turn comes round")
  testthat::expect_match(
    html,
    paste("it tells", consent$destination$name, "your choice and the titles")
  )
  testthat::expect_match(html, 'data-issue-id="issue-1"', fixed = TRUE)
  testthat::expect_match(html, 'data-rating=""', fixed = TRUE)
  testthat::expect_match(page(consent, "helpful"), 'aria-pressed="true"')

  consent$destination$kind <- "installation"
  testthat::expect_match(page(consent), "Rill also uses your choice")
  consent$status <- "off"
  testthat::expect_match(page(consent), "counts if you turn it back on")
  consent$status <- "unavailable"
  testthat::expect_match(page(consent), "sends nothing")
})

testthat::test_that("a saved rating keeps a readable copy of the issue", {
  store <- newsletter_test_store(count = 0L)
  newsletter_rate(store, "reader-1", newsletter_test_issue(), "helpful")
  records <- store_list_reader_feedback(store, "reader-1")
  record <- records[[1L]]

  choice <- as.character(feedback_saved_choices(records)[[1L]])
  testthat::expect_match(choice, "The goat had receipts")
  testthat::expect_match(choice, "Newsletter \u00b7 More like this")
  dialog <- as.character(feedback_dialog(
    record[c("target_id", "snapshot")],
    record
  ))
  testthat::expect_match(dialog, "A goat ate 41 ledgers")
  testthat::expect_no_match(dialog, "(S1)", fixed = TRUE)
  testthat::expect_match(dialog, "Story 1")
  testthat::expect_match(dialog, "how soon this writer's turn comes")
  testthat::expect_identical(
    reader_feedback_samples(records)$kind,
    "newsletter"
  )
})

testthat::test_that("the page saves a rating, and shows it after a redraw", {
  config <- newsletter_server_config()
  store <- newsletter_test_store()
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  store_save_newsletter_issue(store, newsletter_test_issue())
  rating <- \() newsletter_ratings(store, "reader-1")[[1L]]$rating

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    testthat::expect_match(newsletter_page_html(output), 'data-rating=""')

    session$setInputs(
      rate_issue = list(issue_id = "issue-1", rating = "helpful")
    )
    testthat::expect_identical(rating(), "helpful")
    session$setInputs(rate_issue = list(issue_id = "other", rating = NULL))
    testthat::expect_identical(rating(), "helpful")
    testthat::expect_match(
      newsletter_page_html(output),
      'data-rating="helpful"'
    )

    testthat::local_mocked_bindings(
      newsletter_rate = \(...) stop("The database is away.")
    )
    session$setInputs(
      rate_issue = list(issue_id = "issue-1", rating = "not_helpful")
    )
    testthat::expect_match(
      newsletter_page_html(output),
      'data-rating="helpful"'
    )
  })
})
