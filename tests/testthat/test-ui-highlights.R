testthat::test_that("a changed story counts the highlights it no longer has", {
  highlight <- function(id, minutes) {
    list(
      highlight_id = id,
      updated_at = as.POSIXct("2026-12-27", tz = "UTC") + minutes * 60
    )
  }
  says <- function(missing, total) {
    html <- as.character(changed_highlights_ui("story-1", missing, total))
    gsub("\\s+", " ", gsub("<[^>]+>", "", html))
  }
  missing <- list(highlight("first", 1), highlight("last", 2))

  testthat::expect_null(changed_highlights_ui("story-1", list(), 2L))
  testthat::expect_match(says(missing[1L], 1L), "Your highlight isn't in")
  testthat::expect_match(says(missing[1L], 3L), "One of your highlights isn't")
  testthat::expect_match(says(missing, 3L), "2 of your highlights aren't in")
  testthat::expect_match(says(missing, 2L), "Your highlights aren't in the new")
  # It opens the copy the Reader marked last.
  testthat::expect_match(
    as.character(changed_highlights_ui("story-1", missing, 2L)),
    'data-highlight-id="last"',
    fixed = TRUE
  )
})

testthat::test_that("the menu on a selection starts with the Reader's own marks", {
  menu <- htmltools::tagQuery(passage_actions_ui())$find("button")
  labels <- vapply(
    unname(menu$selectedTags()),
    \(button) button$attribs$`aria-label`,
    character(1)
  )
  testthat::expect_identical(
    labels,
    c("Highlight", "Add a note", "Explain", "Ask about this\u2026")
  )
})
