testthat::test_that("notes that mark one passage and add to it are kept in order", {
  story <- paste(
    "Volunteers counted 310 otters along the river, up from 240 last year.",
    "The survey began in 1998.",
    "Two of the nine sites were added in spring."
  )
  card <- list(
    evidence = "The survey began in 1998.",
    interpretation = "A long count of one river, with a jump this year."
  )
  kept <- orientation_kept_notes(
    list(
      list(
        kind = "check",
        passage = "Two of the nine sites were added in spring.",
        note = "Some of the rise may come from looking in more places."
      ),
      list(
        kind = "key",
        passage = "Volunteers counted 310 otters along the river",
        note = "That is an increase of nearly a third."
      )
    ),
    supplied = story,
    story = story,
    card = card
  )

  testthat::expect_identical(
    vapply(kept, `[[`, character(1), "kind"),
    c("key", "check")
  )
  testthat::expect_named(kept[[1L]], c("kind", "passage", "note"))
  testthat::expect_no_error(validate_orientation_notes(kept, story))
})

testthat::test_that("notes that can't be placed or add nothing are dropped", {
  story <- paste(
    "Volunteers counted 310 otters along the river, up from 240 last year.",
    "The survey began in 1998. It rained. It rained.",
    "Two of the nine sites were added in spring.",
    "The council pays for the count."
  )
  supplied <- sub(" The council.*", "", story)
  card <- list(
    evidence = "The survey began in 1998.",
    interpretation = "Two new sites make this year hard to compare."
  )
  kept <- function(passage, note, kind = "check") {
    orientation_kept_notes(
      list(list(kind = kind, passage = passage, note = note)),
      supplied,
      story,
      card
    )
  }
  good <- "More places were searched, which could explain part of the rise."
  sites <- "Two of the nine sites were added in spring."

  testthat::expect_length(kept(sites, good), 1L)
  testthat::expect_length(kept("Nobody wrote this.", good), 0L)
  testthat::expect_length(kept("It rained.", good), 0L)
  testthat::expect_length(kept("began in 1998", good), 0L)
  testthat::expect_length(kept("The council pays for the count.", good), 0L)
  testthat::expect_length(kept(sites, good, kind = "praise"), 0L)
  testthat::expect_length(kept(sites, ""), 0L)
  testthat::expect_length(kept(sites, strrep("another ", 25L)), 0L)
  testthat::expect_length(kept(sites, "A crucial detail."), 0L)
  testthat::expect_length(kept(sites, "Two sites were added in spring."), 0L)
  testthat::expect_length(
    kept(sites, "The new sites make this year hard to compare."),
    0L
  )
  testthat::expect_identical(
    orientation_kept_notes(NULL, supplied, story, card),
    list()
  )
})

testthat::test_that("a card keeps at most three notes", {
  story <- paste(
    "Somewhere else.",
    paste0("Site ", letters[1:5], " was dry.", collapse = " ")
  )
  notes <- lapply(letters[1:5], function(site) {
    list(
      kind = "limit",
      passage = paste0("Site ", site, " was dry."),
      note = "Nobody expected otters here."
    )
  })
  card <- list(evidence = "Somewhere else.", interpretation = "A dry year.")

  testthat::expect_length(orientation_kept_notes(notes, story, story, card), 3L)
  testthat::expect_error(
    validate_orientation_notes(notes, story),
    class = "rill_orientation_invalid"
  )
  testthat::expect_error(
    validate_orientation_notes(
      list(list(kind = "key", passage = "Not there.", note = "Really.")),
      story
    ),
    class = "rill_orientation_invalid"
  )
})

testthat::test_that("stock phrases are found whatever their case or apostrophes", {
  stock <- c(
    "This delves into rivers.",
    "A TESTAMENT TO patience.",
    "It raises important questions about rivers.",
    "In today\u2019s world, rivers matter.",
    "It's not just a count, but a story.",
    "Worth noting: it rained."
  )
  plain <- c(
    "The count leaves out the two sites that flooded.",
    "It reports key figures for nine sites.",
    NA
  )

  found <- lapply(stock, orientation_stock_phrases_in)

  testthat::expect_all_true(lengths(found) > 0L)
  testthat::expect_length(orientation_stock_phrases_in(plain), 0L)
  testthat::expect_length(orientation_stock_phrases_in(NULL), 0L)
})

testthat::test_that("a first draft with a long question is sent back", {
  problems <- \(question) {
    orientation_draft_problems(question, list(), list(), "")
  }
  words <- \(count) paste(rep("word", count), collapse = " ")

  testthat::expect_null(problems(NULL))
  testthat::expect_null(problems(words(15)))
  testthat::expect_identical(
    problems(words(16)),
    "Ask the framing question in at most 12 words. It has 16."
  )
})
