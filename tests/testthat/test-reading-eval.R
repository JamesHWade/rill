testthat::test_that("Rill handles every reading case as it should", {
  suite <- reading_eval_suite()
  record <- reading_eval_record(reading_eval_outcomes(), suite)
  testthat::expect_identical(reading_eval_surprises(record), character())
  testthat::expect_snapshot(cat(reading_eval_report(record), sep = "\n"))
})

testthat::test_that("the model gets the whole story, or as much as Rill allows", {
  suite <- reading_eval_suite()
  sent <- vapply(suite$cases, `[[`, "", "sent_hash")
  text <- function(case) {
    stories <- if (identical(case$kind, "question")) {
      utils::tail(case$stories, 1L)
    } else {
      reading_eval_stories(case)
    }
    lapply(unname(stories), `[[`, "markdown")
  }
  whole <- vapply(suite$cases, \(case) reading_eval_text_hash(text(case)), "")
  # The only story longer than Orientation sends in full.
  long <- vapply(
    suite$cases,
    \(case) any(nchar(unlist(text(case))) > 12000L),
    NA
  )
  testthat::expect_identical(
    names(sent)[long],
    c("beyond-inspected", "stuck-orientation")
  )
  testthat::expect_identical(sent[!long], whole[!long])
  testthat::expect_identical(any(sent[long] == whole[long]), FALSE)
})

testthat::test_that("a case can't change without anyone noticing", {
  path <- system.file("evals", "reading-cases.json", package = "rill")
  suite <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  edit <- function(change) {
    changed <- withr::local_tempfile()
    writeLines(
      jsonlite::toJSON(change(suite), auto_unbox = TRUE, null = "null"),
      changed,
      useBytes = TRUE
    )
    reading_eval_suite(changed)
  }
  testthat::expect_error(
    edit(\(suite) {
      suite$cases[[1L]]$question <- "Something else?"
      suite
    }),
    class = "rill_reading_eval_case_changed"
  )
  testthat::expect_error(
    edit(\(suite) {
      suite$documents$ferry$title <- "Another title"
      suite
    }),
    class = "rill_reading_eval_case_changed"
  )
  # Other replies to the same inputs are what a comparison is for.
  other <- edit(\(suite) {
    suite$cases[[1L]]$attempts[[1L]]$replies <- list(list(text = "No idea."))
    suite
  })
  testthat::expect_length(other$cases, length(suite$cases))
})
