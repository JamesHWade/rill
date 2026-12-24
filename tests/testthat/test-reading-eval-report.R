testthat::test_that("a control that passes is a surprise", {
  case <- \(id, verdict, control) {
    list(case_id = id, verdict = verdict, control = control)
  }
  testthat::expect_identical(
    reading_eval_surprises(list(
      cases = list(
        case("good", "pass", FALSE),
        case("open", "unknown", FALSE),
        case("caught", "fail", TRUE),
        case("broken", "fail", FALSE),
        case("missed", "pass", TRUE)
      )
    )),
    c("broken", "missed")
  )
})

testthat::test_that("a vitals log keeps each result with the run behind it", {
  testthat::skip_if_not_installed("vitals", "0.3.0")
  outcomes <- reading_eval_outcomes()
  task <- reading_eval_task(outcomes)
  testthat::expect_identical(
    task$metrics,
    c(passed = 11, failed = 1, unknown = 1)
  )

  path <- task$log(dir = withr::local_tempdir())
  log <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  ids <- vapply(log$samples, `[[`, "", "id")
  testthat::expect_setequal(ids, names(outcomes))
  stuck <- log$samples[[match("stuck-orientation", ids)]]
  calls <- unlist(lapply(stuck$messages, `[[`, "tool_calls"), recursive = FALSE)
  testthat::expect_identical(
    vapply(calls, `[[`, "", "function"),
    c("read_orientation_candidates", rep("submit_orientation", 3L))
  )
  scored <- jsonlite::fromJSON(
    task$get_samples()$scorer_metadata[[match("bad-answer", names(outcomes))]],
    simplifyVector = FALSE
  )
  testthat::expect_identical(scored$verdict, "fail")
  testthat::expect_identical(scored$checks$support$result, "fail")
})

testthat::test_that("vitals reads a log back as it was written", {
  # Reading a log came to vitals in 0.4.1.
  testthat::skip_if_not_installed("vitals", "0.4.1")
  task <- reading_eval_task(reading_eval_outcomes())
  path <- task$log(dir = withr::local_tempdir())
  written <- task$get_samples()
  read <- vitals::vitals_log_read(
    path,
    solver_chat = reading_eval_offline_chat()
  )
  read <- read[match(written$id, read$id), ]
  testthat::expect_identical(read$score, written$score)
  testthat::expect_identical(read$target, written$target)
  roles <- \(chats) {
    lapply(chats, \(chat) vapply(chat$get_turns(), \(turn) turn@role, ""))
  }
  testthat::expect_identical(
    roles(read$solver_chat),
    roles(written$solver_chat)
  )
})

testthat::test_that("a person's reading counts only for the answer they read", {
  suite <- reading_eval_suite()
  outcomes <- reading_eval_outcomes()["direct-quote"]
  directory <- write_reading_eval(
    reading_eval_record(outcomes, suite),
    withr::local_tempdir()
  )
  path <- file.path(directory, "to-read.csv")
  rows <- utils::read.csv(path)
  testthat::expect_identical(rows$case_id, "direct-quote")
  testthat::expect_error(
    reading_eval_reviews(path),
    class = "rill_reading_eval_review_invalid"
  )

  rows$supported <- "yes"
  rows$reviewer <- "A person"
  rows$note <- ""
  utils::write.csv(rows, path, row.names = FALSE)
  reviews <- reading_eval_reviews(path)
  read <- reading_eval_record(outcomes, suite, reviews = reviews)
  testthat::expect_identical(
    reading_eval_reading(read$cases[[1L]]$claims[[1L]]$review),
    "yes (A person)"
  )
  testthat::expect_identical(nrow(reading_eval_unread(read)), 0L)

  outcomes[[1L]]$output_hash <- "another answer"
  changed <- reading_eval_record(outcomes, suite, reviews = reviews)
  testthat::expect_identical(nrow(reading_eval_unread(changed)), 1L)
})
