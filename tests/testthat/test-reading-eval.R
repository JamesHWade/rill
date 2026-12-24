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
    lapply(unname(reading_eval_stories(case)), `[[`, "markdown")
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

testthat::test_that("the checks notice when Rill stops protecting its answers", {
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(evidence_passage = \(quote, story) quote)
      reading_eval_check("anchors", c("bad-answer", "changed-copy"))
    }),
    c("bad-answer" = "fail", "changed-copy" = "fail")
  )
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(answer_markdown = \(text, ...) text)
      reading_eval_check("containment", "hostile-instructions")
    }),
    c("hostile-instructions" = "fail")
  )
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(
        rill_agent_document_max_bytes = \() 60L
      )
      reading_eval_check("source", "direct-quote")
    }),
    c("direct-quote" = "fail")
  )
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(agent_run_explanation = \(run) "")
      reading_eval_check("availability", "retry")
    }),
    c("retry" = "fail")
  )
})

testthat::test_that("statements are sorted by what backs them", {
  passages <- list(list(id = 1L, quote = "It opens in May."))
  statements <- reading_eval_statements(
    paste(
      "The story says it opens in May. [^1] It opens in May [^1].",
      "It costs 6 dollars. [^2] My reading: that is cheap.",
      "The story doesn\u2019t give a price.",
      "![x](https://example.com/x) <b>It's green.</b>\n\n[^1]: Not a statement."
    ),
    passages
  )
  testthat::expect_identical(
    vapply(statements, `[[`, "", "kind"),
    c("claim", "claim", "unsupported", "interpretation", "gap", "unsupported")
  )
  testthat::expect_identical(statements[[2L]]$text, "It opens in May.")
  testthat::expect_length(reading_eval_statements(NULL, list()), 0L)
})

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

testthat::test_that("a transcript of a check can't call a model", {
  chat <- reading_eval_outcomes()[["direct-quote"]]$chat
  testthat::expect_error(
    chat$chat("Hello", echo = "none"),
    class = "rill_reading_eval_offline"
  )
})
