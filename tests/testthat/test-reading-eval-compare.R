testthat::test_that("a comparison shows what got worse before any totals", {
  case <- function(id, result, ..., input = "same", control = FALSE) {
    checks <- list(anchors = "pass", ...)
    checks$anchors <- result
    list(
      case_id = id,
      control = control,
      input_hash = input,
      output_hash = paste(id, result),
      verdict = result,
      dimensions = lapply(checks, \(result) {
        list(result = result, detail = if (result == "pass") "" else "Why.")
      })
    )
  }
  before <- list(
    ref = "one",
    cases = list(
      case("steady", "pass"),
      case("broken", "pass", support = "fail"),
      case("fixed", "fail"),
      case("unclear", "pass"),
      case("edited", "pass"),
      case("dropped", "pass"),
      case("bad", "fail", control = TRUE)
    )
  )
  after <- list(
    ref = "two",
    cases = list(
      case("bad", "pass", control = TRUE),
      case("new", "pass"),
      case("edited", "pass", input = "other"),
      case("unclear", "unknown"),
      case("fixed", "pass"),
      case("broken", "fail", support = "pass"),
      case("steady", "pass")
    )
  )
  comparison <- compare_reading_eval(before, after)
  changes <- vapply(comparison$cases, `[[`, "", "change")
  names(changes) <- vapply(comparison$cases, `[[`, "", "case_id")
  testthat::expect_identical(
    changes[order(names(changes))],
    c(
      bad = "worse",
      broken = "worse",
      dropped = "not compared",
      edited = "not compared",
      fixed = "better",
      new = "not compared",
      steady = "same",
      unclear = "worse"
    )
  )
  testthat::expect_snapshot(
    cat(reading_eval_comparison_report(comparison), sep = "\n")
  )
  testthat::expect_error(
    compare_reading_eval(before, list(cases = list())),
    class = "rill_reading_eval_record_invalid"
  )
})

testthat::test_that("a saved record compares cleanly with the run it came from", {
  record <- reading_eval_record(
    reading_eval_outcomes(),
    reading_eval_suite(),
    ref = "now"
  )
  directory <- write_reading_eval(record, withr::local_tempdir())
  saved <- jsonlite::fromJSON(
    file.path(directory, "results.json"),
    simplifyVector = FALSE
  )
  comparison <- compare_reading_eval(saved, record)
  testthat::expect_all_equal(
    vapply(comparison$cases, `[[`, "", "change"),
    "same"
  )
  testthat::expect_all_equal(
    vapply(comparison$cases, `[[`, NA, "answer_changed"),
    FALSE
  )
})
