testthat::test_that("scans shows where a run got stuck", {
  testthat::skip_if_not_installed("scans")
  stuck <- reading_eval_outcomes()[["stuck-orientation"]]$chat
  testthat::expect_snapshot(
    writeLines(run_scan_report(
      "stuck-orientation",
      scans::as_trajectory(stuck)
    ))
  )
})

testthat::test_that("a run that called nothing says so", {
  testthat::skip_if_not_installed("scans")
  bundle <- scans::as_trajectory(list(
    ellmer::UserTurn("Hello"),
    ellmer::AssistantTurn("Hello to you")
  ))
  testthat::expect_identical(
    run_scan_report("a greeting", bundle)[1:2],
    c("What happened in a greeting:", "The model called nothing.")
  )
})
