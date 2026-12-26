testthat::test_that("scans shows where a run got stuck", {
  testthat::skip_if_not_installed("scans")
  stuck <- reading_eval_outcomes()[["stuck-orientation"]]$chat
  # Typed Deputy records the third refusal before stopping the loop.
  # The pinned version ends on the third request, with no matching result.
  typed <- "RunEnding" %in% getNamespaceExports("deputy")
  steps <- run_steps(scans::as_trajectory(stuck))$text
  testthat::expect_length(steps, if (typed) 8L else 7L)
  testthat::expect_identical(
    which(startsWith(steps, "Rill refuses submit_orientation")),
    if (typed) c(4L, 6L, 8L) else c(4L, 6L)
  )
  if (typed) {
    testthat::expect_identical(
      run_scan_report("stuck-orientation", scans::as_trajectory(stuck)),
      readLines(testthat::test_path("fixtures", "typed-deputy-scan.txt"))
    )
  } else {
    testthat::expect_snapshot(
      writeLines(run_scan_report(
        "stuck-orientation",
        scans::as_trajectory(stuck)
      ))
    )
  }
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
