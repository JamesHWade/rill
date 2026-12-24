# Running every case takes a few seconds, so tests that only read the outcomes
# share one run.
reading_eval_cache <- new.env(parent = emptyenv())

reading_eval_outcomes <- function() {
  testthat::skip_if_not_installed("httpuv")
  reading_eval_cache$outcomes <- reading_eval_cache$outcomes %||%
    run_reading_eval()
  reading_eval_cache$outcomes
}

# The result of one check for each of some cases, run now.
reading_eval_check <- function(dimension, cases) {
  testthat::skip_if_not_installed("httpuv")
  suite <- reading_eval_suite()
  suite$cases <- suite$cases[cases]
  vapply(
    run_reading_eval(suite),
    \(outcome) outcome$dimensions[[dimension]]$result,
    ""
  )
}
