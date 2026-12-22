# Stands in for the workers that look for Feeds. Each one runs until the test
# calls `answer()`, which gives what `find_feed()` returned or signaled.
local_feed_search_workers <- function(.env = parent.frame()) {
  workers <- list()
  testthat::local_mocked_bindings(
    launch_feed_search = function(address, directory) {
      worker <- new.env()
      worker$address <- address
      worker$running <- TRUE
      worker$killed <- FALSE
      worker$is_alive <- \() worker$running
      worker$get_result <- \() worker$found
      worker$kill <- function() {
        worker$running <- FALSE
        worker$killed <- TRUE
      }
      worker$answer <- function(found) {
        worker$found <- found
        worker$running <- FALSE
      }
      workers[[length(workers) + 1L]] <<- worker
      worker
    },
    .env = .env
  )
  \() workers
}
