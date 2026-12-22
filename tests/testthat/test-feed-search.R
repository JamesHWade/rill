testthat::test_that("a real worker looks for a Feed under the same address checks", {
  job <- start_feed_search("http://127.0.0.1/feed.xml")
  withr::defer(close_feed_search(job))
  testthat::expect_r6_class(job$process, "r_process")
  job$process$wait(30000)
  found <- poll_feed_search(job)
  testthat::expect_s3_class(found, "rill_url_invalid")
  testthat::expect_snapshot(cat(conditionMessage(found)))
  testthat::expect_identical(dir.exists(job$directory), FALSE)
})

testthat::test_that("an address that can't be one starts no worker", {
  workers <- local_feed_search_workers()
  testthat::expect_error(start_feed_search("news"), class = "rill_url_invalid")
  testthat::expect_length(workers(), 0L)
})

testthat::test_that("a choice of Feeds survives the trip from the worker", {
  offered <- data.frame(title = "News", url = "https://example.com/news.xml")
  testthat::local_mocked_bindings(find_feed = function(address) {
    rlang::abort("Several.", class = "rill_feed_choice", feeds = offered)
  })
  found <- unserialize(serialize(search_for_feed("example.com"), NULL))
  testthat::expect_s3_class(found, "rill_feed_choice")
  testthat::expect_identical(conditionMessage(found), "Several.")
  testthat::expect_identical(found$feeds, offered)
})

testthat::test_that("a worker that hangs or crashes ends the search", {
  workers <- local_feed_search_workers()
  job <- start_feed_search("example.com")
  testthat::expect_null(poll_feed_search(job))
  testthat::expect_s3_class(
    poll_feed_search(job, timeout = 0),
    "rill_feed_search_timeout"
  )
  testthat::expect_identical(workers()[[1L]]$killed, TRUE)
  testthat::expect_identical(dir.exists(job$directory), FALSE)

  job <- start_feed_search("example.com")
  worker <- workers()[[2L]]
  worker$get_result <- \() stop("callr subprocess failed")
  worker$running <- FALSE
  testthat::expect_s3_class(
    poll_feed_search(job),
    "rill_feed_search_stopped"
  )
})
