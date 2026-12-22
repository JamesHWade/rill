testthat::test_that("Add feed offers the feeds of a site that has several", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  workers <- local_feed_search_workers()
  offered <- data.frame(
    title = c("News", "Podcast"),
    url = c("https://example.com/news.xml", "https://example.com/podcast.xml")
  )

  # Reading an output waits for every timer, including those of earlier tests.
  later::with_temp_loop(
    shiny::testServer(rill_server(config, store), {
      session$setInputs(new_feed_url = "example.com", add_feed = 0L)
      session$setInputs(add_feed = 1L)
      workers()[[1L]]$answer(structure(
        list(message = "Several feeds.", call = NULL, feeds = offered),
        class = c("rill_feed_choice", "error", "condition")
      ))
      wait_until(\() !is.null(status_text()), session)
      testthat::expect_match(status_text(), "Choose which")
      testthat::expect_match(
        output$feed_search$html,
        "value=\"https://example.com/podcast.xml\"",
        fixed = TRUE
      )

      session$setInputs(add_feed_choice = offered$url[[2L]])
      testthat::expect_identical(workers()[[2L]]$address, offered$url[[2L]])
      workers()[[2L]]$answer(
        published_feed("1", feed_url = offered$url[[2L]], title = "Podcast")
      )
      wait_until(\() identical(status_kind(), "success"), session)
      testthat::expect_null(output$feed_search)
      testthat::expect_identical(feed_search$typed(), "")
      testthat::expect_in(
        offered$url[[2L]],
        store_list_feeds(store, config$actor_id)$feed_url
      )
    })
  )
})

testthat::test_that("a Reader can read on, or stop, while a site keeps Rill waiting", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  workers <- local_feed_search_workers()

  later::with_temp_loop(
    shiny::testServer(rill_server(config, store), {
      session$setInputs(new_feed_url = "slow.example.com", add_feed = 0L)
      session$setInputs(add_feed = 1L)
      testthat::expect_identical(workers()[[1L]]$address, "slow.example.com")

      story <- store$memory$entries$entry_id[[1L]]
      session$setInputs(select_entry = list(id = story))
      testthat::expect_identical(selected_id(), story)

      session$setInputs(new_feed_url = "other.example.com", add_feed = 2L)
      testthat::expect_length(workers(), 1L)
      testthat::expect_identical(feed_search$typed(), "slow.example.com")
      session$setInputs(new_feed_url = "slow.example.com")

      session$setInputs(cancel_feed_search = 1L)
      testthat::expect_identical(workers()[[1L]]$killed, TRUE)
      testthat::expect_null(output$feed_search)
      testthat::expect_match(status_text(), "Stopped looking")
      testthat::expect_identical(feed_search$typed(), "slow.example.com")

      session$setInputs(add_feed = 3L)
      testthat::expect_length(workers(), 2L)
      workers()[[2L]]$answer(simpleError("The site is down."))
      wait_until(\() identical(status_kind(), "error"), session)
      testthat::expect_identical(status_text(), "The site is down.")
      testthat::expect_identical(feed_search$typed(), "slow.example.com")
    })
  )
})

testthat::test_that("a Reader who leaves still gets the Feed they asked for", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  store_ensure_reader(store, "another-reader")
  workers <- local_feed_search_workers()
  url <- "https://example.com/feed.xml"
  mine <- \(reader_id) store_list_feeds(store, reader_id)$feed_url

  later::with_temp_loop({
    shiny::testServer(rill_server(config, store), {
      session$setInputs(new_feed_url = "example.com", add_feed = 0L)
      session$setInputs(add_feed = 1L)
    })
    workers()[[1L]]$answer(published_feed("1", feed_url = url))
    deadline <- Sys.time() + 5
    while (!url %in% mine(config$actor_id) && Sys.time() < deadline) {
      later::run_now(0.05)
    }
  })
  testthat::expect_in(url, mine(config$actor_id))
  testthat::expect_identical(url %in% mine("another-reader"), FALSE)
})
