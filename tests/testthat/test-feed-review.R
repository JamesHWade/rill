testthat::test_that("only Feeds the Reader has finished with are suggested", {
  now <- as.POSIXct("2026-12-01", tz = "UTC")
  ago <- \(days) format(now - days * 86400, tz = "UTC", usetz = TRUE)
  feed <- function(feed_id, ...) {
    row <- data.frame(
      feed_id = feed_id,
      title = feed_id,
      subscribed_at = ago(300),
      poll_status = "ok",
      kept_at = NA_character_,
      arrived = 9L,
      opened = 0L,
      flagged = 0L,
      last_opened_at = ago(200),
      newest_at = ago(1)
    )
    changes <- list(...)
    row[names(changes)] <- changes
    row
  }
  activity <- rbind(
    feed("reading", opened = 12L, last_opened_at = ago(1)),
    feed("unopened"),
    feed("busier", arrived = 40L, last_opened_at = NA),
    feed("too few", arrived = 2L),
    feed("starred", flagged = 1L),
    feed("new", subscribed_at = ago(30)),
    feed("kept", kept_at = ago(100)),
    feed("kept long ago", kept_at = ago(200), arrived = 5L),
    feed("silent", arrived = 0L, newest_at = ago(400)),
    feed("gone", arrived = 0L, poll_status = "gone", subscribed_at = ago(10))
  )

  review <- feeds_to_review(activity, now)
  testthat::expect_identical(
    review$feed_id,
    c("busier", "unopened", "kept long ago", "gone", "silent")
  )
  testthat::expect_snapshot(writeLines(vapply(
    seq_len(nrow(review)),
    \(index) feed_review_reason(as.list(review[index, ])),
    character(1)
  )))

  # A Reader back from a break hasn't stopped opening one Feed in particular.
  activity$opened <- 0L
  away <- feeds_to_review(activity, now)
  testthat::expect_disjoint(away$reason, "unopened")
})

testthat::test_that("Feed activity counts what this Reader opened", {
  local_three_feed_demo()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "other")
    entries <- sample_rill_data()$entries
    feed_id <- entries$feed_id[[1L]]
    ids <- entries$entry_id[entries$feed_id == feed_id]
    store_subscribe_feed(store, "other", feed_id)
    store_mark_opened(store, "other", ids[[1L]])
    store_mark_opened(store, "reader", ids[[1L]])
    store_set_entry_flag(store, "reader", ids[[2L]], "saved", TRUE)

    activity <- store_feed_activity(store, "reader")
    testthat::expect_setequal(
      activity$feed_id,
      store_list_feeds(store, "reader", "subscription")$feed_id
    )
    mine <- activity[activity$feed_id == feed_id, ]
    testthat::expect_equal(mine$arrived, length(ids))
    testthat::expect_equal(mine$opened, 1L)
    testthat::expect_equal(mine$flagged, 1L)
    testthat::expect_equal(sum(activity$opened), 1L)

    later <- store_feed_activity(store, "reader", Sys.time() + 100 * 86400)
    mine <- later[later$feed_id == feed_id, ]
    testthat::expect_equal(c(mine$arrived, mine$opened), c(0L, 0L))
    testthat::expect_disjoint(mine$last_opened_at, NA)

    store_keep_feed(store, "reader", feed_id)
    kept <- store_feed_activity(store, "reader")
    testthat::expect_equal(kept$feed_id[!is.na(kept$kept_at)], feed_id)
    store_keep_feed(store, "reader", feed_id, NA_character_)
    kept <- store_feed_activity(store, "reader")$kept_at
    testthat::expect_all_equal(is.na(kept), TRUE)

    store_unsubscribe_feed(store, "reader", feed_id)
    testthat::expect_disjoint(
      store_feed_activity(store, "reader")$feed_id,
      feed_id
    )
    testthat::expect_error(
      store_keep_feed(store, "reader", feed_id),
      class = "rill_subscription_inactive"
    )
  }
})

testthat::test_that("a Library whose Feeds are all archived has no activity", {
  local_three_feed_demo()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    for (feed_id in store_list_feeds(store, "reader")$feed_id) {
      store_unsubscribe_feed(store, "reader", feed_id)
    }
    activity <- store_feed_activity(store, "reader")
    testthat::expect_identical(nrow(activity), 0L)
    testthat::expect_contains(names(activity), c("feed_id", "newest_at"))
    testthat::expect_identical(nrow(feeds_to_review(activity)), 0L)
  }
})

testthat::test_that("the Reader settles suggested Feeds in place", {
  local_three_feed_demo()
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  ids <- store_list_feeds(store, config$actor_id)$feed_id
  store$memory$feeds$poll_status <- "gone"
  active <- \() store_list_feeds(store, config$actor_id)$feed_id

  later::with_temp_loop(shiny::testServer(rill_server(config, store), {
    session$setInputs(manage_feeds = 0L)
    session$setInputs(manage_feeds = 1L)
    shown <- \() as.character(output$feed_review$html)
    testthat::expect_match(shown(), "Ready to archive?", fixed = TRUE)
    testthat::expect_match(shown(), paste("Archive all", length(ids)))

    session$setInputs(review_feeds = list(action = "keep", ids = ids[[1L]]))
    testthat::expect_match(shown(), "won't ask about this one", fixed = TRUE)
    testthat::expect_in(ids[[1L]], active())

    rest <- as.list(ids[-1L])
    session$setInputs(review_feeds = list(action = "archive", ids = rest))
    testthat::expect_identical(active(), ids[[1L]])
    testthat::expect_no_match(shown(), "Archive all")

    session$setInputs(
      review_feeds = list(action = "undo", ids = as.list(ids[1:2]))
    )
    testthat::expect_setequal(active(), ids[1:2])
    testthat::expect_all_equal(is.na(store$memory$subscriptions$kept_at), TRUE)

    # Only Feeds on the list can be changed from it.
    session$setInputs(review_feeds = list(action = "archive", ids = "missing"))
    testthat::expect_setequal(active(), ids[1:2])

    # Opening the dialog again asks about what's left.
    session$setInputs(manage_feeds = 2L)
    testthat::expect_match(shown(), "Archive all 2", fixed = TRUE)
  }))
})

testthat::test_that("a Library with nothing to archive says nothing", {
  testthat::expect_null(feed_review_ui(data.frame(feed_id = character())))
})
