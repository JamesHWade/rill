testthat::test_that("restoring a bulk read returns exactly the stories it changed", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "other")
    feed_id <- sample_rill_data()$feeds$feed_id[[1L]]
    store_subscribe_feed(store, "other", feed_id)
    ids <- names(library_state(store, "reader"))
    store_mark_opened(store, "reader", ids[[1L]])
    before <- library_state(store, "reader")

    mark_all <- function(marked_at) {
      store_mark_entries_read(
        store,
        "reader",
        reason = "bulk_all",
        marked_at = marked_at
      )
    }
    times <- paste0("2026-09-01 12:00:00.", c("000001", "000002"), " UTC")

    marked <- mark_all(times[[1L]])
    testthat::expect_setequal(marked, ids[-1L])
    testthat::expect_identical(
      store_restore_unread(store, "other", marked, times[[1L]]),
      character()
    )
    testthat::expect_setequal(
      store_restore_unread(store, "reader", marked, times[[1L]]),
      marked
    )
    testthat::expect_identical(library_state(store, "reader"), before)
    testthat::expect_identical(
      store_restore_unread(store, "reader", marked, times[[1L]]),
      character()
    )

    marked <- mark_all(times[[1L]])
    store_mark_opened(store, "reader", ids[[2L]])
    store_mark_unread(store, "reader", ids[[3L]])
    # Another session marks one unread and everything read again.
    store_mark_unread(store, "reader", ids[[4L]])
    testthat::expect_setequal(mark_all(times[[2L]]), ids[3:4])
    testthat::expect_setequal(
      store_restore_unread(store, "reader", marked, times[[1L]]),
      setdiff(marked, ids[2:4])
    )
    testthat::expect_identical(
      store_restore_unread(store, "reader", character(), times[[1L]]),
      character()
    )
  }
})

testthat::test_that("starring and saving set a value and report changes", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    id <- sample_rill_data()$entries$entry_id[[1L]]
    for (field in c("starred", "saved")) {
      set <- \(value) store_set_entry_flag(store, "reader", id, field, value)
      testthat::expect_identical(set(FALSE), FALSE)
      testthat::expect_identical(set(TRUE), TRUE)
      testthat::expect_identical(set(TRUE), FALSE)
      testthat::expect_identical(
        store_get_entry(store, "reader", id)[[field]],
        TRUE
      )
      testthat::expect_identical(set(FALSE), TRUE)
      testthat::expect_identical(
        store_get_entry(store, "reader", id)[[field]],
        FALSE
      )
    }
  }
})

testthat::test_that("opening a story reports whether it was unread", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    id <- sample_rill_data()$entries$entry_id[[1L]]
    testthat::expect_identical(store_mark_opened(store, "reader", id), TRUE)
    testthat::expect_identical(store_mark_opened(store, "reader", id), FALSE)
    store_mark_unread(store, "reader", id)
    testthat::expect_identical(store_mark_opened(store, "reader", id), TRUE)
  }
})

testthat::test_that("reading time adds up in one event for each session and story", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    ids <- sample_rill_data()$entries$entry_id
    read <- function(session_id, entry_id, seconds) {
      store_record_event(
        store,
        list(
          event_id = rill_id("heartbeat", stats::runif(1)),
          reader_id = "reader",
          entry_id = entry_id,
          session_id = session_id,
          event_type = "dwell_heartbeat",
          happened_at = utc_now(),
          surface = "reader",
          payload = list(scroll_percent = NA, dwell_seconds = seconds)
        )
      )
    }
    for (seconds in list(15L, 15L, NA, 4L)) {
      read("one", ids[[1L]], seconds)
    }
    read("one", ids[[2L]], 15L)
    read("two", ids[[1L]], 15L)
    testthat::expect_error(
      read("one", "unknown-story", 15L),
      class = "rill_entry_forbidden"
    )

    events <- if (backend == "postgres") {
      DBI::dbGetQuery(store$pool, "SELECT * FROM events")
    } else {
      store$memory$events
    }
    testthat::expect_all_equal(events$event_type, "reading_time")
    seconds <- vapply(
      events$payload,
      \(payload) as.integer(jsonlite::fromJSON(payload)$dwell_seconds),
      integer(1),
      USE.NAMES = FALSE
    )
    testthat::expect_setequal(
      paste(events$session_id, events$entry_id, seconds),
      c(
        paste("one", ids[[1L]], 34),
        paste("one", ids[[2L]], 15),
        paste("two", ids[[1L]], 15)
      )
    )
  }
})
