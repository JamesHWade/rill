testthat::test_that("memory satisfies the shared Orientation behavior contract", {
  reader_id <- "shared-orientation-reader"
  store <- local_orientation_backend_store("memory", reader_id)

  expect_orientation_backend_contract(store, reader_id)
})

testthat::test_that("PostgreSQL satisfies the shared Orientation behavior contract", {
  reader_id <- "shared-orientation-reader"
  store <- local_orientation_backend_store("postgres", reader_id)

  expect_orientation_backend_contract(store, reader_id)
})

testthat::test_that("PostgreSQL keeps finished Orientation picks in place", {
  store <- local_orientation_backend_store("postgres", "finished-picks-reader")

  expect_orientation_finished_picks_contract(store, "finished-picks-reader")
})

testthat::test_that("an open pick goes when its story leaves Unread, and a finished one stays", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    cards <- seed_orientation_backend(store, "reader")$cards
    entries <- sample_rill_data()$entries
    age <- function(rows) {
      rows$published_at <- format(
        Sys.time() - 31 * 86400,
        "%F %T UTC",
        tz = "UTC"
      )
      store_upsert_entries(store, rows)
    }
    states <- function(state) {
      vapply(state$orientation$picks, `[[`, character(1), "state")
    }
    # An open page also watches the newest 100 stories. These keep the picks out
    # of that list.
    newer <- entries[rep(1L, 100L), ]
    newer$entry_id <- newer$external_id <- paste0("newer-", 1:100)
    newer$published_at <- utc_now()
    store_upsert_entries(store, newer)
    store_mark_opened(store, "reader", cards[[1L]]$entry_id)

    token <- store_orientation_poll_token(store, "reader")
    age(entries[entries$entry_id %in% cards[[1L]]$entry_id, ])
    testthat::expect_identical(
      states(orientation_status(store, "reader")),
      c("read", "open")
    )
    age(entries[entries$entry_id %in% cards[[2L]]$entry_id, ])
    testthat::expect_identical(
      states(orientation_status(store, "reader")),
      "read"
    )
    testthat::expect_identical(
      identical(store_orientation_poll_token(store, "reader"), token),
      FALSE
    )

    store_set_entry_flag(store, "reader", cards[[2L]]$entry_id, "saved", TRUE)
    testthat::expect_identical(
      states(orientation_status(store, "reader")),
      c("read", "open")
    )
  }
})

testthat::test_that("an open page notices when an old story leaves or joins Unread", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    entries <- sample_rill_data()$entries
    # An open page also watches the newest 100 stories. These keep the others
    # out of that list.
    newer <- entries[rep(1L, 100L), ]
    newer$entry_id <- newer$external_id <- paste0("newer-", 1:100)
    newer$published_at <- utc_now()
    store_upsert_entries(store, newer)
    days_ago <- \(days) {
      format(Sys.time() - days * 86400, "%F %T UTC", tz = "UTC")
    }
    for (age in c(29.5, 40, 50)) {
      add_library_story(
        store,
        paste0("old-", age),
        published_at = days_ago(age)
      )
    }
    page <- function() {
      list(
        unread = store_count_unread(store, "reader"),
        token = store_orientation_poll_token(store, "reader")
      )
    }
    expect_noticed <- function(before, change) {
      after <- page()
      testthat::expect_equal(after$unread, before$unread + change)
      testthat::expect_length(unique(c(before$token, after$token)), 2L)
    }

    start <- page()
    testthat::expect_identical(page(), start)
    # The same as waiting a day.
    testthat::with_mocked_bindings(
      expect_noticed(start, -1L),
      unread_days = 29L
    )

    # Another session, or the browser extension, can keep an old story.
    store_set_entry_flag(store, "reader", "newer-1", "saved", TRUE)
    testthat::expect_identical(page(), start)
    store_set_entry_flag(store, "reader", "old-40", "saved", TRUE)
    expect_noticed(start, 1L)
    store_set_entry_flag(store, "reader", "old-40", "saved", FALSE)
    testthat::expect_identical(page(), start)
    captured <- capture_document(
      store,
      capture_test_payload(
        source_url = "https://example.org/old-50",
        canonical_url = "https://example.org/old-50"
      ),
      "reader"
    )
    testthat::expect_identical(captured$entry_id, "old-50")
    expect_noticed(start, 1L)
  }
})

testthat::test_that("an Orientation whose picks all left Unread says so and is due", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    cards <- seed_orientation_backend(store, "reader")$cards
    picked <- vapply(cards, `[[`, character(1), "entry_id")
    entries <- sample_rill_data()$entries
    entries$published_at[entries$entry_id %in% picked] <- format(
      Sys.time() - 31 * 86400,
      "%F %T UTC",
      tz = "UTC"
    )
    store_upsert_entries(store, entries)

    state <- orientation_status(store, "reader")
    testthat::expect_length(state$orientation$picks, 0L)
    testthat::expect_identical(
      state$orientation$status,
      "The last picks are no longer current."
    )
    testthat::expect_identical(state$due, TRUE)
  }
})

testthat::test_that("a finished pick's new copy shows, and its rating keeps the old one", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    card <- seed_orientation_backend(store, "reader")$cards[[1L]]
    store_mark_opened(store, "reader", card$entry_id)
    original <- store_get_document_by_id(store, "reader", card$document_id)
    entry <- store_list_entries(
      store,
      "reader",
      view = "all",
      entry_ids = card$entry_id
    )
    entry <- as.list(entry)
    entry$feed_content <- "<p>The publisher corrected this story.</p>"
    token <- store_orientation_poll_token(store, "reader")
    store_replace_public_document(
      store,
      original$document_id,
      document_fallback(entry)
    )
    testthat::expect_length(
      unique(c(token, store_orientation_poll_token(store, "reader"))),
      2L
    )

    pick <- orientation_status(store, "reader")$orientation$picks[[1L]]
    testthat::expect_identical(pick$current, FALSE)
    source <- feedback_pick_source(store, "reader", pick)
    testthat::expect_identical(source$document_id, card$document_id)
    testthat::expect_identical(source$content_hash, original$content_hash)
    testthat::expect_identical(source$record_hash, original$record_hash)
  }
})

testthat::test_that("memory rolls back a failed Orientation selection event", {
  reader_id <- "memory-selection-rollback-reader"
  store <- local_orientation_backend_store("memory", reader_id)
  testthat::local_mocked_bindings(
    store_record_event = function(...) {
      cli::cli_abort(
        "Forced Reading History failure.",
        class = "rill_test_event_failure"
      )
    }
  )

  expect_orientation_selection_rollback(store, reader_id)
})

testthat::test_that("PostgreSQL rolls back a failed Orientation selection event", {
  reader_id <- "postgres-selection-rollback-reader"
  store <- local_orientation_backend_store("postgres", reader_id)
  testthat::local_mocked_bindings(
    store_record_event = function(...) {
      cli::cli_abort(
        "Forced Reading History failure.",
        class = "rill_test_event_failure"
      )
    }
  )

  expect_orientation_selection_rollback(store, reader_id)
})

testthat::test_that("memory rejects an occupied Orientation event ID", {
  reader_id <- "memory-selection-conflict-reader"
  store <- local_orientation_backend_store("memory", reader_id)

  expect_orientation_selection_event_conflict(store, reader_id)
})

testthat::test_that("PostgreSQL rejects an occupied Orientation event ID", {
  reader_id <- "postgres-selection-conflict-reader"
  store <- local_orientation_backend_store("postgres", reader_id)

  expect_orientation_selection_event_conflict(store, reader_id)
})

testthat::test_that("Orientation reads article text only when a run needs it", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    labels <- orientation_status(store, "reader")
    sources <- orientation_status(store, "reader", include_text = TRUE)
    testthat::expect_identical(labels$boundary, sources$boundary)
    testthat::expect_length(labels$candidates, 6L)
    testthat::expect_all_true(vapply(
      labels$candidates,
      \(candidate) is.null(candidate$document$markdown),
      logical(1)
    ))
    testthat::expect_all_true(vapply(
      sources$candidates,
      \(candidate) nzchar(candidate$document$markdown),
      logical(1)
    ))
    testthat::expect_disjoint(
      "feed_content",
      names(sources$candidates[[1L]]$entry)
    )
  }
})

testthat::test_that("an open session notices a new copy of a story", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    entry <- orientation_candidates(store, "reader", limit = 1L)[[1L]]$entry
    before <- public_reading_document(store, entry$entry_id)
    token <- store_orientation_poll_token(store, "reader")

    entry$feed_content <- "<p>The publisher corrected this story.</p>"
    store_replace_public_document(
      store,
      before$document_id,
      document_fallback(entry)
    )
    testthat::expect_length(
      unique(c(token, store_orientation_poll_token(store, "reader"))),
      2L
    )
  }
})

testthat::test_that("Orientation candidates agree after a dismissal and past recent reads", {
  store <- local_orientation_backend_store("postgres", "reader")
  oldest <- utils::tail(
    store_list_entries(store, "reader", sort = "newest")$entry_id,
    1L
  )
  shown <- orientation_candidates(store, "reader")
  read <- sample_rill_data()$entries[rep(1L, 2100L), ]
  read$entry_id <- read$external_id <- sprintf("read-%04d", 1:2100)
  read$published_at <- "2099-01-01 00:00:00 UTC"
  DBI::dbAppendTable(
    store$pool,
    "entries",
    read[setdiff(names(read), "inserted_at")]
  )
  marked_at <- queue_read_timestamp()
  store_mark_entries_read(
    store,
    "reader",
    reason = "bulk_all",
    before = as.POSIXct("2100-01-01", tz = "UTC"),
    marked_at = marked_at
  )
  store_restore_unread(
    store,
    "reader",
    c(oldest, shown[[1L]]$entry$entry_id),
    marked_at
  )
  ids <- \(candidates) {
    vapply(candidates, \(x) x$document$document_id, character(1))
  }
  remaining <- orientation_candidates(store, "reader")
  testthat::expect_identical(
    ids(remaining),
    ids(Filter(
      \(x) x$entry$entry_id %in% c(oldest, shown[[1L]]$entry$entry_id),
      shown
    ))
  )
  testthat::expect_identical(
    ids(orientation_candidates(
      store,
      "reader",
      dismissals = list(list(
        entry_id = remaining[[1L]]$entry$entry_id,
        document_id = remaining[[1L]]$document$document_id
      ))
    )),
    ids(remaining[-1L])
  )
})
