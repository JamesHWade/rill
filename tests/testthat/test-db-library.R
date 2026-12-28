testthat::test_that("a Reader keeps their Captures after archiving a Feed", {
  local_three_feed_demo()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "other")
    entries <- sample_rill_data()$entries
    captured <- entries[1L, ]
    feed_id <- captured$feed_id
    sibling_id <- entries$entry_id[entries$feed_id == feed_id][[2L]]
    store_subscribe_feed(store, "other", feed_id)
    group_id <- store_create_group(store, "reader", "Research")
    store_update_group_memberships(store, "reader", feed_id, group_id)
    capture <- capture_document(
      store,
      capture_test_payload(
        source_url = captured$url,
        canonical_url = captured$url
      ),
      "reader"
    )
    public_id <- public_reading_document(store, captured$entry_id)$document_id
    store_unsubscribe_feed(store, "reader", feed_id)

    listed <- store_list_entries(store, "reader", view = "all")
    testthat::expect_in(captured$entry_id, listed$entry_id)
    testthat::expect_disjoint(sibling_id, listed$entry_id)
    testthat::expect_identical(
      store_get_document(store, "reader", captured$entry_id)$document_id,
      capture$document_id
    )
    testthat::expect_null(store_get_document_by_id(store, "reader", public_id))
    testthat::expect_error(
      store_select_document(store, "reader", public_id),
      class = "rill_document_forbidden"
    )

    testthat::expect_identical(
      store_set_entry_flag(store, "reader", captured$entry_id, "saved", TRUE),
      TRUE
    )
    testthat::expect_identical(
      store_list_entries(store, "reader", view = "saved")$entry_id,
      captured$entry_id
    )
    testthat::expect_error(
      store_mark_opened(store, "reader", sibling_id),
      class = "rill_entry_forbidden"
    )

    testthat::expect_disjoint(
      feed_id,
      c(
        store_list_feeds(store, "reader")$feed_id,
        store_list_entries(store, "reader", group_ids = group_id)$feed_id
      )
    )
    unread <- store_list_entries(store, "reader", view = "unread")
    feeds <- store_list_feeds(store, "reader", active_only = FALSE)
    testthat::expect_equal(sum(feeds$unread_count), nrow(unread))

    testthat::expect_identical(
      store_get_document(store, "other", captured$entry_id)$document_id,
      public_id
    )
    store_unsubscribe_feed(store, "other", feed_id)
    testthat::expect_null(store_get_entry(store, "other", captured$entry_id))
  }
})

testthat::test_that("archiving a Feed keeps what its Reader opened, starred, or saved", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "other")
    entries <- sample_rill_data()$entries
    feed_id <- entries$feed_id[[1L]]
    ids <- entries$entry_id
    kept <- ids[1:3]
    store_subscribe_feed(store, "other", feed_id)
    store_mark_opened(store, "reader", ids[[1L]])
    store_set_entry_flag(store, "reader", ids[[2L]], "starred", TRUE)
    store_set_entry_flag(store, "reader", ids[[3L]], "saved", TRUE)
    store_mark_opened(store, "other", ids[[5L]])
    # Marking everything as read opens nothing.
    store_mark_entries_read(store, "reader", reason = "bulk_all")
    store_mark_unread(store, "reader", ids[[3L]])
    copies <- store_list_documents(store, "reader")

    store_unsubscribe_feed(store, "reader", feed_id)
    listed <- store_list_entries(
      store,
      "reader",
      view = "all",
      feed_id = feed_id
    )
    testthat::expect_setequal(listed$entry_id, kept)
    testthat::expect_mapequal(
      lapply(store_list_documents(store, "reader"), `[[`, "document_id"),
      lapply(copies[intersect(names(copies), kept)], `[[`, "document_id")
    )
    for (id in intersect(names(copies), ids)) {
      document_id <- copies[[id]]$document_id
      found <- store_get_document_by_id(store, "reader", document_id)
      testthat::expect_identical(!is.null(found), id %in% kept)
    }
    testthat::expect_error(
      store_mark_opened(store, "reader", ids[[5L]]),
      class = "rill_entry_forbidden"
    )

    # Taking back a star doesn't lose a story they also opened.
    store_mark_opened(store, "reader", ids[[2L]])
    store_set_entry_flag(store, "reader", ids[[2L]], "starred", FALSE)
    testthat::expect_identical(
      store_get_entry(store, "reader", ids[[2L]])$entry_id,
      ids[[2L]]
    )
    feeds <- store_list_feeds(store, "reader", active_only = FALSE)
    testthat::expect_equal(sum(feeds$unread_count), 1L)
    testthat::expect_equal(store_count_unread(store, "reader"), 1L)
    prepared <- \(id) !is.null(preparation_entry(store, id, "reader"))
    testthat::expect_identical(
      vapply(ids, prepared, logical(1), USE.NAMES = FALSE),
      ids %in% kept
    )
    testthat::expect_equal(
      feeds$entry_count[feeds$feed_id == feed_id],
      length(kept)
    )

    store_subscribe_feed(store, "reader", feed_id)
    testthat::expect_setequal(
      store_list_entries(
        store,
        "reader",
        view = "all",
        feed_id = feed_id
      )$entry_id,
      ids
    )
  }
})

testthat::test_that("lists, counts, and bulk changes cover the same stories", {
  local_three_feed_demo()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    capture_document(store, capture_test_payload(), "reader")
    entries <- sample_rill_data()$entries
    feeds <- unique(entries$feed_id)
    groups <- vapply(
      c("One", "Two"),
      \(name) store_create_group(store, "reader", name),
      character(1)
    )
    store_update_group_memberships(store, "reader", feeds[[1L]], groups)
    store_update_group_memberships(store, "reader", feeds[[2L]], groups[[1L]])
    store_update_group_memberships(store, "reader", feeds[[3L]], character())
    store_mark_opened(store, "reader", entries$entry_id[[1L]])

    scopes <- list(
      list(),
      list(feed_id = feeds[[1L]]),
      list(folder = "One"),
      list(group_ids = groups[[1L]]),
      list(group_ids = unname(groups), group_match = "all"),
      list(ungrouped = TRUE)
    )
    for (scope in scopes) {
      arguments <- c(list(store, "reader"), scope)
      listed <- do.call(store_list_entries, arguments)$entry_id
      testthat::expect_gt(length(listed), 0L)
      testthat::expect_identical(
        do.call(store_count_unread, arguments),
        length(listed)
      )
      marked_at <- queue_read_timestamp()
      marked <- do.call(
        store_mark_entries_read,
        c(arguments, reason = "bulk_all", marked_at = marked_at)
      )
      testthat::expect_setequal(marked, listed)
      testthat::expect_identical(do.call(store_count_unread, arguments), 0L)
      testthat::expect_setequal(
        store_restore_unread(store, "reader", marked, marked_at),
        marked
      )
    }
  }
})

testthat::test_that("the store opens and lists stories past the newest ones", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    entries <- sample_rill_data()$entries[rep(1L, 2100L), ]
    entries$entry_id <- entries$external_id <- sprintf("many-%04d", 1:2100)
    entries$published_at <- format(
      as.POSIXct("2099-01-01", tz = "UTC") - 60 * seq_len(2100L),
      "%Y-%m-%d %H:%M:%S UTC"
    )
    if (backend == "postgres") {
      DBI::dbAppendTable(
        store$pool,
        "entries",
        entries[setdiff(names(entries), "inserted_at")]
      )
    } else {
      store_upsert_entries(store, entries)
    }
    oldest <- "many-2100"
    testthat::expect_identical(
      store_get_entry(store, "reader", oldest)$entry_id,
      oldest
    )

    marked_at <- queue_read_timestamp()
    store_mark_entries_read(
      store,
      "reader",
      reason = "bulk_all",
      marked_at = marked_at
    )
    store_restore_unread(store, "reader", c(oldest, "many-0003"), marked_at)
    for (sort in c("newest", "recently_added", "feed", "title")) {
      testthat::expect_setequal(
        store_list_entries(store, "reader", sort = sort)$entry_id,
        c("many-0003", oldest)
      )
    }
    testthat::expect_identical(
      store_list_entries(store, "reader", sort = "oldest")$entry_id,
      c(oldest, "many-0003")
    )
    testthat::expect_identical(
      store_list_entries(store, "reader")$entry_id,
      c("many-0003", oldest)
    )
    testthat::expect_identical(store_count_unread(store, "reader"), 2L)
  }
})

testthat::test_that("the bulk cutoff excludes stories that arrived later", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    as_of <- store_library_as_of(store)
    shown <- store_list_entries(store, "reader")$entry_id
    late <- add_library_story(
      store,
      "late-story",
      published_at = format(Sys.time() - 20 * 86400, "%F %T UTC", tz = "UTC"),
      inserted_at = format(Sys.time() + 60, "%F %T UTC", tz = "UTC")
    )

    testthat::expect_identical(
      store_count_unread(store, "reader", as_of = as_of),
      length(shown)
    )
    testthat::expect_setequal(
      store_mark_entries_read(
        store,
        "reader",
        reason = "bulk_all",
        as_of = as_of
      ),
      shown
    )
    testthat::expect_identical(
      store_list_entries(store, "reader")$entry_id,
      late
    )
    testthat::expect_identical(
      store_mark_entries_read(
        store,
        "reader",
        reason = "bulk_all",
        as_of = store_library_as_of(store)
      ),
      late
    )
  }
})

testthat::test_that("old stories leave Unread but stay in the Library", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_mark_entries_read(store, "reader", reason = "bulk_all")
    days_ago <- \(days) {
      format(Sys.time() - days * 86400, "%F %T UTC", tz = "UTC")
    }
    ages <- c(recent = 29, old = 31, starred = 31, saved = 31, opened = 31)
    for (id in names(ages)) {
      add_library_story(store, id, published_at = days_ago(ages[[id]]))
    }
    add_library_story(
      store,
      "undated",
      published_at = NA_character_,
      inserted_at = days_ago(0)
    )
    capture <- capture_document(store, capture_test_payload(), "reader")
    store_set_entry_flag(store, "reader", "starred", "starred", TRUE)
    store_set_entry_flag(store, "reader", "saved", "saved", TRUE)
    store_mark_opened(store, "reader", "opened")
    store_mark_unread(store, "reader", "opened")

    waiting <- c(
      setdiff(names(ages), "old"),
      "undated",
      capture$entry_id
    )
    unread <- store_list_entries(store, "reader")
    feeds <- store_list_feeds(store, "reader", active_only = FALSE)
    testthat::expect_setequal(unread$entry_id, waiting)
    testthat::expect_identical(
      store_count_unread(store, "reader"),
      length(waiting)
    )
    testthat::expect_equal(sum(feeds$unread_count), length(waiting))
    moves <- \(id) store_flag_moves_unread(store, "reader", id)
    testthat::expect_identical(
      Filter(moves, names(ages)),
      c("old", "starred", "saved")
    )
    testthat::expect_setequal(
      store_mark_entries_read(store, "reader", reason = "bulk_all"),
      waiting
    )
    testthat::expect_identical(moves("saved"), FALSE)

    old <- store_list_entries(store, "reader", view = "all", entry_ids = "old")
    testthat::expect_identical(old$entry_id, "old")
    testthat::expect_identical(is.na(old$read_at), TRUE)

    # Its last flag also takes a story out of an archived Feed.
    store_mark_unread(store, "reader", "saved")
    store_unsubscribe_feed(store, "reader", old$feed_id)
    testthat::expect_equal(store_count_unread(store, "reader"), 1L)
    store_set_entry_flag(store, "reader", "saved", "saved", FALSE)
    testthat::expect_equal(store_count_unread(store, "reader"), 0L)
    testthat::expect_identical(moves("saved"), TRUE)
  }
})

testthat::test_that("unread stories keep the order of the whole Library", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    ids <- store_list_entries(store, "reader", view = "all")$entry_id
    store_mark_opened(store, "reader", ids[[2L]])
    store_mark_opened(store, "reader", ids[[4L]])
    store_mark_unread(store, "reader", ids[[4L]])

    for (sort in c("newest", "oldest", "recently_added", "feed", "title")) {
      listed <- \(view) {
        store_list_entries(store, "reader", view = view, sort = sort)$entry_id
      }
      testthat::expect_identical(
        listed("unread"),
        setdiff(listed("all"), ids[[2L]]),
        info = paste(backend, sort)
      )
    }
  }
})
