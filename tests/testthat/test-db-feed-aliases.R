testthat::test_that("a feed that fails to save keeps its previous validators", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    feed_id <- store_save_fetched_feed(
      store,
      published_feed("one", etag = "first")
    )$feed_id
    feed <- store_find_feed_by_url(store, "https://example.com/feed.xml")

    unsaved <- published_feed("two", etag = "second")
    testthat::with_mocked_bindings(
      testthat::expect_error(
        store_save_fetched_feed(store, unsaved, feed),
        class = "rill_test_unsaved"
      ),
      store_upsert_entries = function(...) {
        cli::cli_abort("Disk full.", class = "rill_test_unsaved")
      }
    )

    feed <- store_find_feed_by_url(store, "https://example.com/feed.xml")
    testthat::expect_identical(feed$feed_id, feed_id)
    testthat::expect_identical(feed$etag, "first")
  }
})

testthat::test_that("a permanently moved feed keeps its identity and answers to both addresses", {
  old <- "https://old.example/feed"
  new <- "https://new.example/feed"
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    feed_id <- store_save_fetched_feed(
      store,
      published_feed("one", old)
    )$feed_id
    store_subscribe_feed(store, "reader", feed_id)
    feed <- store_find_feed_by_url(store, old)

    moved <- store_save_fetched_feed(
      store,
      published_feed(c("one", "two"), new, moved_from = old),
      feed
    )

    testthat::expect_identical(moved$feed_id, feed_id)
    testthat::expect_equal(moved$added, 1L)
    for (url in c(old, new)) {
      found <- store_find_feed_by_url(store, url)
      testthat::expect_identical(found$feed_id, feed_id)
      testthat::expect_identical(found$feed_url, new)
    }

    # Importing the old address adds nothing, and moving back works.
    before <- store_list_feeds(store, "reader")$feed_id
    import_opml_subscriptions(store, "reader", data.frame(feed_url = old))
    testthat::expect_setequal(store_list_feeds(store, "reader")$feed_id, before)
    unchanged <- list(
      feed = list(feed_url = old),
      not_modified = TRUE,
      moved_from = new
    )
    store_save_fetched_feed(
      store,
      unchanged,
      store_find_feed_by_url(store, new)
    )
    testthat::expect_identical(
      store_find_feed_by_url(store, new)$feed_url,
      old
    )
  }
})

testthat::test_that("a page that links to a feed does not replace the feed's address", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  store_save_fetched_feed(store, published_feed("one", etag = "first"))
  feed <- store_find_feed_by_url(store, "https://example.com/feed.xml")
  discovered <- published_feed(
    "two",
    "https://example.com/comments.xml",
    etag = "comments"
  )
  discovered$discovered <- TRUE

  store_save_fetched_feed(store, discovered, feed)

  saved <- store_find_feed_by_url(store, "https://example.com/feed.xml")
  testthat::expect_identical(saved$feed_id, feed$feed_id)
  testthat::expect_identical(saved$etag, NA_character_)
  testthat::expect_null(
    store_find_feed_by_url(store, "https://example.com/comments.xml")
  )
})

testthat::test_that("a feed that moves onto another one joins it with all Reader state", {
  old <- "https://old.example/feed"
  new <- "https://new.example/feed"
  results <- lapply(c("memory", "postgres"), function(backend) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "second-reader")
    from <- store_save_fetched_feed(
      store,
      published_feed(c("both", "old-only"), old)
    )$feed_id
    into <- store_save_fetched_feed(
      store,
      published_feed(c("both", "new-only"), new)
    )$feed_id
    entry <- \(feed_id, external_id) rill_id("entry", feed_id, external_id)

    store_subscribe_feed(store, "reader", from, folder = "Old")
    store_subscribe_feed(store, "reader", into, folder = "New")
    store_subscribe_feed(store, "second-reader", from, folder = "Shared")
    store_rename_feed(store, "reader", from, "My name")
    store_unsubscribe_feed(store, "reader", into)
    store_subscribe_feed(store, "reader", into)
    store_mark_opened(store, "reader", entry(from, "both"))
    store_set_entry_flag(store, "reader", entry(from, "both"), "starred", TRUE)
    store_set_entry_flag(store, "reader", entry(into, "both"), "saved", TRUE)
    store_set_entry_flag(
      store,
      "reader",
      entry(from, "old-only"),
      "saved",
      TRUE
    )
    store_set_entry_flag(
      store,
      "second-reader",
      entry(from, "both"),
      "saved",
      TRUE
    )
    store_record_event(
      store,
      list(
        event_id = "opened-both",
        reader_id = "reader",
        entry_id = entry(from, "both"),
        session_id = "session",
        event_type = "article_opened",
        happened_at = utc_now(),
        surface = "queue"
      )
    )
    document <- function(feed_id, markdown) {
      new_rill_document(
        entry_id = entry(feed_id, "both"),
        source_url = "https://example.com/both",
        acquisition_method = "web_extraction",
        producer = "defuddle",
        title = "Both",
        markdown = markdown,
        captured_at = "2026-09-01 10:00:00 UTC",
        received_at = "2026-09-01 10:00:00 UTC"
      )
    }
    full <- document(from, "The whole article, in full.")
    store_save_document(store, full)
    store_save_document(store, document(into, "Short."))
    store_select_document(store, "reader", full$document_id)

    merged <- store_save_fetched_feed(
      store,
      published_feed(c("both", "new-only", "newest"), new, moved_from = old),
      store_find_feed_by_url(store, old)
    )

    testthat::expect_identical(merged$feed_id, into)
    testthat::expect_identical(store_find_feed_by_url(store, old)$feed_id, into)
    entries <- store_list_entries(store, "reader", view = "all", feed_id = into)
    entries <- entries[order(entries$title), , drop = FALSE]
    feeds <- store_list_feeds(store, "reader")
    second <- store_list_feeds(store, "second-reader")
    second_entry <- store_get_entry(
      store,
      "second-reader",
      entry(into, "both")
    )
    list(
      feed_count = nrow(feeds),
      feed = feeds[feeds$feed_id == into, c("title", "status")],
      groups = sort(feeds$groups[[match(into, feeds$feed_id)]]),
      second = second[c("feed_id", "status")],
      second_groups = second$groups[[1L]],
      second_saved = second_entry$saved,
      titles = entries$title,
      starred = entries$starred,
      saved = entries$saved,
      read = !is.na(entries$read_at) & nzchar(entries$read_at),
      reading_copies = c(
        store_get_document(store, "reader", entry(into, "both"))$markdown,
        store_get_document(store, "second-reader", entry(into, "both"))$markdown
      )
    )
  })

  testthat::expect_identical(results[[1L]]$titles, sort(results[[1L]]$titles))
  testthat::expect_identical(
    results[[1L]]$titles,
    c("Story both", "Story new-only", "Story newest", "Story old-only")
  )
  testthat::expect_identical(
    results[[1L]]$starred,
    c(TRUE, FALSE, FALSE, FALSE)
  )
  testthat::expect_identical(results[[1L]]$saved, c(TRUE, FALSE, FALSE, TRUE))
  testthat::expect_identical(results[[1L]]$read, c(TRUE, FALSE, FALSE, FALSE))
  testthat::expect_identical(results[[1L]]$feed$title, "My name")
  testthat::expect_identical(results[[1L]]$groups, c("New", "Old"))
  testthat::expect_identical(results[[1L]]$second$status, "active")
  testthat::expect_identical(results[[1L]]$second_groups, "Shared")
  testthat::expect_identical(results[[1L]]$second_saved, TRUE)
  testthat::expect_identical(
    results[[1L]]$reading_copies,
    rep("The whole article, in full.", 2L)
  )
  testthat::expect_equal(
    results[[2L]],
    results[[1L]],
    ignore_attr = "row.names"
  )
})
