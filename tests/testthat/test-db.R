testthat::test_that("the memory store tracks reading state", {
  actor_id <- "test-reader"
  store <- rill_store(list(demo_mode = TRUE, actor_id = actor_id))
  entry_id <- store$memory$entries$entry_id[[1]]

  unread <- store_list_entries(store, actor_id, view = "unread")
  testthat::expect_equal(nrow(unread), 6L)

  store_mark_opened(store, actor_id, entry_id)
  unread <- store_list_entries(store, actor_id, view = "unread")
  testthat::expect_equal(nrow(unread), 5L)

  testthat::expect_identical(
    store_set_entry_flag(store, actor_id, entry_id, "starred", TRUE),
    TRUE
  )
  starred <- store_list_entries(store, actor_id, view = "starred")
  testthat::expect_identical(starred$entry_id, entry_id)
})

testthat::test_that("marking unread preserves evidence that a story was opened", {
  actor_id <- "test-reader"
  store <- rill_store(list(demo_mode = TRUE, actor_id = actor_id))
  entry_id <- store$memory$entries$entry_id[[1]]

  store_mark_opened(store, actor_id, entry_id)
  state <- store$memory$state[store$memory$state$entry_id == entry_id, ]
  opened_at <- state$last_opened_at[[1]]

  changed <- store_mark_unread(store, actor_id, entry_id)
  state <- store$memory$state[store$memory$state$entry_id == entry_id, ]

  testthat::expect_identical(changed, TRUE)
  testthat::expect_identical(state$read_at, NA_character_)
  testthat::expect_identical(state$read_reason, NA_character_)
  testthat::expect_identical(state$last_opened_at, opened_at)
  testthat::expect_in(
    entry_id,
    store_list_entries(store, actor_id, view = "unread")$entry_id
  )
})

testthat::test_that("bulk read state records its reason and respects scope", {
  local_three_feed_demo()
  actor_id <- "test-reader"
  store <- rill_store(list(demo_mode = TRUE, actor_id = actor_id))
  feed_id <- store$memory$feeds$feed_id[[1]]
  feed_entries <- store$memory$entries$entry_id[
    store$memory$entries$feed_id == feed_id
  ]
  recent_id <- feed_entries[[1]]
  old_id <- feed_entries[[2]]
  now <- Sys.time()
  hours_ago <- \(hours) format(now - hours * 3600, "%F %T UTC", tz = "UTC")
  store$memory$entries$published_at[
    store$memory$entries$entry_id == recent_id
  ] <- hours_ago(1)
  store$memory$entries$published_at[
    store$memory$entries$entry_id == old_id
  ] <- hours_ago(49)

  store_mark_opened(store, actor_id, old_id)
  store_mark_unread(store, actor_id, old_id)
  opened_at <- store$memory$state$last_opened_at[
    store$memory$state$entry_id == old_id
  ]

  marked_old <- store_mark_entries_read(
    store,
    actor_id,
    feed_id = feed_id,
    before = now - 24 * 60 * 60,
    reason = "bulk_older_than_day"
  )
  state <- store$memory$state[store$memory$state$entry_id == old_id, ]

  testthat::expect_identical(marked_old, old_id)
  testthat::expect_identical(state$read_reason, "bulk_older_than_day")
  testthat::expect_identical(state$last_opened_at, opened_at)

  marked_all <- store_mark_entries_read(
    store,
    actor_id,
    feed_id = feed_id,
    reason = "bulk_all"
  )
  testthat::expect_identical(marked_all, recent_id)
  testthat::expect_equal(
    nrow(store_list_entries(store, actor_id, view = "unread")),
    4L
  )
})

testthat::test_that("both stores mark stories older than a cutoff as read", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    old_ids <- sample_rill_data()$entries$entry_id[5:6]

    marked <- store_mark_entries_read(
      store,
      "reader",
      before = Sys.time() - 25 * 60 * 60,
      reason = "bulk_older_than_day"
    )

    testthat::expect_setequal(marked, old_ids)
  }
})

testthat::test_that("reader feed labels survive source refreshes", {
  actor_id <- "test-reader"
  store <- rill_store(list(demo_mode = TRUE, actor_id = actor_id))
  feed_id <- store$memory$feeds$feed_id[[1]]
  refreshed_feed <- as.list(store$memory$feeds[1, , drop = FALSE])

  store_rename_feed(store, actor_id, feed_id, "R news")
  refreshed_feed$title <- "The upstream R blog"
  store_upsert_feed(store, refreshed_feed)

  feed <- store_list_feeds(store, actor_id)
  feed <- feed[feed$feed_id == feed_id, , drop = FALSE]
  testthat::expect_identical(feed$title, "R news")
  testthat::expect_identical(feed$source_title, "The upstream R blog")
  testthat::expect_identical(feed$display_title, "R news")

  entries <- store_list_entries(store, actor_id, view = "all")
  entries <- entries[entries$feed_id == feed_id, , drop = FALSE]
  testthat::expect_identical(unique(entries$feed_title), "R news")
  testthat::expect_identical(
    unique(entries$source_feed_title),
    "The upstream R blog"
  )

  store_rename_feed(store, actor_id, feed_id, "The upstream R blog")
  restored <- store_list_feeds(store, actor_id)
  restored <- restored[restored$feed_id == feed_id, , drop = FALSE]
  testthat::expect_identical(restored$title, "The upstream R blog")
  testthat::expect_identical(restored$display_title, NA_character_)

  other_reader <- store_list_feeds(store, "other-reader")
  testthat::expect_equal(nrow(other_reader), 0L)
})

testthat::test_that("Reader Libraries isolate shared Feed membership and state", {
  reader_one <- "reader-one"
  reader_two <- "reader-two"
  store <- rill_store(list(demo_mode = TRUE, actor_id = reader_one))
  store_ensure_reader(store, reader_two)
  store$memory$subscriptions <- store$memory$subscriptions[0, , drop = FALSE]
  feed_id <- store$memory$feeds$feed_id[[1L]]
  entry_id <- store$memory$entries$entry_id[
    store$memory$entries$feed_id == feed_id
  ][[1L]]

  store_subscribe_feed(store, reader_one, feed_id, folder = "Research")
  store_subscribe_feed(store, reader_two, feed_id, folder = "Morning")
  store_rename_feed(store, reader_one, feed_id, "Work reading")

  library_one <- store_list_feeds(store, reader_one)
  library_two <- store_list_feeds(store, reader_two)
  testthat::expect_identical(library_one$folder, "Research")
  testthat::expect_identical(library_one$title, "Work reading")
  testthat::expect_identical(library_two$folder, "Morning")
  testthat::expect_identical(library_two$title, library_two$source_title)

  store_mark_opened(store, reader_one, entry_id)
  reader_one_feed <- store_list_entries(
    store,
    reader_one,
    view = "all",
    feed_id = feed_id
  )
  testthat::expect_in("feed_id", names(reader_one_feed))
  testthat::expect_in(entry_id, reader_one_feed$entry_id)
  testthat::expect_identical(unique(reader_one_feed$feed_id), feed_id)
  testthat::expect_disjoint(
    store_list_entries(store, reader_one, view = "unread")$entry_id,
    entry_id
  )
  testthat::expect_in(
    entry_id,
    store_list_entries(store, reader_two, view = "unread")$entry_id
  )
  replay_event <- list(
    event_id = "memory-capture-replay",
    reader_id = reader_one,
    entry_id = entry_id,
    session_id = "capture-replay",
    event_type = "document_captured",
    happened_at = as.POSIXct("2026-09-03 12:00:00", tz = "UTC"),
    surface = "capture_api",
    position = NA_integer_,
    payload = list()
  )
  store_record_event(store, replay_event)

  store_unsubscribe_feed(store, reader_one, feed_id)
  testthat::expect_in(feed_id, store_list_active_feeds(store)$feed_id)
  testthat::expect_equal(nrow(store_list_feeds(store, reader_one)), 0L)
  # The story they opened stays. One they never opened goes.
  testthat::expect_identical(
    store_set_entry_flag(store, reader_one, entry_id, "saved", TRUE),
    TRUE
  )
  unopened <- store$memory$entries$entry_id[
    store$memory$entries$feed_id == feed_id
  ][[2L]]
  testthat::expect_null(store_get_entry(store, reader_one, unopened))
  testthat::expect_error(
    store_set_entry_flag(store, reader_one, unopened, "saved", TRUE),
    class = "rill_entry_forbidden"
  )
  testthat::expect_no_error(store_record_event(store, replay_event))
  testthat::expect_identical(
    sum(store$memory$events$event_id == replay_event$event_id),
    1L
  )
  testthat::expect_error(
    store_record_event(store, replay_event, require_new = TRUE),
    class = "rill_event_id_conflict"
  )

  store_subscribe_feed(store, reader_one, feed_id)
  restored <- store_list_feeds(store, reader_one)
  testthat::expect_identical(restored$folder, "Research")
  testthat::expect_identical(restored$title, "Work reading")
  testthat::expect_disjoint(
    store_list_entries(store, reader_one, view = "unread")$entry_id,
    entry_id
  )
})

testthat::test_that("the memory store sorts stories across queue dimensions", {
  store <- rill_store(list(demo_mode = TRUE))
  store$memory$entries$published_at <- sprintf(
    "2026-08-%02d 12:00:00 UTC",
    30:25
  )
  store$memory$entries$inserted_at <- sprintf(
    "2026-08-%02d 12:00:00 UTC",
    25:30
  )

  newest <- store_list_entries(store, "reader", view = "all")
  oldest <- store_list_entries(
    store,
    "reader",
    view = "all",
    sort = "oldest"
  )
  recently_added <- store_list_entries(
    store,
    "reader",
    view = "all",
    sort = "recently_added"
  )
  by_feed <- store_list_entries(
    store,
    "reader",
    view = "all",
    sort = "feed"
  )
  by_title <- store_list_entries(
    store,
    "reader",
    view = "all",
    sort = "title"
  )

  testthat::expect_identical(
    newest$entry_id,
    paste0("sample-entry-", 1:6)
  )
  testthat::expect_identical(
    oldest$entry_id,
    paste0("sample-entry-", 6:1)
  )
  testthat::expect_identical(
    recently_added$entry_id,
    paste0("sample-entry-", 6:1)
  )
  testthat::expect_identical(
    tolower(by_feed$feed_title),
    sort(tolower(by_feed$feed_title))
  )
  testthat::expect_identical(
    tolower(by_title$title),
    sort(tolower(by_title$title))
  )
})

testthat::test_that("unknown story sorts fall back to newest", {
  store <- rill_store(list(demo_mode = TRUE))

  newest <- store_list_entries(store, "reader", view = "all")
  unknown <- store_list_entries(
    store,
    "reader",
    view = "all",
    sort = "not-a-sort"
  )

  testthat::expect_identical(unknown$entry_id, newest$entry_id)
})

testthat::test_that("alphabetical SQL sorts use deterministic collation", {
  testthat::expect_match(entry_sort_sql("feed"), 'COLLATE "C"', fixed = TRUE)
  testthat::expect_match(entry_sort_sql("title"), 'COLLATE "C"', fixed = TRUE)
})

testthat::test_that("calendar views use local calendar boundaries", {
  now <- as.POSIXct("2026-08-19 14:30:00", tz = "America/Detroit")
  today <- entry_view_window("today", now, "America/Detroit")
  week <- entry_view_window("week", now, "America/Detroit")
  month <- entry_view_window("month", now, "America/Detroit")

  testthat::expect_identical(
    format(
      today$since,
      tz = "America/Detroit"
    ),
    "2026-08-19"
  )
  testthat::expect_identical(
    format(
      week$since,
      tz = "America/Detroit"
    ),
    "2026-08-17"
  )
  testthat::expect_identical(
    format(
      month$since,
      tz = "America/Detroit"
    ),
    "2026-08-01"
  )
  testthat::expect_identical(
    format(today$before, tz = "America/Detroit"),
    "2026-08-20"
  )
  testthat::expect_identical(
    format(week$before, tz = "America/Detroit"),
    "2026-08-24"
  )
  testthat::expect_identical(
    format(month$before, tz = "America/Detroit"),
    "2026-09-01"
  )
  testthat::expect_identical(
    entry_view_window("all", now, "America/Detroit"),
    list(since = NULL, before = NULL)
  )
})

testthat::test_that("browser time zones are validated without changing the process zone", {
  withr::local_envvar(TZ = "UTC")
  for (timezone in list(
    NULL,
    "",
    NA_character_,
    c("UTC", "Europe/London"),
    1,
    "not/a-zone"
  )) {
    testthat::expect_identical(normalize_reader_timezone(timezone), "UTC")
  }
  testthat::expect_identical(
    normalize_reader_timezone("America/Detroit"),
    "America/Detroit"
  )
  testthat::expect_identical(Sys.getenv("TZ"), "UTC")
})

testthat::test_that("local calendar days handle daylight saving and fractional offsets", {
  spring <- entry_view_window(
    "today",
    as.POSIXct("2026-03-08 12:00:00", tz = "UTC"),
    "America/Detroit"
  )
  fall <- entry_view_window(
    "today",
    as.POSIXct("2026-11-01 12:00:00", tz = "UTC"),
    "America/Detroit"
  )
  nepal <- entry_view_window(
    "today",
    as.POSIXct("2026-09-04 20:00:00", tz = "UTC"),
    "Asia/Kathmandu"
  )

  testthat::expect_equal(
    as.numeric(difftime(spring$before, spring$since, units = "hours")),
    23
  )
  testthat::expect_equal(
    as.numeric(difftime(fall$before, fall$since, units = "hours")),
    25
  )
  testthat::expect_identical(
    format(nepal$since, tz = "UTC", usetz = TRUE),
    "2026-09-04 18:15:00 UTC"
  )
})

testthat::test_that("the memory store filters local calendar views", {
  store <- rill_store(list(demo_mode = TRUE))
  future <- store$memory$entries[6, , drop = FALSE]
  future$entry_id <- "future-entry"
  future$external_id <- "future-entry"
  store$memory$entries <- rbind(store$memory$entries, future)
  store$memory$entries$published_at <- c(
    "2026-08-19 09:00:00 UTC",
    "2026-08-18 09:00:00 UTC",
    "2026-08-16 09:00:00 UTC",
    "2026-08-01 09:00:00 UTC",
    "2026-07-31 09:00:00 UTC",
    NA_character_,
    "2026-09-01 09:00:00 UTC"
  )
  store$memory$entries$inserted_at <- c(
    rep("2026-07-01 09:00:00 UTC", 5),
    "2026-08-19 08:00:00 UTC",
    "2026-07-01 09:00:00 UTC"
  )
  now <- as.POSIXct("2026-08-19 12:00:00", tz = "UTC")

  today <- store_list_entries(
    store,
    "reader",
    view = "today",
    now = now,
    timezone = "UTC"
  )
  week <- store_list_entries(
    store,
    "reader",
    view = "week",
    now = now,
    timezone = "UTC"
  )
  month <- store_list_entries(
    store,
    "reader",
    view = "month",
    now = now,
    timezone = "UTC"
  )

  testthat::expect_setequal(today$entry_id, paste0("sample-entry-", c(1, 6)))
  testthat::expect_setequal(week$entry_id, paste0("sample-entry-", c(1, 2, 6)))
  testthat::expect_setequal(
    month$entry_id,
    paste0("sample-entry-", c(1, 2, 3, 4, 6))
  )
})

testthat::test_that("a Reader's own time zone filters by day without warnings", {
  store <- rill_store(list(demo_mode = TRUE))
  store$memory$entries$published_at <- c(
    "2026-09-04 03:59:59 UTC",
    "2026-09-04 04:00:00 UTC",
    rep("2026-08-01 12:00:00 UTC", nrow(store$memory$entries) - 2L)
  )

  testthat::expect_no_warning(
    today <- store_list_entries(
      store,
      "reader",
      view = "today",
      now = as.POSIXct("2026-09-05 02:00:00", tz = "UTC"),
      timezone = "America/Detroit"
    )
  )

  testthat::expect_identical(today$entry_id, "sample-entry-2")
})

testthat::test_that("PostgreSQL URLs become explicit connection arguments", {
  args <- postgres_connection_args(paste0(
    "postgresql://reader:p%40ss@db.example:5433/rill?",
    "sslmode=require&channel_binding=require"
  ))

  testthat::expect_identical(args$dbname, "rill")
  testthat::expect_identical(args$host, "db.example")
  testthat::expect_identical(args$port, "5433")
  testthat::expect_identical(args$user, "reader")
  testthat::expect_identical(args$password, "p@ss")
  testthat::expect_identical(args$sslmode, "require")
  testthat::expect_identical(args$channel_binding, "require")
})

testthat::test_that("state fields are validated", {
  store <- rill_store(list(demo_mode = TRUE))

  testthat::expect_snapshot(
    store_set_entry_flag(store, "reader", "entry", "archived", TRUE),
    error = TRUE
  )
})

testthat::test_that("the schema has an immutable document head boundary", {
  schema <- paste(
    readLines(rill_package_file("sql", "001_init.sql"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(
    schema,
    "CREATE TABLE IF NOT EXISTS documents",
    fixed = TRUE
  )
  testthat::expect_match(
    schema,
    "CREATE TABLE IF NOT EXISTS entry_document_heads",
    fixed = TRUE
  )
  testthat::expect_match(schema, "record_hash text NOT NULL", fixed = TRUE)
  testthat::expect_match(
    schema,
    "CREATE TABLE IF NOT EXISTS subscription_preferences",
    fixed = TRUE
  )
  testthat::expect_match(schema, "display_title text", fixed = TRUE)
  testthat::expect_match(schema, "read_reason text", fixed = TRUE)
})
testthat::test_that("queue queries omit article bodies and filter retained IDs before limiting", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    full <- store_list_entries(store, "reader", view = "all", limit = 500L)
    id <- tail(full$entry_id, 1L)
    rows <- store_list_entries(
      store,
      "reader",
      view = "all",
      limit = 1L,
      include_content = FALSE,
      entry_ids = id
    )
    testthat::expect_identical(rows$entry_id, id)
    testthat::expect_identical("feed_content" %in% names(rows), FALSE)
    testthat::expect_identical(
      rows$title,
      full$title[full$entry_id == id]
    )
    testthat::expect_equal(
      nrow(store_list_entries(
        store,
        "reader",
        view = "all",
        entry_ids = character()
      )),
      0L
    )
  }
})
testthat::test_that("public copy repair is conditional and preserves historical selections", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    entry <- as.list(store_list_entries(store, "reader", view = "all")[1, ])
    old <- new_rill_document(
      entry_id = entry$entry_id,
      source_url = entry$url,
      markdown = "Flattened old copy.",
      acquisition_method = "feed_fallback",
      producer = "orientation-feed-copy"
    )
    store_save_document(store, old)
    old_record <- store_get_document_record(store, old$document_id)
    store_select_document(store, "reader", old$document_id)
    repaired <- document_fallback(entry)
    testthat::expect_identical(
      store_replace_public_document(store, old$document_id, repaired),
      TRUE
    )
    testthat::expect_identical(
      public_reading_document(store, entry$entry_id)$document_id,
      repaired$document_id
    )
    testthat::expect_identical(
      store_get_document(store, "reader", entry$entry_id)$document_id,
      old$document_id
    )
    testthat::expect_identical(
      store_get_document_record(store, old$document_id),
      old_record
    )
    stale <- document_fallback(entry)
    testthat::expect_identical(
      store_replace_public_document(store, old$document_id, stale),
      FALSE
    )
    testthat::expect_identical(
      public_reading_document(store, entry$entry_id)$document_id,
      repaired$document_id
    )
  }
})


testthat::test_that("folder queues and bulk reads use the Reader's subscriptions", {
  local_three_feed_demo()
  reader <- "folder-reader"
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    store_ensure_reader(store, "other-reader")
    feeds <- store_list_feeds(store, reader)$feed_id
    for (feed in feeds[1:2]) {
      store_move_feed(store, reader, feed, "Together")
    }
    store_move_feed(store, reader, feeds[[3]], "Elsewhere")
    all_entries <- store_list_entries(store, reader, view = "all")
    expected <- all_entries$entry_id[all_entries$feed_id %in% feeds[1:2]]
    testthat::expect_setequal(
      store_list_entries(store, reader, folder = "Together")$entry_id,
      expected
    )
    testthat::expect_equal(
      nrow(store_list_entries(
        store,
        reader,
        folder = "Together",
        limit = 1L
      )),
      1L
    )
    testthat::expect_equal(
      nrow(store_list_entries(
        store,
        reader,
        folder = "Missing"
      )),
      0L
    )
    for (feed in feeds) {
      store_subscribe_feed(store, "other-reader", feed, folder = "Elsewhere")
    }
    testthat::expect_equal(
      nrow(store_list_entries(
        store,
        "other-reader",
        folder = "Together"
      )),
      0L
    )
    testthat::expect_setequal(
      store_mark_entries_read(
        store,
        reader,
        folder = "Together",
        reason = "bulk_all"
      ),
      expected
    )
    testthat::expect_setequal(
      store_list_entries(store, reader)$feed_id,
      feeds[[3]]
    )
    testthat::expect_equal(nrow(store_list_entries(store, "other-reader")), 6L)
  }
})

testthat::test_that("saving a feed again writes only the entries that changed", {
  published <- published_feed(c("same", "edited", "same"))$entries
  edited <- published
  edited$title[[2L]] <- "Edited"
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    feed <- published_feed("same")$feed
    store_upsert_feed(store, feed)
    store_subscribe_feed(store, "reader", feed$feed_id)

    testthat::expect_equal(store_upsert_entries(store, published), 2L)
    if (identical(backend, "postgres")) {
      versions <- \() {
        DBI::dbGetQuery(
          store$pool,
          paste(
            "SELECT external_id, xmin::text AS version FROM entries",
            "WHERE feed_id = $1 ORDER BY external_id"
          ),
          params = list(feed$feed_id)
        )
      }
      before <- versions()
    }
    testthat::expect_equal(store_upsert_entries(store, edited), 0L)

    if (identical(backend, "postgres")) {
      after <- versions()
      testthat::expect_identical(
        before$external_id[before$version != after$version],
        "edited"
      )
    }
    stored <- store_list_entries(
      store,
      "reader",
      view = "all",
      feed_id = feed$feed_id
    )
    testthat::expect_setequal(stored$title, c("Story same", "Edited"))
  }
})
