testthat::test_that("migration 018 rolls up reading time and drops unused parts", {
  store <- local_reader_recovery_database()()
  migrations <- schema_migration_files()
  ids <- vapply(migrations, `[[`, character(1), "migration_id")
  testthat::with_mocked_bindings(
    store_apply_schema(store, "reader"),
    schema_migration_files = \() migrations[ids < "018"]
  )

  sample <- sample_rill_data()
  feed <- as.list(sample$feeds[1L, ])
  store_ensure_reader(store, "reader")
  store_upsert_feed(store, feed)
  store_subscribe_feed(store, "reader", feed$feed_id, folder = "Research")
  store_upsert_entries(store, sample$entries[1:2, ])
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO events (event_id, reader_id, entry_id, feed_id,",
      "session_id, event_type, happened_at, surface, payload)",
      "SELECT 'beat-' || beat, 'reader', $1, $2, 'session-' || beat % 2,",
      "'dwell_heartbeat', '2026-09-01T00:00:00Z'::timestamptz",
      "+ beat * interval '15 s', 'reader',",
      "jsonb_build_object('dwell_seconds', 15)",
      "FROM generate_series(1, 5) beat"
    ),
    params = list(sample$entries$entry_id[[1L]], feed$feed_id)
  )
  store_apply_schema(store, "reader")

  events <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT session_id, event_type, payload ->> 'dwell_seconds' AS seconds,",
      "to_char(happened_at AT TIME ZONE 'UTC', 'MI:SS') AS started",
      "FROM events ORDER BY session_id"
    )
  )
  testthat::expect_identical(
    events,
    data.frame(
      session_id = c("session-0", "session-1"),
      event_type = "reading_time",
      seconds = c("30", "45"),
      started = c("00:30", "00:15")
    )
  )
  testthat::expect_identical(
    store_list_feeds(store, "reader")$groups,
    list("Research")
  )
  relations <- DBI::dbGetQuery(
    store$pool,
    "SELECT relname FROM pg_class WHERE relnamespace = current_schema()::regnamespace"
  )$relname
  testthat::expect_disjoint(
    c("article_documents", "subscription_preferences"),
    relations
  )
})
