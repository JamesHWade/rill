testthat::test_that("PostgreSQL migrates and persists Agent Runs", {
  database_url <- Sys.getenv("RILL_TEST_DATABASE_URL", unset = "")
  testthat::skip_if(
    !nzchar(database_url),
    "RILL_TEST_DATABASE_URL is not configured"
  )

  connection_args <- postgres_connection_args(database_url)
  admin <- do.call(
    DBI::dbConnect,
    c(list(drv = RPostgres::Postgres()), connection_args)
  )
  schema_name <- paste0(
    "rill_agent_runs_",
    substr(rill_id(Sys.getpid(), Sys.time(), stats::runif(1)), 1L, 16L)
  )
  schema_identifier <- DBI::dbQuoteIdentifier(admin, schema_name)
  DBI::dbExecute(admin, paste("CREATE SCHEMA", schema_identifier))
  withr::defer({
    DBI::dbExecute(
      admin,
      paste("DROP SCHEMA", schema_identifier, "CASCADE")
    )
    DBI::dbDisconnect(admin)
  })

  connection_args$options <- paste0("-csearch_path=", schema_name)
  database_pool <- do.call(
    pool::dbPool,
    c(
      list(drv = RPostgres::Postgres()),
      connection_args,
      list(minSize = 1, maxSize = 2, idleTimeout = 60)
    )
  )
  store <- structure(
    list(
      mode = "postgres",
      pool = database_pool,
      private_reader_id = "reader-legacy"
    ),
    class = "rill_store"
  )
  withr::defer(rill_store_close(store))

  migration_files <- schema_migration_files()
  apply_migration <- function(migration_id, target_pool = store$pool) {
    migration <- migration_files[[match(
      migration_id,
      vapply(migration_files, `[[`, character(1), "migration_id")
    )]]
    statements <- Filter(
      nzchar,
      trimws(strsplit(migration$sql, ";", fixed = TRUE)[[1]])
    )
    for (statement in statements) {
      DBI::dbExecute(target_pool, statement)
    }
  }
  apply_migration("002_agent_runs")
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO agent_runs (",
      paste(
        "run_id, reader_id, kind, request_key, status, pinned_inputs,",
        "requested_at, updated_at"
      ),
      ") VALUES ('legacy-run', 'reader-1', 'conversation',",
      "'legacy-question', 'completed', '{}'::jsonb, now(), now())"
    )
  )
  apply_migration("003_agent_run_question_kind")
  migrated_kind <- DBI::dbGetQuery(
    store$pool,
    "SELECT kind FROM agent_runs WHERE run_id = 'legacy-run'"
  )$kind
  testthat::expect_identical(migrated_kind, "question")
  constraint <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT pg_get_constraintdef(oid) AS definition",
      "FROM pg_constraint",
      "WHERE conname = 'agent_runs_kind_check'",
      "AND conrelid = 'agent_runs'::regclass"
    )
  )$definition
  testthat::expect_match(constraint, "question", fixed = TRUE)
  testthat::expect_no_match(constraint, "conversation", fixed = TRUE)
  DBI::dbExecute(store$pool, "DROP TABLE IF EXISTS orientations")
  DBI::dbExecute(store$pool, "DROP TABLE agent_runs")

  DBI::dbExecute(
    store$pool,
    "CREATE TABLE unrelated_records (record_id integer PRIMARY KEY)"
  )
  store_apply_schema(store)
  unrelated <- DBI::dbGetQuery(
    store$pool,
    "SELECT to_regclass('unrelated_records')::text AS relation"
  )
  testthat::expect_identical(unrelated$relation, "unrelated_records")

  DBI::dbExecute(store$pool, "DROP TABLE subscription_groups")
  DBI::dbExecute(store$pool, "DROP TABLE feed_groups")
  DBI::dbExecute(
    store$pool,
    "DROP FUNCTION subscription_folder_group() CASCADE"
  )
  DBI::dbExecute(store$pool, "DROP TABLE schema_migrations")
  DBI::dbExecute(store$pool, "DROP TABLE feed_url_aliases")
  DBI::dbExecute(store$pool, "DROP TABLE feed_poll_outcomes")
  DBI::dbExecute(store$pool, "DROP TABLE feed_poll_runs")
  DBI::dbExecute(store$pool, "DROP TABLE article_preparations")
  DBI::dbExecute(store$pool, "DROP TABLE reader_capture_credentials")
  DBI::dbExecute(store$pool, "DROP TABLE reader_document_selections")
  DBI::dbExecute(
    store$pool,
    paste(
      "ALTER TABLE public_document_heads",
      "DROP CONSTRAINT public_document_heads_document_fk"
    )
  )
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE public_document_heads DROP COLUMN ownership_key"
  )
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE public_document_heads RENAME TO entry_document_heads"
  )
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE documents DROP CONSTRAINT documents_selection_key"
  )
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE documents DROP CONSTRAINT documents_scope_check"
  )
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE documents DROP CONSTRAINT documents_reader_fk"
  )
  DBI::dbExecute(store$pool, "ALTER TABLE documents DROP COLUMN ownership_key")
  DBI::dbExecute(store$pool, "ALTER TABLE documents DROP COLUMN reader_id")
  DBI::dbExecute(store$pool, "DROP TABLE subscriptions CASCADE")
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE entry_state DROP COLUMN feed_id CASCADE"
  )
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE entry_state RENAME COLUMN reader_id TO actor_id"
  )
  DBI::dbExecute(store$pool, "DROP INDEX entry_state_reader_idx")
  DBI::dbExecute(
    store$pool,
    paste(
      "CREATE INDEX entry_state_actor_idx",
      "ON entry_state (actor_id, read_at, starred, saved)"
    )
  )
  DBI::dbExecute(store$pool, "ALTER TABLE events DROP COLUMN feed_id CASCADE")
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE events RENAME COLUMN reader_id TO actor_id"
  )
  DBI::dbExecute(store$pool, "DROP INDEX events_reader_time_idx")
  DBI::dbExecute(
    store$pool,
    paste(
      "CREATE INDEX events_actor_time_idx",
      "ON events (actor_id, happened_at DESC)"
    )
  )
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE entries DROP CONSTRAINT entries_feed_entry_key"
  )
  DBI::dbExecute(store$pool, "DROP TABLE reader_identity_events")
  DBI::dbExecute(store$pool, "DROP TABLE reader_admission_requests")
  DBI::dbExecute(store$pool, "DROP TABLE reader_external_identities")
  DBI::dbExecute(store$pool, "DROP TABLE reader_feedback")
  DBI::dbExecute(store$pool, "DROP TABLE reader_memory_index")
  DBI::dbExecute(store$pool, "DROP TABLE readers CASCADE")
  DBI::dbExecute(
    store$pool,
    "DROP TABLE orientation_destination_settings"
  )
  DBI::dbExecute(store$pool, "DROP TABLE deferred_reader_questions")
  DBI::dbExecute(store$pool, "DROP TABLE IF EXISTS orientations")
  DBI::dbExecute(store$pool, "DROP TABLE agent_runs")
  DBI::dbExecute(store$pool, "DROP TABLE subscription_preferences")
  DBI::dbExecute(
    store$pool,
    "ALTER TABLE entry_state DROP COLUMN read_reason"
  )
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO feeds (feed_id, feed_url, title)",
      "VALUES ('legacy-feed', 'https://example.com/feed', 'Legacy feed')"
    )
  )
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO entries (entry_id, feed_id, external_id, url, title)",
      paste(
        "VALUES ('legacy-entry', 'legacy-feed', 'legacy-entry',",
        "'https://example.com/story', 'Legacy story')"
      )
    )
  )
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO entry_state (",
      "actor_id, entry_id, read_at, last_opened_at",
      ") VALUES ('reader-legacy', 'legacy-entry', now(), now())"
    )
  )

  store_apply_schema(store)
  store_apply_schema(store)

  migrations <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT migration_id, checksum FROM schema_migrations",
      "ORDER BY migration_id"
    )
  )
  testthat::expect_identical(
    migrations$migration_id,
    c(
      "001_init",
      "002_agent_runs",
      "003_agent_run_question_kind",
      "004_orientations",
      "005_orientation_data_destination_settings",
      "006_deferred_reader_questions",
      "007_agent_run_response",
      "008_reader_identities",
      "009_reader_library",
      "010_reader_documents",
      "011_feed_polling",
      "012_article_preparation",
      "013_feed_groups",
      "014_reader_feedback",
      "015_entry_previews",
      "016_reader_memory",
      "017_feed_url_aliases"
    )
  )
  testthat::expect_match(migrations$checksum, "^[0-9a-f]{64}$")
  legacy_state <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT read_reason FROM entry_state",
      "WHERE reader_id = 'reader-legacy' AND entry_id = 'legacy-entry'"
    )
  )
  testthat::expect_identical(legacy_state$read_reason, "opened")
  preferences <- DBI::dbGetQuery(
    store$pool,
    "SELECT to_regclass('subscription_preferences')::text AS relation"
  )
  testthat::expect_identical(
    preferences$relation,
    "subscription_preferences"
  )
  subscriptions <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT reader_id, feed_id, folder, status FROM subscriptions",
      "WHERE reader_id = 'reader-legacy'"
    )
  )
  testthat::expect_identical(
    subscriptions[c("reader_id", "feed_id", "folder", "status")],
    data.frame(
      reader_id = "reader-legacy",
      feed_id = "legacy-feed",
      folder = "Unsorted",
      status = "active"
    )
  )
  for (reader_id in c(
    "reader-1",
    "reader-cancelling",
    "reader-cancelling-recovery",
    "reader-claim",
    "reader-claim-failed",
    "reader-pending",
    "reader-pending-recovery",
    "reader-priority",
    "reader-recovery",
    "reader-restart",
    "reader-restart-cancelling",
    "reader-restart-running"
  )) {
    store_ensure_reader(store, reader_id)
  }

  partial_schema_name <- paste0(
    "rill_partial_",
    substr(rill_id(Sys.getpid(), Sys.time(), stats::runif(1)), 1L, 16L)
  )
  partial_schema_identifier <- DBI::dbQuoteIdentifier(
    admin,
    partial_schema_name
  )
  DBI::dbExecute(
    admin,
    paste("CREATE SCHEMA", partial_schema_identifier)
  )
  withr::defer(
    DBI::dbExecute(
      admin,
      paste("DROP SCHEMA", partial_schema_identifier, "CASCADE")
    )
  )
  partial_connection_args <- postgres_connection_args(database_url)
  partial_connection_args$options <- paste0(
    "-csearch_path=",
    partial_schema_name
  )
  partial_pool <- do.call(
    pool::dbPool,
    c(
      list(drv = RPostgres::Postgres()),
      partial_connection_args,
      list(minSize = 1, maxSize = 2, idleTimeout = 60)
    )
  )
  partial_store <- structure(
    list(mode = "postgres", pool = partial_pool),
    class = "rill_store"
  )
  withr::defer(rill_store_close(partial_store))
  apply_migration("001_init", partial_store$pool)
  DBI::dbExecute(
    partial_store$pool,
    "ALTER TABLE entry_state DROP COLUMN read_reason"
  )
  testthat::expect_error(
    store_apply_schema(partial_store),
    class = "rill_schema_incompatible"
  )
  partial_ledger <- DBI::dbGetQuery(
    partial_store$pool,
    "SELECT to_regclass('schema_migrations')::text AS relation"
  )
  testthat::expect_identical(partial_ledger$relation, NA_character_)

  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  pinned_inputs <- list(
    submission_id = "ask-rill-message-17",
    entry_id = "entry-1",
    document_id = "document-1",
    document_content_hash = strrep("a", 64L),
    document_record_hash = strrep("b", 64L),
    research_scope = list(
      kind = "selected_document",
      document_ids = "document-1"
    ),
    data_destination = "OpenAI",
    question = "What is the main claim?",
    model = "gpt-5.4",
    policy_version = "ask-rill-v1",
    limits = list(
      wall_time_seconds = 300,
      max_requests = 8L,
      max_tool_calls = 16L,
      max_total_tokens = 128000L,
      max_output_tokens = 8000L,
      max_cost_usd = 2
    )
  )
  first <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = pinned_inputs,
    requested_at = requested_at
  )
  testthat::expect_equal(first$lease_expires_at, requested_at + 30)
  replay <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = pinned_inputs[rev(names(pinned_inputs))],
    requested_at = requested_at + 20
  )

  testthat::expect_identical(replay, first)
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", first$run_id),
    first
  )
  testthat::expect_error(
    store_start_agent_run(
      store,
      reader_id = "reader-1",
      kind = "question",
      request_key = "ask-rill-message-17",
      pinned_inputs = list(document_id = "different-document")
    ),
    class = "rill_agent_run_replay_conflict"
  )
  testthat::expect_error(
    store_start_agent_run(
      store,
      reader_id = "reader-1",
      kind = "orientation",
      request_key = "orientation-library-41",
      pinned_inputs = list(document_id = "document-2"),
      requested_at = requested_at + 1
    ),
    class = "rill_agent_run_conflict"
  )

  claimed <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = first$run_id,
    worker_id = "worker-1",
    started_at = requested_at + 1,
    lease_expires_at = requested_at + 61
  )
  testthat::expect_identical(claimed$status, "running")
  testthat::expect_identical(claimed$worker_id, "worker-1")

  responded <- store_record_agent_run_response(
    store,
    reader_id = "reader-1",
    run_id = first$run_id,
    worker_id = "worker-1",
    response_text = "The complete response",
    updated_at = requested_at + 1.5
  )
  testthat::expect_identical(
    responded$response_text,
    "The complete response"
  )

  completed <- store_finish_agent_run(
    store,
    reader_id = "reader-1",
    run_id = first$run_id,
    worker_id = "worker-1",
    status = "completed",
    usage = list(requests = 1L, output_tokens = 42L),
    terminal_reason = "complete",
    deputy_run_id = "deputy-run-17",
    finished_at = requested_at + 2
  )
  testthat::expect_identical(completed$status, "completed")
  testthat::expect_null(completed$lease_expires_at)
  testthat::expect_equal(
    completed$usage[c("requests", "output_tokens")],
    list(requests = 1, output_tokens = 42)
  )
  testthat::expect_identical(completed$terminal_reason, "complete")
  testthat::expect_identical(completed$deputy_run_id, "deputy-run-17")
  testthat::expect_identical(
    completed$response_text,
    "The complete response"
  )
  completed <- store_record_agent_run_response(
    store,
    reader_id = "reader-1",
    run_id = first$run_id,
    worker_id = "worker-1",
    response_text = "The final complete response",
    updated_at = requested_at + 2.5
  )
  testthat::expect_identical(
    completed$response_text,
    "The final complete response"
  )
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", first$run_id),
    completed
  )

  second <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "question-library-42",
    pinned_inputs = list(document_id = "document-2"),
    requested_at = requested_at + 3
  )
  second <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = second$run_id,
    worker_id = "worker-1",
    lease_expires_at = requested_at + 120
  )
  cancelling <- store_request_agent_run_cancel(
    store,
    reader_id = "reader-1",
    run_id = second$run_id,
    requested_at = requested_at + 90
  )
  testthat::expect_identical(cancelling$status, "cancelling")
  rejected <- store_finish_agent_run(
    store,
    reader_id = "reader-1",
    run_id = second$run_id,
    worker_id = "worker-1",
    status = "completed",
    finished_at = requested_at + 90.5
  )
  testthat::expect_null(rejected)
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", second$run_id)$status,
    "cancelling"
  )
  cancelled <- store_finish_agent_run(
    store,
    reader_id = "reader-1",
    run_id = second$run_id,
    worker_id = "worker-1",
    status = "cancelled",
    finished_at = requested_at + 91
  )
  testthat::expect_identical(cancelled$status, "cancelled")

  priority <- store_start_agent_run(
    store,
    reader_id = "reader-priority",
    kind = "orientation",
    request_key = "orientation-priority",
    pinned_inputs = list(document_id = "document-priority"),
    requested_at = requested_at,
    worker_id = "other-session"
  )
  priority <- store_claim_agent_run(
    store,
    reader_id = "reader-priority",
    run_id = priority$run_id,
    worker_id = "other-session",
    started_at = requested_at + 1,
    lease_expires_at = requested_at + 120
  )
  prioritized_at <- requested_at + 2
  priority <- store_prioritize_reader_question(
    store,
    reader_id = "reader-priority",
    requested_at = prioritized_at
  )
  testthat::expect_identical(priority$status, "cancelling")
  testthat::expect_null(priority$terminal_reason)
  testthat::expect_null(priority$terminal_at)
  testthat::expect_identical(priority$worker_id, "other-session")
  testthat::expect_identical(
    priority$lease_expires_at,
    requested_at + 120
  )
  testthat::expect_error(
    store_start_agent_run(
      store,
      reader_id = "reader-priority",
      kind = "question",
      request_key = "question-before-orientation-stops",
      pinned_inputs = list(document_id = "document-priority"),
      requested_at = prioritized_at
    ),
    class = "rill_agent_run_conflict"
  )
  priority <- store_finish_agent_run(
    store,
    reader_id = "reader-priority",
    run_id = priority$run_id,
    worker_id = "other-session",
    status = "cancelled",
    terminal_reason = "reader_question",
    finished_at = prioritized_at + 1
  )
  priority <- store_enrich_terminal_agent_run(
    store,
    reader_id = "reader-priority",
    run_id = priority$run_id,
    worker_id = "other-session",
    usage = list(requests = 1L),
    deputy_run_id = "deputy-orientation-late",
    updated_at = prioritized_at + 1
  )
  testthat::expect_identical(priority$usage$requests, 1L)
  testthat::expect_identical(
    priority$deputy_run_id,
    "deputy-orientation-late"
  )
  priority_question <- store_start_agent_run(
    store,
    reader_id = "reader-priority",
    kind = "question",
    request_key = "question-after-orientation",
    pinned_inputs = list(document_id = "document-priority"),
    requested_at = prioritized_at
  )
  testthat::expect_identical(priority_question$status, "pending")
  store_request_agent_run_cancel(
    store,
    reader_id = "reader-priority",
    run_id = priority_question$run_id,
    requested_at = prioritized_at + 1
  )

  timed_out <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-timeout",
    pinned_inputs = pinned_inputs
  )
  timed_out <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = timed_out$run_id,
    worker_id = "worker-1",
    lease_expires_at = requested_at + 120
  )
  timed_out <- store_finish_agent_run(
    store,
    reader_id = "reader-1",
    run_id = timed_out$run_id,
    worker_id = "worker-1",
    status = "failed",
    terminal_reason = "wall_time_limit",
    finished_at = requested_at + 92
  )
  settled <- store_enrich_timed_out_agent_run(
    store,
    reader_id = "reader-1",
    run_id = timed_out$run_id,
    worker_id = "worker-1",
    usage = list(requests = 1L, output_tokens = 12L),
    deputy_run_id = "deputy-run-time-limited",
    updated_at = requested_at + 93
  )
  testthat::expect_identical(settled$status, "failed")
  testthat::expect_identical(settled$terminal_reason, "wall_time_limit")
  testthat::expect_identical(settled$terminal_at, timed_out$terminal_at)
  testthat::expect_identical(
    settled$deputy_run_id,
    "deputy-run-time-limited"
  )
  testthat::expect_equal(
    settled$usage[c("requests", "output_tokens")],
    list(requests = 1, output_tokens = 12)
  )
  duplicate <- store_enrich_timed_out_agent_run(
    store,
    reader_id = "reader-1",
    run_id = timed_out$run_id,
    worker_id = "worker-1",
    usage = list(requests = 1L, output_tokens = 12L),
    deputy_run_id = "deputy-run-time-limited",
    updated_at = requested_at + 94
  )
  testthat::expect_identical(
    duplicate$deputy_run_id,
    settled$deputy_run_id
  )
  rejected <- store_enrich_timed_out_agent_run(
    store,
    reader_id = "reader-1",
    run_id = timed_out$run_id,
    worker_id = "worker-1",
    usage = list(requests = 99L),
    deputy_run_id = "different-deputy-run",
    updated_at = requested_at + 95
  )
  testthat::expect_null(rejected)

  pending <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-18",
    pinned_inputs = list(document_id = "document-3")
  )
  pending_cancelled <- store_request_agent_run_cancel(
    store,
    reader_id = "reader-1",
    run_id = pending$run_id,
    requested_at = requested_at + 92
  )
  testthat::expect_identical(pending_cancelled$status, "cancelled")
  testthat::expect_identical(
    pending_cancelled$terminal_reason,
    "cancelled_before_start"
  )
  testthat::expect_null(pending_cancelled$lease_expires_at)

  unclaimed <- store_start_agent_run(
    store,
    reader_id = "reader-claim-failed",
    kind = "question",
    request_key = "unclaimed-question",
    pinned_inputs = list(document_id = "document-unclaimed"),
    requested_at = requested_at,
    worker_id = "worker-claim-failed"
  )
  unclaimed <- store_fail_unstarted_agent_run(
    store,
    reader_id = "reader-claim-failed",
    run_id = unclaimed$run_id,
    worker_id = "worker-claim-failed",
    phase = "start",
    terminal_reason = "claim_error:test_database_error",
    failed_at = requested_at + 1
  )
  testthat::expect_identical(unclaimed$status, "failed")
  testthat::expect_identical(
    unclaimed$terminal_reason,
    "claim_error:test_database_error"
  )
  testthat::expect_null(
    store_fail_unstarted_agent_run(
      store,
      reader_id = "reader-claim-failed",
      run_id = unclaimed$run_id,
      worker_id = "worker-claim-failed",
      phase = "start",
      terminal_reason = "claim_failed",
      failed_at = requested_at + 2
    )
  )
  after_claim_failure <- store_start_agent_run(
    store,
    reader_id = "reader-claim-failed",
    kind = "question",
    request_key = "after-claim-failure",
    pinned_inputs = list(document_id = "document-after-claim-failure"),
    requested_at = requested_at + 2
  )
  testthat::expect_identical(after_claim_failure$status, "pending")
  store_request_agent_run_cancel(
    store,
    reader_id = "reader-claim-failed",
    run_id = after_claim_failure$run_id,
    requested_at = requested_at + 3
  )

  expired <- store_start_agent_run(
    store,
    reader_id = "reader-recovery",
    kind = "question",
    request_key = "expired-question",
    pinned_inputs = list(document_id = "document-expired"),
    requested_at = requested_at
  )
  expired <- store_claim_agent_run(
    store,
    reader_id = "reader-recovery",
    run_id = expired$run_id,
    worker_id = "expired-process",
    started_at = requested_at,
    lease_expires_at = requested_at + 1
  )
  expired_cancelling <- store_start_agent_run(
    store,
    reader_id = "reader-cancelling-recovery",
    kind = "question",
    request_key = "expired-cancelling-question",
    pinned_inputs = list(document_id = "document-expired-cancelling"),
    requested_at = requested_at
  )
  expired_cancelling <- store_claim_agent_run(
    store,
    reader_id = "reader-cancelling-recovery",
    run_id = expired_cancelling$run_id,
    worker_id = "expired-cancelling-process",
    started_at = requested_at,
    lease_expires_at = requested_at + 1
  )
  expired_cancelling <- store_request_agent_run_cancel(
    store,
    reader_id = "reader-cancelling-recovery",
    run_id = expired_cancelling$run_id,
    requested_at = requested_at + 0.5
  )
  expired_pending <- store_start_agent_run(
    store,
    reader_id = "reader-pending-recovery",
    kind = "orientation",
    request_key = "expired-pending-orientation",
    pinned_inputs = list(document_id = "document-pending"),
    requested_at = requested_at - 30
  )
  expired_recovery <- store_interrupt_expired_agent_runs(
    store,
    recovered_at = requested_at + 2
  )
  testthat::expect_setequal(
    vapply(expired_recovery, `[[`, character(1), "run_id"),
    c(expired$run_id, expired_cancelling$run_id, expired_pending$run_id)
  )
  expired <- store_get_agent_run(store, "reader-recovery", expired$run_id)
  testthat::expect_identical(expired$status, "interrupted")
  testthat::expect_identical(expired$terminal_reason, "lease_expired")
  process_recovery <- store_interrupt_agent_runs(
    store,
    recovery = "process_restart",
    recovered_at = requested_at + 3
  )
  testthat::expect_length(process_recovery, 0L)
  replacement <- store_start_agent_run(
    store,
    reader_id = "reader-recovery",
    kind = "question",
    request_key = "replacement-question",
    pinned_inputs = list(document_id = "document-replacement"),
    requested_at = requested_at + 2
  )
  expired <- store_get_agent_run(store, "reader-recovery", expired$run_id)
  testthat::expect_identical(expired$status, "interrupted")
  testthat::expect_identical(expired$terminal_reason, "lease_expired")
  testthat::expect_identical(replacement$status, "pending")
  pending_replacement <- store_start_agent_run(
    store,
    reader_id = "reader-pending-recovery",
    kind = "question",
    request_key = "question-after-pending-recovery",
    pinned_inputs = list(document_id = "document-pending"),
    requested_at = requested_at + 2
  )
  testthat::expect_identical(pending_replacement$status, "pending")
  store_request_agent_run_cancel(
    store,
    reader_id = "reader-pending-recovery",
    run_id = pending_replacement$run_id,
    requested_at = requested_at + 3
  )

  running <- store_start_agent_run(
    store,
    reader_id = "reader-restart-running",
    kind = "question",
    request_key = "running-question",
    pinned_inputs = list(document_id = "document-running"),
    requested_at = requested_at
  )
  running <- store_claim_agent_run(
    store,
    reader_id = "reader-restart-running",
    run_id = running$run_id,
    worker_id = "previous-process",
    started_at = requested_at,
    lease_expires_at = requested_at + 3600
  )
  cancelling <- store_start_agent_run(
    store,
    reader_id = "reader-restart-cancelling",
    kind = "question",
    request_key = "cancelling-question",
    pinned_inputs = list(document_id = "document-cancelling"),
    requested_at = requested_at
  )
  cancelling <- store_claim_agent_run(
    store,
    reader_id = "reader-restart-cancelling",
    run_id = cancelling$run_id,
    worker_id = "previous-process",
    started_at = requested_at,
    lease_expires_at = requested_at + 3600
  )
  cancelling <- store_request_agent_run_cancel(
    store,
    reader_id = "reader-restart-cancelling",
    run_id = cancelling$run_id,
    requested_at = requested_at + 5
  )
  restarted <- store_interrupt_agent_runs(
    store,
    recovery = "process_restart",
    recovered_at = requested_at + 10
  )
  testthat::expect_setequal(
    vapply(restarted, `[[`, character(1), "run_id"),
    c(replacement$run_id, running$run_id, cancelling$run_id)
  )
  testthat::expect_identical(
    vapply(restarted, `[[`, character(1), "status"),
    rep("interrupted", 3L)
  )
  testthat::expect_identical(
    vapply(restarted, `[[`, character(1), "terminal_reason"),
    rep("process_restarted", 3L)
  )
  testthat::expect_length(
    store_interrupt_agent_runs(
      store,
      recovery = "process_restart",
      recovered_at = requested_at + 11
    ),
    0L
  )

  original_checksum <- migrations$checksum[[1L]]
  DBI::dbExecute(
    store$pool,
    paste(
      "UPDATE schema_migrations SET checksum = 'changed'",
      "WHERE migration_id = '001_init'"
    )
  )
  testthat::expect_error(
    store_apply_schema(store),
    class = "rill_schema_drift"
  )
  DBI::dbExecute(
    store$pool,
    paste(
      "UPDATE schema_migrations SET checksum = $1",
      "WHERE migration_id = '001_init'"
    ),
    params = list(original_checksum)
  )
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO schema_migrations (migration_id, checksum)",
      "VALUES ('999_future', $1)"
    ),
    params = list(strrep("0", 64L))
  )
  testthat::expect_error(
    store_apply_schema(store),
    class = "rill_schema_newer"
  )
})

testthat::test_that("persisted runs retain exact lists of Reader Memory bases", {
  for (count in 0:2) {
    store <- local_orientation_backend_store("postgres", "reader")
    access <- reader_memory_access(store, "reader")
    records <- lapply(seq_len(count), function(index) {
      saved <- reader_memory_accept(
        access,
        reader_memory_propose(access, paste("Preference", index))
      )
      reader_memory_read(access, saved$memory_id)
    })
    basis <- lapply(records, `[[`, "basis")
    pinned <- list(question = "Use accepted context", reader_memory = basis)
    run <- store_start_agent_run(
      store,
      "reader",
      "question",
      "original",
      pinned
    )
    reopened <- store_get_agent_run(store, "reader", run$run_id)
    testthat::expect_type(reopened$pinned_inputs$reader_memory, "list")
    testthat::expect_identical(
      reader_memory_consult(access, reopened$pinned_inputs$reader_memory),
      records
    )
    deferred <- store_save_deferred_reader_question(
      store,
      "reader",
      "deferred",
      pinned
    )
    testthat::expect_identical(
      reader_memory_consult(access, deferred$pinned_inputs$reader_memory),
      records
    )
    store_claim_agent_run(
      store,
      "reader",
      run$run_id,
      "worker",
      lease_expires_at = Sys.time() + 60
    )
    store_finish_agent_run(store, "reader", run$run_id, "worker", "failed")
    retried <- store_retry_agent_run(store, "reader", run$run_id, "retry")
    testthat::expect_identical(
      reader_memory_consult(access, retried$pinned_inputs$reader_memory),
      records
    )
    if (count) {
      current <- records[[1L]]
      reader_memory_archive(
        access,
        current$memory_id,
        current$basis$decision,
        "archive-after-reload"
      )
      testthat::expect_error(
        reader_memory_consult(access, retried$pinned_inputs$reader_memory),
        class = "graft_artifact_error"
      )
    }
  }
})
