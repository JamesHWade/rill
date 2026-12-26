testthat::test_that("upgrading moves visible history and keeps replays intact", {
  store <- local_reader_recovery_database()()
  migrations <- schema_migration_files()
  ids <- vapply(migrations, `[[`, character(1), "migration_id")
  testthat::with_mocked_bindings(
    store_apply_schema(store, "reader"),
    schema_migration_files = \() migrations[ids < "023"]
  )
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO agent_runs (reader_id, run_id, kind, status, request_key,",
      "requested_at, updated_at, terminal_at, terminal_reason, pinned_inputs, response_text)",
      "SELECT 'reader', reason, 'question', 'completed', reason,",
      "now(), now(), now(), reason,",
      "jsonb_build_object('question', 'Visible?', 'document_id', 'story',",
      "'reader_memory', 'PRIVATE', 'history_run_ids', '[]'::jsonb), 'Visible.'",
      "FROM (VALUES ('complete'), ('max_tokens')) AS samples(reason)"
    )
  )
  store_apply_schema(store)
  store_apply_schema(store)
  rows <- DBI::dbGetQuery(store$pool, "SELECT * FROM conversation_exchanges")
  testthat::expect_identical(rows$run_id, "complete")
  testthat::expect_no_match(rows$display_inputs, "PRIVATE|history_run_ids")
  saved <- store_get_agent_run(store, "reader", "complete")
  testthat::expect_identical(saved$response_text, "Visible.")
  testthat::expect_identical(saved$pinned_inputs$question, "Visible?")
  testthat::expect_identical(saved$pinned_inputs$reader_memory, "PRIVATE")
  testthat::expect_identical(saved$pinned_inputs$history_run_ids, list())
  testthat::expect_null(store_get_agent_run(store, "other", "complete"))
  partial <- store_get_agent_run(store, "reader", "max_tokens")
  testthat::expect_identical(answer_is_partial(partial), TRUE)
  testthat::expect_identical(partial$response_text, "Visible.")
})

testthat::test_that("only the exchange stores the completed text", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    run <- feedback_test_run(store, "reader", "kept", Sys.time())
    if (backend == "postgres") {
      ledger <- DBI::dbGetQuery(
        store$pool,
        "SELECT row_to_json(a)::text AS bytes FROM agent_runs a"
      )
      saved <- DBI::dbGetQuery(
        store$pool,
        "SELECT row_to_json(x)::text AS bytes FROM conversation_exchanges x"
      )
    } else {
      ledger <- store$memory$agent_runs
      saved <- store$memory$exchanges
    }
    testthat::expect_no_match(
      agent_run_json(ledger),
      "Question kept|Answer kept"
    )
    testthat::expect_match(agent_run_json(saved), "Question kept")
    testthat::expect_match(agent_run_json(saved), "Answer kept")
    testthat::expect_no_match(agent_run_json(saved), "test-model")
    testthat::expect_identical(
      store_get_agent_run(store, "reader", run$run_id),
      run
    )
    testthat::expect_identical(
      store_get_latest_agent_run(store, "reader", "question", history = TRUE),
      run
    )
  }
})
