testthat::test_that("expiry keeps history, ratings and current picks independent of execution", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  entry <- sample_rill_data()$documents[[1L]]$entry_id
  fakes <- local_fake_reader_agents()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    doc <- store_get_document(store, reader, entry)
    allow_test_questions(store, config)
    original_start <- store_start_agent_run
    picks <- testthat::with_mocked_bindings(
      seed_orientation_backend(store, reader),
      store_start_agent_run = function(..., pinned_inputs) {
        pinned_inputs$model <- "test-model"
        original_start(..., pinned_inputs = pinned_inputs)
      }
    )
    rating <- feedback_target(store, reader, "orientation", picks)
    feedback_save(store, reader, rating, "helpful")
    ask <- function(key) {
      ask_rill(store, config, reader, "session", doc, "What?", key)
    }
    first <- ask("first")
    fakes$latest()$cite("Rill is a feed reader.")
    fakes$latest()$say("Rill is a feed reader. [^1]")
    fakes$latest()$end()
    wait_until(first$live$ended)
    run <- first$live$run
    target <- feedback_target(store, reader, "question", run)
    feedback_save(store, reader, target, "helpful")
    later <- Sys.time() + 31 * 86400
    testthat::expect_equal(store_expire_agent_runs(store, later), 1)
    testthat::expect_equal(store_expire_agent_runs(store, later), 0)
    testthat::expect_null(store_get_agent_run(store, reader, run$run_id))
    testthat::expect_null(store_get_agent_run(
      store,
      "other",
      run$run_id,
      history = TRUE
    ))
    latest <- store_get_latest_agent_run(
      store,
      reader,
      "question",
      "completed",
      history = TRUE
    )
    testthat::expect_identical(latest$archived, TRUE)
    testthat::expect_match(answer_message(latest, doc), "rill-passage")
    testthat::expect_identical(
      answer_message(latest, doc),
      answer_message(run, doc)
    )
    testthat::expect_null(latest$pinned_inputs$model)
    again <- feedback_target(store, reader, "question", latest)
    testthat::expect_identical(again$target_id, target$target_id)
    reopened <- feedback_target(store, reader, "orientation", picks)
    testthat::expect_identical(reopened$target_id, rating$target_id)
    testthat::expect_identical(reopened$snapshot$provenance$model, "test-model")
    changed <- picks
    changed$introduction <- "An updated interpretation."
    testthat::expect_identical(
      identical(
        feedback_target(store, reader, "orientation", changed)$target_id,
        rating$target_id
      ),
      FALSE
    )
    feedback_save(store, reader, reopened, "not_helpful")
    testthat::expect_length(store_list_reader_feedback(store, reader), 2L)
    feedback_withdraw(store, reader, reopened$target_id)
    testthat::expect_null(store_list_reader_feedback(store, reader)[[
      rating$target_id
    ]])
    testthat::expect_length(
      store_list_question_agent_runs(store, reader, doc$document_id),
      0L
    )
    testthat::expect_error(ask("first"), class = "rill_agent_history_changed")
    reference <- store_get_agent_run(store, reader, picks$agent_run_id)
    testthat::expect_length(reference$pinned_inputs, 0L)
    testthat::expect_identical(
      reference$terminal_reason,
      "orientation_reference"
    )
    card <- picks$cards[[1L]]
    dismissed <- store_dismiss_orientation_card(
      store,
      reader,
      card$card_id,
      picks$revision_id,
      card$rationale_hash
    )
    testthat::expect_identical(dismissed$card_id, card$card_id)
    testthat::expect_identical(
      store_delete_questions(store, reader, doc$document_id, run$run_id),
      1L
    )
    testthat::expect_null(store_get_agent_run(
      store,
      reader,
      run$run_id,
      history = TRUE
    ))
    testthat::expect_length(store_list_reader_feedback(store, reader), 1L)
    agents <- length(fakes$agents)
    testthat::expect_error(ask("first"), class = "rill_agent_history_changed")
    testthat::expect_length(fakes$agents, agents)
  }
})

testthat::test_that("only terminal Runs beyond the cutoff and outside live Retry expire", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    now <- as.POSIXct("2026-06-01 12:00:00", tz = "UTC")
    cutoff <- now - 30 * 86400
    previous <- feedback_test_run(store, "reader", "earlier", cutoff - 2)
    failed <- store_begin_agent_run(
      store,
      "reader",
      "question",
      "failed",
      list(question = "Why?", history_run_ids = list(previous$run_id)),
      worker_id = "test",
      wall_time_seconds = 60
    )
    store_finish_agent_run(
      store,
      "reader",
      failed$run_id,
      "test",
      "failed",
      finished_at = cutoff
    )
    retry <- store_start_agent_run(
      store,
      "reader",
      "question",
      "retry",
      failed$pinned_inputs,
      requested_at = now,
      retry_of_run_id = failed$run_id
    )
    testthat::expect_equal(store_expire_agent_runs(store, now), 0)
    testthat::expect_identical(
      store_get_active_agent_run(store, "reader", "question")$run_id,
      retry$run_id
    )
    store_request_agent_run_cancel(store, "reader", retry$run_id)
    testthat::expect_equal(store_expire_agent_runs(store, now - 1), 0)
    testthat::expect_equal(store_expire_agent_runs(store, now), 2)
    testthat::expect_null(
      store_get_agent_run(store, "reader", retry$run_id)$retry_of_run_id
    )
    testthat::expect_null(store_get_agent_run(store, "reader", failed$run_id))
    testthat::expect_identical(
      store_get_agent_run(
        store,
        "reader",
        previous$run_id,
        history = TRUE
      )$response_text,
      "Answer earlier"
    )
  }
})

testthat::test_that("a deletion before the retention upgrade still blocks replay", {
  store <- local_reader_recovery_database()()
  migrations <- schema_migration_files()
  ids <- vapply(migrations, `[[`, character(1), "migration_id")
  testthat::with_mocked_bindings(
    store_apply_schema(store, "reader"),
    schema_migration_files = \() migrations[ids < "024"]
  )
  store_ensure_reader(store, "reader")
  DBI::dbExecute(
    store$pool,
    paste(
      "INSERT INTO agent_runs (reader_id, run_id, kind, request_key, status,",
      "pinned_inputs, requested_at, updated_at, terminal_at, terminal_reason)",
      "VALUES ('reader', 'old', 'question', 'old-request', 'cancelled',",
      "'{}'::jsonb, now(), now(), now(), 'conversation_deleted')"
    )
  )
  store_apply_schema(store, "reader")
  testthat::expect_equal(
    store_expire_agent_runs(store, Sys.time() + 31 * 86400),
    1
  )
  testthat::expect_error(
    check_question_request(store, "reader", "old"),
    class = "rill_agent_history_changed"
  )
  testthat::expect_null(check_question_request(store, "other", "old"))
  keys <- DBI::dbGetQuery(store$pool, "SELECT * FROM deleted_question_keys")
  testthat::expect_named(keys, c("reader_id", "fingerprint"))
  testthat::expect_length(keys$fingerprint[[1L]], 32L)
})
