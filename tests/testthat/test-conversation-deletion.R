testthat::test_that("deletion is scoped, serialized, and cannot redispatch a stale request", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  entry <- sample_rill_data()$documents[[1L]]$entry_id
  fakes <- local_fake_reader_agents()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    doc <- store_get_document(store, reader, entry)
    id <- doc$document_id
    allow_test_questions(store, config)
    store_ensure_reader(store, "other")
    ask <- function(key, retry = NULL) {
      ask_rill(
        store,
        config,
        reader,
        "session",
        doc,
        "What?",
        key,
        retry_of = retry
      )
    }
    first <- ask("first")
    fakes$latest()$say("Private answer")
    fakes$latest()$end()
    wait_until(first$live$ended)
    run <- first$live$run
    target <- feedback_target(store, reader, "question", run)
    feedback_save(store, reader, target, "helpful")
    remove <- function(ids, actor = reader) {
      store_delete_questions(store, actor, id, ids)
    }
    testthat::expect_error(
      remove(run$run_id, "other"),
      class = "rill_agent_history_changed"
    )
    second <- ask("second")
    ids <- question_ids(store, reader, id)
    testthat::expect_length(ids, 2L)
    testthat::expect_error(remove(ids), class = "rill_agent_history_changed")
    fakes$latest()$fail()
    wait_until(second$live$ended)
    testthat::expect_error(
      remove(run$run_id),
      class = "rill_agent_history_changed"
    )
    testthat::expect_identical(remove(ids), 2L)
    testthat::expect_length(question_ids(store, reader, id), 0L)
    testthat::expect_length(
      store_list_question_agent_runs(store, reader, id, history = TRUE),
      0L
    )
    testthat::expect_null(store_get_latest_agent_run(
      store,
      reader,
      "question",
      "completed",
      history = TRUE
    ))
    testthat::expect_length(feedback_question_runs(store, reader), 0L)
    testthat::expect_length(store_list_reader_feedback(store, reader), 1L)
    testthat::expect_null(store_finish_agent_run(
      store,
      reader,
      run$run_id,
      "session",
      "completed",
      response_text = "Too late"
    ))
    agents <- length(fakes$agents)
    testthat::expect_error(ask("first"), class = "rill_agent_history_changed")
    testthat::expect_error(
      ask("retry", second$live$run),
      class = "rill_agent_history_changed"
    )
    testthat::expect_error(
      question_retry_history(store, reader, second$live$run$pinned_inputs, doc),
      class = "rill_agent_history_changed"
    )
    testthat::expect_error(
      store_start_agent_run(
        store,
        reader,
        "question",
        "late",
        second$run$pinned_inputs
      ),
      class = "rill_agent_history_changed"
    )
    testthat::expect_length(fakes$agents, agents)
    testthat::expect_equal(
      store_expire_agent_runs(store, Sys.time() + 31 * 86400),
      2
    )
    testthat::expect_error(ask("first"), class = "rill_agent_history_changed")
    testthat::expect_length(fakes$agents, agents)
    new <- ask("fresh")
    testthat::expect_length(new$run$pinned_inputs$history_run_ids, 0L)
    fakes$latest()$fail()
    wait_until(new$live$ended)
    store_disable_reader(store, reader, "operator:test", "Revoked")
    testthat::expect_error(
      remove(new$run$run_id),
      class = "rill_agent_history_changed"
    )
  }
})

testthat::test_that("only confirmation clears the panel and reopening the copy stays empty", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  doc <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()
  shiny::testServer(ask_rill_test_app(store, config), {
    open(doc)
    ask("Why?")
    fakes$latest()$say("Answer")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    session$setInputs(delete_questions = 1L)
    session$setInputs(cancel_delete_questions = 1L)
    testthat::expect_identical(panel$run()$status, "completed")
    session$setInputs(delete_questions = 2L)
    session$setInputs(confirm_delete_questions = 1L)
    testthat::expect_null(panel$run())
    testthat::expect_null(panel$last_answer())
    open(NULL)
    open(doc)
    testthat::expect_length(chat$messages, 0L)
  })
})

testthat::test_that("a deleted answer cannot be saved from a stale rating dialog", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  reader <- config$actor_id
  doc <- store$memory$documents[[1L]]
  allow_test_questions(store, config)
  fakes <- local_fake_reader_agents()
  asked <- ask_rill(store, config, reader, "session", doc, "Why?", "key")
  fakes$latest()$say("Answer")
  fakes$latest()$end()
  wait_until(asked$live$ended)
  shiny::testServer(rill_server(config, store), {
    ask_rill_session$run(asked$live$run)
    session$setInputs(rate_response = asked$run$run_id)
    testthat::expect_identical(
      feedback_controller$pending()$snapshot$run_id,
      asked$run$run_id
    )
    store_delete_questions(store, reader, doc$document_id, asked$run$run_id)
    session$setInputs(feedback_rating = "helpful", feedback_save = 1L)
    testthat::expect_null(feedback_controller$pending())
    testthat::expect_length(store_list_reader_feedback(store, reader), 0L)
    testthat::expect_null(ask_rill_session$last_answer())
  })
})
