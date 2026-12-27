testthat::test_that("the live panel reopens and edits only the selected conversation", {
  withr::local_envvar(DATABASE_URL = "", OPENAI_API_KEY = "secret-key-marker")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  entry <- sample_rill_data()$documents[[1L]]$entry_id
  fakes <- local_fake_reader_agents()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    doc <- store_get_document(store, reader, entry)
    id <- doc$document_id
    index <- \() conversation_index(store, reader, id)
    saved <- new.env(parent = emptyenv())
    shiny::testServer(ask_rill_test_app(store, config), {
      open(doc)
      answer <- function(text) {
        fakes$latest()$say(text)
        fakes$latest()$end()
        wait_until(\() agent_run_ended(panel$run()), session)
        panel$run()
      }
      ask("First question?")
      fakes$latest()$say("private draft marker")
      fakes$latest()$cite("Rill is a feed reader.")
      saved$first <- answer("Rill is a feed reader. [^1]")
      first <- conversation_id(saved$first)
      testthat::expect_identical(index()[[first]]$run_ids, saved$first$run_id)
      session$setInputs(
        reader_chat_history_rename = list(id = first, title = "Details")
      )
      testthat::expect_identical(index()[[first]]$title, "Details")

      session$setInputs(reader_chat_history_new = 1L)
      testthat::expect_null(panel$run())
      ask("Second question?")
      testthat::expect_length(fakes$latest()$turns, 0L)
      saved$second <- answer("Second answer.")
      second <- conversation_id(saved$second)
      testthat::expect_setequal(names(index()), c(first, second))
      session$setInputs(reader_chat_history_select = list(id = first))
      testthat::expect_identical(panel$run()$run_id, saved$first$run_id)
      ask("More detail?")
      testthat::expect_identical(
        fakes$latest()$turns[[1L]]@text,
        "First question?"
      )
      testthat::expect_length(fakes$latest()$turns, 2L)
      fakes$latest()$say("interrupted marker")
      session$setInputs(reader_chat_history_select = list(id = second))
      testthat::expect_identical(panel$run()$run_id, saved$second$run_id)
      session$setInputs(reader_chat_cancel = TRUE)
      testthat::expect_length(fakes$latest()$interrupts, 0L)
      session$setInputs(stop_other_answer = 1L)
      testthat::expect_identical(fakes$latest()$interrupts, "reader_cancelled")
      fakes$latest()$end("reader_cancelled")
      wait_until(
        \() is.null(live_agent_run(store, reader, "question")),
        session
      )
      testthat::expect_identical(panel$run()$run_id, saved$second$run_id)
      testthat::expect_identical(index()[[first]]$run_ids, saved$first$run_id)

      ask("Follow up?")
      testthat::expect_identical(
        fakes$latest()$turns[[1L]]@text,
        "Second question?"
      )
      saved$follow <- answer("More.")
      testthat::expect_identical(
        index()[[second]]$run_ids,
        c(saved$second$run_id, saved$follow$run_id)
      )
    })
    bytes <- if (backend == "postgres") {
      DBI::dbGetQuery(
        store$pool,
        "SELECT row_to_json(x)::text AS data FROM conversation_exchanges x"
      )$data
    } else {
      store$memory$exchanges
    }
    testthat::expect_length(bytes, 3L)
    testthat::expect_match(agent_run_json(bytes), "Details")
    testthat::expect_no_match(
      agent_run_json(bytes),
      "private draft|interrupted marker|Instructions|secret-key-marker|history_run_ids|deputy-run|ToolResult|display-only|test-model"
    )
    testthat::expect_identical(
      grepl(doc$markdown, agent_run_json(bytes), fixed = TRUE),
      FALSE
    )
    later <- Sys.time() + 31 * 86400
    testthat::expect_equal(store_expire_agent_runs(store, later), 4)
    count <- length(fakes$agents)
    shiny::testServer(ask_rill_test_app(store, config), {
      open(doc)
      first <- conversation_id(saved$first)
      session$setInputs(reader_chat_history_select = list(id = first))
      testthat::expect_identical(panel$run()$run_id, saved$first$run_id)
      testthat::expect_match(answer_message(panel$run(), doc), "rill-passage")
      testthat::expect_identical(index()[[first]]$title, "Details")
      session$setInputs(reader_chat_history_delete = list(id = first))
      testthat::expect_null(index()[[first]])
      session$setInputs(reader_chat_history_new = 1L)
      testthat::expect_identical(names(index()), conversation_id(saved$second))
      testthat::expect_identical(
        panel$last_answer()$run_id,
        saved$follow$run_id
      )
      testthat::expect_length(fakes$agents, count)
      testthat::expect_error(
        ask_rill(
          store,
          config,
          reader,
          "stale",
          doc,
          "Again?",
          "stale",
          previous = saved$first
        ),
        class = "rill_agent_history_changed"
      )
      testthat::expect_length(fakes$latest()$asked, 0L)
    })
  }
})

testthat::test_that("a stale tab cannot edit, revive or cross the boundary of a chat", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  entry <- sample_rill_data()$documents[[1L]]$entry_id
  fakes <- local_fake_reader_agents()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    doc <- store_get_document(store, reader, entry)
    allow_test_questions(store, config)
    asked <- ask_rill(store, config, reader, "session", doc, "First?", "first")
    fakes$latest()$say("Finished.")
    fakes$latest()$end()
    wait_until(asked$live$ended)
    id <- conversation_id(asked$run)
    partition <- list(scope = reader)
    other <- list(scope = "somebody-else")
    conflicts <- new.env(parent = emptyenv())
    conflicts$n <- 0L
    tab <- function() {
      conversation_backend(store, reader, doc$document_id, function() {
        conflicts$n <- conflicts$n + 1L
      })
    }
    a <- tab()
    b <- tab()
    testthat::expect_length(a$list(other), 0L)
    testthat::expect_null(b$get(other, id))
    testthat::expect_length(a$search(partition, "first"), 1L)
    testthat::expect_length(b$list(partition), 1L)
    record <- a$get(partition, id)
    record$title_source <- "user"
    record$title <- "New title"
    a$put(partition, record)
    b$delete(partition, id)
    testthat::expect_identical(conflicts$n, 1L)
    testthat::expect_identical(a$get(partition, id)$title, "New title")
    record$title <- "Stale title"
    b$put(partition, record)
    testthat::expect_identical(conflicts$n, 2L)
    testthat::expect_length(a$search(partition, "new title"), 1L)
    a$delete(other, id)
    testthat::expect_length(a$list(partition), 1L)
    a$delete(partition, id)
    b$put(partition, record)
    testthat::expect_length(a$list(partition), 0L)
    testthat::expect_null(b$get(partition, id))
    testthat::expect_length(question_ids(store, reader, doc$document_id), 0L)
  }
})
