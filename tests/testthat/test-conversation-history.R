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
        conversations_open = TRUE,
        rename_conversation = list(id = first, title = " Details ")
      )
      testthat::expect_identical(index()[[first]]$title, "Details")

      session$setInputs(new_conversation = 1L)
      testthat::expect_null(panel$run())
      ask("Second question?")
      testthat::expect_length(fakes$latest()$turns, 0L)
      saved$second <- answer("Second answer.")
      second <- conversation_id(saved$second)
      testthat::expect_setequal(names(index()), c(first, second))
      session$setInputs(open_conversation = first)
      testthat::expect_identical(panel$run()$run_id, saved$first$run_id)
      ask("More detail?")
      testthat::expect_identical(
        fakes$latest()$turns[[1L]]@text,
        "First question?"
      )
      testthat::expect_length(fakes$latest()$turns, 2L)
      fakes$latest()$say("interrupted marker")
      session$setInputs(open_conversation = second)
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
      session$setInputs(open_conversation = first)
      testthat::expect_identical(panel$run()$run_id, saved$first$run_id)
      testthat::expect_match(answer_message(panel$run(), doc), "rill-passage")
      testthat::expect_identical(index()[[first]]$title, "Details")
      session$setInputs(conversations_open = TRUE, delete_conversation = first)
      testthat::expect_null(index()[[first]])
      session$setInputs(new_conversation = 1L)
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
    index <- \(reader_id = reader) {
      conversation_index(store, reader_id, doc$document_id)
    }
    edit <- \(seen, ...) {
      edit_conversation(store, reader, doc$document_id, seen, ...)
    }
    seen <- index()[[1L]]
    testthat::expect_length(index("somebody-else"), 0L)
    testthat::expect_identical(
      edit_conversation(store, "somebody-else", doc$document_id, seen),
      FALSE
    )
    testthat::expect_identical(edit(seen, "New title"), TRUE)
    testthat::expect_identical(edit(seen, "Stale title"), FALSE)
    testthat::expect_identical(edit(seen), FALSE)
    renamed <- index()[[1L]]
    testthat::expect_identical(renamed$title, "New title")
    testthat::expect_identical(edit(renamed), TRUE)
    testthat::expect_identical(edit(renamed, "Back again"), FALSE)
    testthat::expect_length(index(), 0L)
    testthat::expect_length(question_ids(store, reader, doc$document_id), 0L)
  }
})

testthat::test_that("the list shows each conversation and says when it has moved on", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  store <- rill_store(config)
  doc <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()
  warnings <- character()
  testthat::local_mocked_bindings(
    warn_about_conversation = \(text) warnings <<- c(warnings, text)
  )
  shiny::testServer(ask_rill_test_app(store, config), {
    finish <- function(text) {
      fakes$latest()$say(text)
      fakes$latest()$end()
      wait_until(\() agent_run_ended(panel$run()), session)
      conversation_id(panel$run())
    }
    html <- \() output$conversations$html
    open(doc)
    session$setInputs(conversations_open = TRUE)
    testthat::expect_match(html(), "No conversations about this story yet")
    ask("> Rill is a feed reader.\n\nIs it?")
    first <- finish("Yes.")
    ask("Why?")
    finish("Because.")
    session$setInputs(new_conversation = 1L)
    ask("Second?")
    second <- finish("Two.")
    rows <- xml2::xml_find_all(xml2::read_html(html()), "//li")
    testthat::expect_identical(
      xml2::xml_attr(rows, "data-id"),
      c(second, first)
    )
    testthat::expect_identical(
      xml2::xml_text(xml2::xml_find_all(rows, ".//span")),
      c("Second?", "Is it?")
    )
    testthat::expect_identical(
      xml2::xml_text(xml2::xml_find_all(rows, ".//small"), trim = TRUE) |>
        gsub("\\s+", " ", x = _),
      c("1 question \u00b7 1m", "2 questions \u00b7 1m")
    )
    testthat::expect_identical(
      xml2::xml_attr(
        xml2::xml_find_first(rows, ".//button[@aria-current='true']"),
        "class"
      ),
      c("conversation-open", NA)
    )

    session$setInputs(open_conversation = first)
    testthat::expect_identical(
      chat$messages[c(1L, 3L)],
      c("user: > Rill is a feed reader.\n\nIs it?", "user: Why?")
    )
    ask("One more?")
    session$setInputs(delete_conversation = second)
    testthat::expect_match(warnings, "still answering")
    finish("Done.")
    session$setInputs(delete_conversation = second)
    testthat::expect_no_match(html(), "Second?", fixed = TRUE)
    session$setInputs(open_conversation = second)
    testthat::expect_match(warnings[[2L]], "has changed")
    testthat::expect_identical(conversation_id(panel$run()), first)
    testthat::with_mocked_bindings(
      session$setInputs(rename_conversation = list(id = first, title = "New")),
      edit_conversation = \(...) stop("The connection dropped.")
    )
    testthat::expect_match(warnings[[3L]], "couldn.t change")
    session$setInputs(delete_conversation = first)
    testthat::expect_length(chat$messages, 0L)
    testthat::expect_match(html(), "No conversations about this story yet")
    testthat::local_mocked_bindings(
      conversation_index = \(...) stop("The connection dropped.")
    )
    session$setInputs(conversations_open = FALSE)
    session$setInputs(conversations_open = TRUE)
    testthat::expect_match(html(), "couldn.t read")
  })
})
