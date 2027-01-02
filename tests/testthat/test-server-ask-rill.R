testthat::test_that("asking streams an answer into the panel", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    ask("Is anything open?")
    testthat::expect_match(chat$messages, "Open a story first", fixed = TRUE)
    testthat::expect_null(panel$run())
    chat$messages <- character()

    open(document)
    opened_from(list(card_id = "card"))
    ask("  ")
    testthat::expect_null(panel$run())
    ask("What changed?")
    testthat::expect_identical(panel$run()$status, "running")
    testthat::expect_identical(
      chat$messages,
      "assistant: (Reading the story\u2026)"
    )
    testthat::expect_identical(
      panel$run()$pinned_inputs$orientation_selection,
      list(card_id = "card")
    )

    fakes$latest()$say("Every")
    wait_until(
      \() identical(chat$messages, drafted("Every")),
      session
    )
    fakes$latest()$say("thing.")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    testthat::expect_identical(chat$messages, uncited_answer("Everything."))
    testthat::expect_identical(chat$open, 0L)
    testthat::expect_identical(panel$run()$status, "completed")
    testthat::expect_identical(panel$last_answer(), panel$run())
  })
})

testthat::test_that("the panel says where Rill is looking", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    ask("What else have I read about this?")
    fakes$latest()$call("search_library", list(query = "tides"))
    looking <- "Searching your Library for \u201ctides\u201d"
    wait_until(\() grepl(looking, chat$messages, fixed = TRUE), session)
    fakes$latest()$say("Nothing.")
    wait_until(\() grepl("Nothing.", chat$messages, fixed = TRUE), session)
    testthat::expect_identical(
      chat$messages,
      paste0(
        "assistant: (Searched your Library for \u201ctides\u201d ",
        "Writing a draft. Passages unchecked.)\n\nNothing."
      )
    )
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    testthat::expect_identical(panel$run()$status, "completed")
  })
})

testthat::test_that("a question for a story that didn't open isn't sent", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  local_fake_reader_agents()
  chat <- local_reader_chat()
  shown <- FALSE

  app <- ask_rill_test_app(store, config, story_shown = \() shown)
  shiny::testServer(app, {
    open(store$memory$documents[[1L]])
    ask("What changed?")
    testthat::expect_null(panel$run())
    testthat::expect_identical(chat$returned, "What changed?")
    shown <<- TRUE
    ask("What changed?")
    testthat::expect_identical(panel$run()$status, "running")
  })
})

testthat::test_that("a submission that arrives twice is asked once", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    session$setInputs(reader_chat_submission_id = "17")
    ask("What changed?")
    first <- panel$run()
    ask("What changed?")
    fakes$latest()$say("Everything.")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    ask("What changed?")

    testthat::expect_identical(panel$run()$run_id, first$run_id)
    testthat::expect_identical(panel$run()$status, "completed")
    testthat::expect_length(fakes$agents, 1L)
  })
})

testthat::test_that("a question arrives as text, or in a list from a later shinychat", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    ask(list())
    testthat::expect_length(fakes$agents, 0L)
    ask(list(" What \"changed\"?\nAnd why? "))
    testthat::expect_identical(
      panel$run()$pinned_inputs$question,
      "What \"changed\"?\nAnd why?"
    )
  })
})

testthat::test_that("the Reader can leave a story and find its answer on return", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  documents <- unname(store$memory$documents[1:3])
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(documents[[1L]])
    ask("What changed?")
    fakes$latest()$say("Every")
    wait_until(
      \() identical(chat$messages, drafted("Every")),
      session
    )

    open(documents[[2L]])
    testthat::expect_identical(chat$messages, character())
    testthat::expect_identical(chat$open, 0L)
    testthat::expect_null(panel$run())
    testthat::expect_match(
      chat$status,
      documents[[1L]]$title,
      fixed = TRUE
    )
    testthat::expect_match(chat$status, "stop_other_answer")

    open(documents[[1L]])
    testthat::expect_identical(
      chat$messages,
      c("user: What changed?", drafted("Every"))
    )
    testthat::expect_identical(panel$run()$status, "running")

    open(documents[[2L]])
    fakes$latest()$say("thing.")
    fakes$latest()$end()
    wait_until(\() isTRUE(chat$ready), session)
    session$flushReact()
    testthat::expect_match(chat$status, documents[[1L]]$title, fixed = TRUE)
    testthat::expect_match(chat$status, "Read it")
    testthat::expect_identical(chat$notice, documents[[1L]]$title)
    testthat::expect_identical(chat$messages, character())
    testthat::expect_identical(
      panel$last_answer()$response_text,
      "Everything."
    )
    testthat::expect_no_match(chat$status, "Still")

    # It waits for the Reader on every story but its own.
    open(documents[[3L]])
    testthat::expect_match(chat$status, "Read it")
    testthat::expect_identical(chat$ready, TRUE)

    open(documents[[1L]])
    testthat::expect_identical(chat$status, character())
    testthat::expect_null(chat$notice)
    testthat::expect_identical(
      chat$messages,
      c("user: What changed?", uncited_answer("Everything."))
    )
    testthat::expect_identical(panel$run()$status, "completed")
  })
})

testthat::test_that("a new conversation leaves the answer on its way alone", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    ask("What changed?")
    fakes$latest()$say("Every")
    session$setInputs(new_conversation = 1)
    testthat::expect_null(panel$run())
    testthat::expect_identical(chat$messages, character())
    testthat::expect_identical(chat$open, 0L)
    testthat::expect_match(chat$status, "Return to answer", fixed = TRUE)

    fakes$latest()$say("thing.")
    fakes$latest()$end()
    wait_until(\() !is.null(panel$last_answer()), session)
    testthat::expect_identical(
      panel$last_answer()$response_text,
      "Everything."
    )
    testthat::expect_null(panel$run())
    testthat::expect_match(chat$status, "Read it")

    # Without an answer on its way, it only starts over.
    session$setInputs(new_conversation = 2)
    testthat::expect_null(panel$run())
    testthat::expect_match(chat$status, "Read it")

    ask("And now?")
    testthat::expect_no_match(chat$status, "Read it")
  })
})

testthat::test_that("a second question waits its turn without being lost", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  documents <- unname(store$memory$documents[1:2])
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(documents[[1L]])
    ask("What changed?")
    first <- panel$run()
    open(documents[[2L]])
    ask("And here?")

    testthat::expect_identical(chat$returned, "And here?")
    testthat::expect_identical(chat$messages, character())
    testthat::expect_length(fakes$agents, 1L)
    testthat::expect_identical(
      store_get_agent_run(store, config$actor_id, first$run_id)$status,
      "running"
    )

    session$setInputs(stop_other_answer = 1L)
    testthat::expect_identical(fakes$latest()$interrupts, "reader_cancelled")
    fakes$latest()$end("reader_cancelled")
    wait_until(
      \() is.null(live_agent_run(store, config$actor_id, "question")),
      session
    )
    ask("And here?")
    testthat::expect_identical(panel$run()$status, "running")
    testthat::expect_length(fakes$agents, 2L)
  })
})

testthat::test_that("stopping keeps what was said and offers to ask again", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    ask("What changed?")
    fakes$latest()$say("Every")
    wait_until(
      \() identical(chat$messages, drafted("Every")),
      session
    )
    session$setInputs(reader_chat_cancel = 1L)
    testthat::expect_identical(
      chat$messages,
      "assistant: (Stopping\u2026)\n\nEvery"
    )
    fakes$latest()$end("reader_cancelled")
    wait_until(\() agent_run_ended(panel$run()), session)

    stopped <- panel$run()
    testthat::expect_identical(stopped$status, "cancelled")
    testthat::expect_identical(
      chat$messages,
      paste0(
        "assistant: **Partial answer. Passages unchecked.**\n\nEvery\n\n",
        "(You stopped this answer. Ask again)"
      )
    )
    testthat::expect_identical(panel$partial(stopped$run_id), "Every")
    testthat::expect_null(panel$last_answer())

    open(store$memory$documents[[2L]])
    ask("Another copy?")
    fakes$latest()$fail()
    wait_until(\() agent_run_ended(panel$run()), session)
    session$setInputs(delete_questions = 1L, confirm_delete_questions = 0L)
    session$setInputs(confirm_delete_questions = 1L)
    testthat::expect_null(panel$run())
    testthat::expect_identical(panel$partial(stopped$run_id), "Every")
    open(store$memory$documents[[1L]])
    session$setInputs(delete_questions = 2L)
    session$setInputs(confirm_delete_questions = 2L)
    testthat::expect_null(panel$partial(stopped$run_id))
  })
})

testthat::test_that("Retry repeats a failed question as often as it takes", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    ask("What changed?")
    previous <- NULL
    for (attempt in 1:3) {
      fakes$latest()$fail()
      wait_until(\() agent_run_ended(panel$run()), session)
      testthat::expect_identical(panel$run()$status, "failed")
      testthat::expect_identical(
        panel$run()$retry_of_run_id,
        previous$run_id
      )
      testthat::expect_match(
        utils::tail(chat$messages, 1L),
        "API key.* Retry\\)$"
      )
      previous <- panel$run()
      # Shiny redraws the button, so each press looks like the first one.
      session$setInputs(retry_agent_run = 0L)
      session$setInputs(retry_agent_run = 1L)
    }
    testthat::expect_length(fakes$agents, 4L)
    testthat::expect_identical(panel$run()$status, "running")
    testthat::expect_identical(
      utils::tail(chat$messages, 1L),
      "assistant: (Reading the story\u2026)"
    )
  })
})

testthat::test_that("an answer that can't start says why", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  chat <- local_reader_chat()
  logged <- list()
  begin <- store_begin_agent_run
  offline <- FALSE
  testthat::local_mocked_bindings(
    rill_reader_agent = \(...) stop("Can't find env var OPENAI_API_KEY."),
    store_begin_agent_run = function(...) {
      if (offline) stop("password=secret host=private") else begin(...)
    },
    telemetry_log = \(level, event, ...) logged <<- c(logged, event)
  )

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    ask("What changed?")
    testthat::expect_match(chat$messages, "OPENAI_API_KEY", fixed = TRUE)
    testthat::expect_identical(panel$run()$status, "failed")
    testthat::expect_match(chat$messages, "RILL_AGENT_MODEL.* Retry\\)$")

    chat$messages <- character()
    offline <<- TRUE
    ask("And now?")
    testthat::expect_identical(
      trimws(chat$messages),
      "assistant: Rill couldn't start answering."
    )
  })
  testthat::expect_contains(unlist(logged), "ask_rill.start_failed")
})

testthat::test_that("a new session joins an answer that is on its way", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(document)
    ask("What changed?")
    fakes$latest()$say("Every")
    wait_until(
      \() identical(chat$messages, drafted("Every")),
      session
    )
  })
  chat$messages <- character()
  testthat::expect_length(fakes$latest()$interrupts, 0L)

  shiny::testServer(ask_rill_test_app(store, config), {
    resumed <- panel$resume()
    testthat::expect_identical(resumed$document_id, document$document_id)
    open(resumed)
    testthat::expect_identical(
      chat$messages,
      c("user: What changed?", drafted("Every"))
    )
    fakes$latest()$say("thing.")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    testthat::expect_identical(
      chat$messages[[2L]],
      uncited_answer("Everything.")
    )
    testthat::expect_identical(panel$run()$status, "completed")
    testthat::expect_null(panel$resume())
    testthat::expect_length(fakes$agents, 1L)
  })
})

testthat::test_that("an answer lost with its process can be asked for again", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(document)
    ask("What changed?")
  })
  # A new process reads the same ledger, but holds none of the old handles.
  store$live_runs <- new.env(parent = emptyenv())
  chat$messages <- character()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(panel$resume())
    testthat::expect_identical(chat$messages[[1L]], "user: What changed?")
    testthat::expect_match(chat$messages[[2L]], "restarted.* Retry\\)$")
    testthat::expect_identical(panel$run()$status, "interrupted")
    session$setInputs(retry_agent_run = 1L)
    testthat::expect_identical(panel$run()$status, "running")
  })
})

testthat::test_that("fresh visits reopen only running or recently failed answers", {
  now <- as.POSIXct("2026-09-01 12:00:00", tz = "UTC")
  reopens <- function(status, minutes_ago = 0) {
    question_run_reopens(
      list(status = status, terminal_at = now - minutes_ago * 60),
      now = now
    )
  }
  testthat::expect_identical(reopens("running"), TRUE)
  testthat::expect_identical(reopens("failed", 5), TRUE)
  testthat::expect_identical(reopens("interrupted", 5), TRUE)
  testthat::expect_identical(reopens("failed", 60), FALSE)
  testthat::expect_identical(reopens("cancelled"), FALSE)
  testthat::expect_identical(reopens("completed"), FALSE)
  testthat::expect_identical(
    question_run_reopens(list(status = "failed"), now),
    FALSE
  )
})

testthat::test_that("the panel says when earlier messages are left out", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()
  access <- reader_memory_access(store, config$actor_id)
  answer <- function(session, panel) {
    fakes$latest()$say("Everything.")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
  }

  shiny::testServer(ask_rill_test_app(store, config, access), {
    open(document)
    ask("What changed?")
    answer(session, panel)
    ask("What else?")
    answer(session, panel)
    testthat::expect_no_match(chat$messages, "New conversation")
    testthat::expect_length(fakes$latest()$turns, 2L)

    reader_memory_accept(
      access,
      reader_memory_propose(access, "An accepted preference")
    )
    ask("And now?")
    testthat::expect_match(chat$messages, "New conversation", all = FALSE)
    testthat::expect_null(fakes$latest()$turns)
  })
})

testthat::test_that("a growing message sends only what is new", {
  sent <- list()
  session <- shiny::MockShinySession$new()
  testthat::local_mocked_bindings(
    append_chat_message = function(session, text, chunk, operation = "append") {
      sent[[length(sent) + 1L]] <<- list(text, chunk, operation)
    }
  )
  answer <- reader_chat_stream(session)
  answer$update("One")
  answer$update("One")
  answer$update("One two")
  answer$update("Three")
  answer$close()
  answer$close()
  answer$update("Four")
  testthat::expect_identical(
    sent,
    list(
      list("", "start", "append"),
      list("One", TRUE, "append"),
      list(" two", TRUE, "append"),
      list("Three", TRUE, "replace"),
      list("", "end", "append")
    )
  )
})

testthat::test_that("clearing the reader chat keeps its greeting", {
  sent <- list()
  session <- list(
    ns = shiny::NS(NULL),
    sendCustomMessage = function(type, message) {
      sent[[length(sent) + 1L]] <<- message
    }
  )
  clear_reader_chat(session)
  testthat::expect_length(sent, 1L)
  testthat::expect_identical(sent[[1L]]$action, list(type = "clear"))
})

testthat::test_that("an answer keeps the passages it cites", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  documents <- store$memory$documents[1:2]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(documents[[1L]])
    ask("What is it?")
    fakes$latest()$say("Let me look.")
    fakes$latest()$cite("Rill is a **feed reader**.", "Not there.")
    fakes$latest()$say("A reader [^")
    wait_until(
      \() identical(chat$messages, drafted("A reader")),
      session
    )
    fakes$latest()$say("1].")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    testthat::expect_match(
      chat$messages,
      "data-quote=\"Rill is a feed reader&#46;\"",
      fixed = TRUE
    )
    testthat::expect_no_match(chat$messages, "No passage cited", fixed = TRUE)
    answered <- chat$messages

    open(documents[[2L]])
    open(documents[[1L]])
    testthat::expect_identical(
      chat$messages,
      c("user: What is it?", answered)
    )
  })
})

testthat::test_that("the Reader can ask about a passage they selected", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()
  notes <- character()
  testthat::local_mocked_bindings(
    show_ask_rill_note = \(text, ...) notes <<- c(notes, text)
  )

  shiny::testServer(ask_rill_test_app(store, config), {
    select <- function(quote, question = NULL) {
      session$setInputs(ask_passage = NULL)
      session$setInputs(ask_passage = list(quote = quote, question = question))
    }
    quote <- function(quote) {
      session$setInputs(quote_passage = NULL)
      session$setInputs(quote_passage = list(quote = quote))
    }
    select("Rill is a feed reader.")
    open(document)
    select("Words that aren't there.")
    select(NULL)
    session$setInputs(ask_passage = "Rill is a feed reader.")
    select(evidence_text(document$markdown) |> strrep(2L))
    quote("Words that aren't there.")
    testthat::expect_length(notes, 6L)
    testthat::expect_null(chat$quoted)

    quote("Rill is\n\n a feed reader.")
    testthat::expect_identical(chat$quoted, "Rill is a feed reader.")
    # What the Reader has written so far stays in the box.
    testthat::expect_null(chat$returned)
    testthat::expect_length(fakes$agents, 0L)
    testthat::expect_identical(chat$messages, character())

    select("Rill is\n\n a feed reader.", " Is that all? ")
    testthat::expect_identical(
      panel$run()$pinned_inputs$question,
      "> Rill is a feed reader.\n\nIs that all?"
    )
    testthat::expect_identical(
      chat$messages[[1L]],
      "user: > Rill is a feed reader.\n\nIs that all?"
    )
    fakes$latest()$say("Yes.")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)

    select("a feed reader", "")
    testthat::expect_identical(
      panel$run()$pinned_inputs$question,
      "> a feed reader\n\nWhat does this passage mean?"
    )
  })
})

testthat::test_that("an earlier question can be changed or asked again", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  documents <- store$memory$documents[1:2]
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()
  written <- "Is [that](https://a.test/b) *all*?"
  question <- paste0("> Rill is a feed reader.\n\n", written)

  shiny::testServer(ask_rill_test_app(store, config), {
    reuse <- function(question, run_id = "") {
      session$setInputs(
        reuse_question = list(run_id = run_id, question = question)
      )
    }
    open(documents[[1L]])
    ask(question)
    fakes$latest()$say("Yes.")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    first <- panel$run()

    # The chat shows a question without its Markdown.
    reuse("> Rill is a feed reader.\n\nIs that all?", first$run_id)
    testthat::expect_identical(chat$returned, written)
    testthat::expect_identical(chat$quoted, "Rill is a feed reader.")
    reuse("And then?")
    testthat::expect_identical(chat$returned, "And then?")
    testthat::expect_null(chat$quoted)
    reuse("> Not in the story.\n\nIs it?", "unknown")
    testthat::expect_identical(
      chat$returned,
      "> Not in the story.\n\nIs it?"
    )
    testthat::expect_null(chat$quoted)

    session$setInputs(ask_again = first$run_id)
    testthat::expect_identical(
      panel$run()$pinned_inputs$question,
      first$pinned_inputs$question
    )
    testthat::expect_disjoint(panel$run()$run_id, first$run_id)
    testthat::expect_identical(
      utils::tail(chat$messages, 2L)[[1L]],
      paste("user:", question)
    )
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)

    # An answer about another story isn't this panel's to repeat.
    open(documents[[2L]])
    session$setInputs(ask_again = "unknown")
    session$setInputs(ask_again = first$run_id)
    testthat::expect_length(fakes$agents, 2L)
  })
})

testthat::test_that("a question about a passage comes back in two parts", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  chat <- local_reader_chat()
  testthat::local_mocked_bindings(show_ask_rill_note = \(text, ...) NULL)

  shiny::testServer(
    ask_rill_test_app(store, config, story_shown = \() FALSE),
    {
      open(store$memory$documents[[1L]])
      ask("> Rill is a feed reader.\n\nIs that all?")
      testthat::expect_identical(chat$quoted, "Rill is a feed reader.")
      testthat::expect_identical(chat$returned, "Is that all?")
      ask("Just this?")
      testthat::expect_null(chat$quoted)
      testthat::expect_identical(chat$returned, "Just this?")
    }
  )
})

testthat::test_that("the first question waits for the Reader to agree", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  documents <- unname(store$memory$documents[1:2])
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()
  dialogs <- 0L
  confirmation_ui <- question_destination_confirmation_ui
  testthat::local_mocked_bindings(
    question_destination_confirmation_ui = function(...) {
      dialogs <<- dialogs + 1L
      confirmation_ui(...)
    }
  )

  shiny::testServer(ask_rill_test_app(store, config, allowed = FALSE), {
    open(documents[[1L]])
    ask("Who wrote it?")
    testthat::expect_identical(dialogs, 1L)
    testthat::expect_identical(chat$returned, "Who wrote it?")
    testthat::expect_length(chat$messages, 0L)

    # The Reader chose "Not now" and changed the question.
    ask("What changed?")
    testthat::expect_identical(dialogs, 2L)
    testthat::expect_length(fakes$agents, 0L)

    session$setInputs(questions_confirm = 1)
    testthat::expect_identical(chat$returned, "")
    testthat::expect_identical(
      chat$messages,
      c("user: What changed?", "assistant: (Reading the story\u2026)")
    )
    testthat::expect_identical(panel$run()$status, "running")
    session$setInputs(questions_confirm = 2)
    testthat::expect_length(fakes$agents, 1L)

    fakes$latest()$say("Everything.")
    fakes$latest()$end()
    wait_until(\() agent_run_ended(panel$run()), session)
    ask("Who wrote it?")
    testthat::expect_identical(dialogs, 2L)
    testthat::expect_length(fakes$agents, 2L)
  })
})

testthat::test_that("turning questions off stops the answer in progress", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    ask("What changed?")
    testthat::expect_identical(panel$destination()$status, "allowed")
    session$setInputs(questions_disable = 1)
    testthat::expect_identical(panel$destination()$status, "off")
    testthat::expect_identical(fakes$latest()$interrupts, "reader_cancelled")
    fakes$latest()$end("reader_cancelled")
    wait_until(\() agent_run_ended(panel$run()), session)
    stopped <- panel$run()

    # A retry asks again too, and stays a retry.
    session$setInputs(retry_agent_run = 1)
    testthat::expect_length(fakes$agents, 1L)
    session$setInputs(questions_confirm = 1)
    testthat::expect_length(fakes$agents, 2L)
    testthat::expect_identical(
      panel$run()$retry_of_run_id,
      stopped$run_id
    )
  })
})

testthat::test_that("a real run stops once while another session reads on", {
  withr::local_envvar(DATABASE_URL = "")
  local_agent_runs()
  config <- ask_rill_test_config()
  build <- rill_reader_agent
  # Stop always reaches the run before its answer does.
  waits <- list(
    headers = list(header_delay = 1, body_delay = 1),
    body = list(body_delay = 1.5)
  )
  for (wait in names(waits)) {
    store <- rill_store(config)
    chat <- local_reader_chat()
    provider <- local_test_provider(list(c(
      list(text = "The story doesn't say."),
      waits[[wait]]
    )))
    testthat::local_mocked_bindings(
      rill_reader_agent = test_provider_agent(provider, build = build)
    )
    run_id <- NULL
    endings <- 0L
    opened <- NULL
    opened_after <- NULL

    # Another Reader's session, which only opens a story.
    second <- shiny::MockShinySession$new()
    shiny::withReactiveDomain(second, {
      shiny::observeEvent(second$input$open, {
        opened <<- store$memory$documents[[second$input$open]]$document_id
      })
    })

    shiny::testServer(ask_rill_test_app(store, config), {
      open(store$memory$documents[[1L]])
      ask("What changed?")
      run_id <<- panel$run()$run_id
      store$live_runs[[run_id]]$watch(on_change = \(run) {
        if (agent_run_ended(run)) endings <<- endings + 1L
      })
      started <- Sys.time()
      wait_until(\() provider$requests() > 0L, session)
      second$setInputs(open = 2L)
      opened_after <<- as.numeric(Sys.time() - started, units = "secs")
      session$setInputs(reader_chat_cancel = 1L)
      wait_until(\() agent_run_ended(panel$run()), session)
    })
    # The reply is still on its way, and must change nothing.
    until <- Sys.time() + 1.6
    while (Sys.time() < until) {
      later::run_now(0.05)
    }

    run <- store_get_agent_run(store, config$actor_id, run_id)
    testthat::expect_identical(run$status, "cancelled")
    testthat::expect_identical(run$terminal_reason, "reader_cancelled")
    testthat::expect_no_match(
      paste(chat$messages, collapse = " "),
      "The story doesn't say",
      fixed = TRUE
    )
    testthat::expect_null(run$lease_expires_at)
    testthat::expect_identical(endings, 1L)
    testthat::expect_length(as.list(store$live_runs), 0L)
    testthat::expect_identical(
      opened,
      store$memory$documents[[2L]]$document_id
    )
    # ellmer holds up R until the headers arrive (#143), but not after that.
    if (identical(wait, "body")) {
      testthat::expect_lt(opened_after, 1.2)
    }
  }
})

testthat::test_that("a choice made in another session counts at once", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()

  shiny::testServer(ask_rill_test_app(store, config), {
    open(store$memory$documents[[1L]])
    set_questions_enabled(store, config$actor_id, FALSE, config)
    ask("What changed?")
    testthat::expect_length(fakes$agents, 0L)
    testthat::expect_identical(chat$returned, "What changed?")
  })
})

testthat::test_that("a question stays in the box when Rill can't be set up to send it", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  config$agent_policy_url <- ""
  fakes <- local_fake_reader_agents()
  chat <- local_reader_chat()
  notes <- character()
  testthat::local_mocked_bindings(
    show_ask_rill_note = \(text) notes <<- c(notes, text)
  )

  shiny::testServer(ask_rill_test_app(store, config, allowed = FALSE), {
    open(store$memory$documents[[1L]])
    ask("What changed?")
    testthat::expect_length(fakes$agents, 0L)
    testthat::expect_identical(chat$returned, "What changed?")
    testthat::expect_match(notes, "Set RILL_AGENT_POLICY_URL", fixed = TRUE)
  })
})
