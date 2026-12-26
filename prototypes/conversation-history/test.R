# Run from the repository root. Use only a disposable test database.
stopifnot(nzchar(Sys.getenv("RILL_TEST_DATABASE_URL")))
Sys.unsetenv("DATABASE_URL")
Sys.setenv(OPENAI_API_KEY = "offline")
pkgload::load_all(quiet = TRUE)
source("tests/testthat/helper-reader-recovery.R")
source("tests/testthat/helper-ask-rill.R")
source("prototypes/conversation-history/history.R")

history_session <- function(store, reader, env = parent.frame()) {
  session <- shiny::MockShinySession$new()
  withr::defer(if (!session$isClosed()) session$close(), envir = env)
  display <- ellmer::chat_openai(
    model = "display-only",
    credentials = \() "credential-marker"
  )
  backend <- history_backend(store, reader)
  state <- new.env(parent = emptyenv())
  shiny::withReactiveDomain(session, {
    shinychat::chat_enable_history(
      "reader_chat",
      display,
      session = session,
      on_save = function(...) list(run_id = state$active),
      on_restore = function(values, ...) {
        state$active <- values$run_id
      },
      options = shinychat::history_options(
        store = backend,
        scope = reader,
        title = NULL,
        max_store_mb = NULL,
        restore_mode = "none"
      )
    )
    session$flushReact()
  })
  list(
    session = session,
    display = display,
    backend = backend,
    save = function(run) {
      state$active <- run$run_id
      turns <- history_exchange(store, reader, state$active)
      stopifnot(length(turns) == 2L)
      display$set_turns(turns)
      shiny::withReactiveDomain(session, {
        appended <- shinychat::chat_append(
          "reader_chat",
          turns[[2L]]@text,
          session = session
        )
        state$done <- FALSE
        state$error <- NULL
        promises::then(
          appended,
          function(value) {
            state$done <- TRUE
          },
          function(reason) {
            state$error <- reason
            state$done <- TRUE
          }
        )
        wait_until(\() state$done, session)
        if (!is.null(state$error)) {
          stop(state$error)
        }
        session$flushReact()
      })
    },
    select = function(id) {
      session$setInputs(reader_chat_history_select = list(id = id))
      display$get_turns()
    }
  )
}

exercise_history <- function(mode) {
  reader <- "reader-one"
  case <- reading_eval_suite()$cases[["direct-quote"]]
  script <- list(replies = case$attempts[[1L]]$replies, repeats = FALSE)
  provider <- start_scripted_provider(list(first = script, second = script))
  on.exit(provider$stop())
  config <- list(
    actor_id = reader,
    agent_model = "openai_compatible/scripted",
    agent_policy_url = "https://provider.example/privacy",
    demo_mode = FALSE
  )
  if (mode == "postgres") {
    open <- local_reader_recovery_database()
    store <- open()
    # The recovery helper normally only reads saved records. Streaming
    # needs the same in-process registry as rill_store().
    store$live_runs <- new.env(parent = emptyenv())
    store_apply_schema(store, reader)
    store_ensure_reader(store, reader)
    sample <- sample_rill_data()
    store_upsert_feed(store, as.list(sample$feeds[1L, ]))
    store_subscribe_feed(store, reader, sample$feeds$feed_id[[1L]])
    story <- case$stories[[1L]]
    store_upsert_entries(
      store,
      data.frame(
        entry_id = story$entry_id,
        feed_id = sample$feeds$feed_id[[1L]],
        external_id = story$entry_id,
        url = story$source_url,
        canonical_url = NA_character_,
        title = story$title,
        author = story$author,
        summary = NA_character_,
        feed_content = NA_character_,
        published_at = story$published_at,
        inserted_at = utc_now(),
        content_hash = story$content_hash
      )
    )
    store_save_document(store, story)
  } else {
    store <- reading_eval_store(config, case$stories)
  }
  history_index_init(store)
  ask <- function(key) {
    config$agent_base_url <- provider$url(key)
    set_questions_enabled(store, reader, TRUE, config)
    asked <- ask_rill(
      store,
      config,
      reader,
      "demo",
      store_get_document(store, reader, case$stories[[1L]]$entry_id),
      case$question,
      key
    )
    reading_eval_wait(asked$live$ended, case)
    stopifnot(is.null(live_agent_run(store, reader, "question")))
    run <- store_get_agent_run(store, reader, asked$run$run_id)
    stopifnot(identical(run$status, "completed"), length(run$evidence) == 1L)
    run
  }
  first <- ask("first")
  second <- ask("second")
  a <- history_session(store, reader)
  a$save(first)
  a$session$setInputs(reader_chat_history_new = 1L)
  a$save(second)
  a$session$close()
  if (mode == "postgres") {
    rill_store_close(store)
    store <- open()
  }
  part <- list(scope = reader)
  index <- history_index(store, reader)
  stopifnot(length(index) == 2L)
  id_for <- function(run) {
    names(index)[vapply(
      index,
      \(item) identical(item$run_id, run$run_id),
      TRUE
    )]
  }
  id <- id_for(first)
  b <- history_session(store, reader)
  c <- history_session(store, reader)
  other <- history_session(store, "reader-two")
  denied <- NULL
  testthat::expect_warning(
    denied <- other$select(id),
    "Could not open conversation",
    class = "rlang_warning"
  )
  restored <- b$select(id)
  stopifnot(
    length(restored) == 2L,
    identical(restored[[1L]]@text, case$question),
    grepl("data-document-id=", restored[[2L]]@text, fixed = TRUE),
    length(c$select(id)) == 2L,
    !length(denied),
    is.null(other$backend$get(list(scope = "reader-two"), id)),
    !length(other$backend$list(part)),
    !length(b$backend$list(list(scope = "reader-two"))),
    is.null(b$backend$get(part, "absent"))
  )
  stale <- c$backend$get(part, id)
  forged <- stale
  forged$nodes[[1L]]$turns <- list(ellmer::contents_record(ellmer::UserTurn(
    "private-marker"
  )))
  forged$title <- "private-marker"
  forged$title_source <- "user"
  b$backend$put(part, forged)
  stopifnot(identical(b$backend$get(part, id), stale))
  b$session$setInputs(
    reader_chat_history_rename = list(id = id, title = "Ferry details")
  )
  stopifnot(length(b$backend$search(part, "ferry details")) == 1L)
  # Switching away saves the old tab's copy. It cannot undo the rename.
  c$session$setInputs(reader_chat_history_new = 1L)
  stopifnot(
    identical(b$backend$get(part, id)$title, "Ferry details"),
    length(c$select(id)) == 2L
  )
  rename <- function(tab, title) {
    tab$session$setInputs(
      reader_chat_history_rename = list(id = id, title = title)
    )
  }
  rename(b, "Ferry update")
  rename(c, "Older tab")
  c$session$setInputs(reader_chat_history_new = 2L)
  stopifnot(
    identical(b$backend$get(part, id)$title, "Ferry update"),
    length(c$select(id)) == 2L
  )
  rename(c, "Ferry details")
  stopifnot(identical(b$backend$get(part, id)$title, "Ferry details"))
  b$session$setInputs(reader_chat_history_delete = list(id = id))
  rename(c, "Deleted ferry")
  c$session$setInputs(reader_chat_history_new = 3L)
  c$backend$put(part, stale)
  stale$id <- "late"
  c$backend$put(part, stale)
  after <- history_session(store, reader)
  bytes <- canonical_json(history_index(store, reader))
  stopifnot(
    is.null(after$backend$get(part, id)),
    is.null(after$backend$get(part, "late")),
    length(after$backend$list(part)) == 1L,
    !length(after$backend$search(part, "Ferry")),
    length(after$select(id_for(second))) == 2L,
    !grepl(
      "credential-marker|private-marker|cite_passages|18 minutes|Ferry details|Deleted ferry",
      bytes
    ),
    length(provider$requests("first")) == 2L,
    length(provider$requests("second")) == 2L
  )
  store_disable_reader(store, reader, "operator:test", "Access revoked")
  stopifnot(
    !length(after$backend$list(part)),
    is.null(after$backend$get(part, id_for(second)))
  )
  cat(
    mode,
    "passed with two saved exchanges, one explicit deletion and no replay requests\n"
  )
}

exercise_history("memory")
exercise_history("postgres")
