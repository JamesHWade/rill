# Run from the repository root. Use only a disposable test database.
stopifnot(nzchar(Sys.getenv("RILL_TEST_DATABASE_URL")))
Sys.unsetenv("DATABASE_URL")
Sys.setenv(OPENAI_API_KEY = "offline")
pkgload::load_all(quiet = TRUE)
source("tests/testthat/helper-reader-recovery.R")
source("tests/testthat/helper-ask-rill.R")
source("prototypes/conversation-history/history.R")
source("prototypes/conversation-history/session.R")

check_restart <- function(store, reader, id, second) {
  schema <- DBI::dbGetQuery(store$pool, "SELECT current_schema() AS name")$name
  callr::r(
    function(schema, reader, id, second) {
      pkgload::load_all(quiet = TRUE)
      source("prototypes/conversation-history/history.R")
      source("prototypes/conversation-history/session.R")
      args <- postgres_connection_args(Sys.getenv("RILL_TEST_DATABASE_URL"))
      args$options <- paste0("-csearch_path=", schema)
      p <- do.call(pool::dbPool, c(list(drv = RPostgres::Postgres()), args))
      on.exit(pool::poolClose(p))
      store <- structure(
        list(mode = "postgres", pool = p, private_reader_id = reader),
        class = "rill_store"
      )
      tab <- history_session(store, reader)
      stopifnot(length(tab$select(id)) == 4L, length(tab$select(second)) == 2L)
      TRUE
    },
    args = list(schema, reader, id, second),
    libpath = .libPaths(),
    user_profile = FALSE
  )
}

check_stream <- function(tab, run) {
  # Count actual messages sent to the widget. Saving a second copy of the
  # answer with chat_append() would otherwise look identical on replay.
  sent <- new.env(parent = emptyenv())
  session <- tab$session
  send <- session$sendCustomMessage
  on.exit({
    session$sendCustomMessage <- send
  })
  session$sendCustomMessage <- function(type, message) {
    action <- message$action
    if (!is.null(action) && action$type != "history_update") {
      sent$actions <- c(sent$actions, list(action))
    }
    send(type, message)
  }
  text <- tab$stream(run)
  actions <- sent$actions
  stopifnot(
    identical(
      vapply(actions, `[[`, "", "type"),
      c("chunk_start", "chunk", "chunk", "chunk_end")
    ),
    identical(actions[[2L]]$content, "draft-marker"),
    identical(actions[[3L]]$operation, "replace"),
    identical(actions[[3L]]$content, text)
  )
}

exercise_history <- function(mode, expire = FALSE) {
  reader <- "reader-one"
  case <- reading_eval_suite()$cases[["direct-quote"]]
  script <- list(replies = case$attempts[[1L]]$replies, repeats = FALSE)
  follow <- script$replies
  follow[[2L]]$text <- "The story says the boat carries 120 people. [^1]"
  pair <- list(replies = c(script$replies, follow), repeats = FALSE)
  provider <- start_scripted_provider(list(first = pair, second = script))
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
  ask <- function(key, destination = key, question = case$question) {
    config$agent_base_url <- provider$url(destination)
    set_questions_enabled(store, reader, TRUE, config)
    asked <- ask_rill(
      store,
      config,
      reader,
      "demo",
      store_get_document(store, reader, case$stories[[1L]]$entry_id),
      question,
      key
    )
    reading_eval_wait(asked$live$ended, case)
    stopifnot(is.null(live_agent_run(store, reader, "question")))
    run <- store_get_agent_run(store, reader, asked$run$run_id)
    stopifnot(identical(run$status, "completed"), length(run$evidence) == 1L)
    run
  }
  first <- ask("first")
  followup <- ask("followup", "first", "How many passengers?")
  second <- ask("second")
  target <- feedback_target(store, reader, "question", followup)
  feedback_save(store, reader, target, "helpful")
  part <- list(scope = reader)
  ids <- c(first$run_id, followup$run_id)
  stopifnot(
    is.null(history_turns(store, reader, rev(ids))),
    is.null(history_turns(store, reader, c(first$run_id, second$run_id))),
    is.null(history_turns(store, reader, followup$run_id)),
    is.null(history_turns(store, reader, c(ids, "missing"))),
    is.null(history_turns(store, reader, c(ids, ids))),
    is.null(history_turns(store, "reader-two", ids))
  )
  a <- history_session(store, reader)
  check_stream(a, NULL)
  stopifnot(
    !length(history_index(store, reader)),
    !length(a$display$get_turns())
  )
  check_stream(a, first)
  id <- names(history_index(store, reader))[[1L]]
  a$session$close()
  a <- history_session(store, reader)
  stopifnot(length(a$select(id)) == 2L)
  older <- history_session(store, reader)
  stopifnot(length(older$select(id)) == 2L)
  original <- older$backend$get(part, id)
  check_stream(a, NULL)
  stopifnot(
    length(a$display$get_turns()) == 2L,
    identical(older$backend$get(part, id), original)
  )
  check_stream(a, followup)
  older$session$setInputs(
    reader_chat_history_rename = list(id = id, title = "Older")
  )
  stopifnot(
    length(older$conflicts()) == 1L,
    grepl("Changes not saved", older$conflicts(), fixed = TRUE),
    !length(a$conflicts())
  )
  older$session$close()
  saved <- history_index(store, reader)[[id]]
  stopifnot(
    identical(saved$run_ids, ids),
    identical(saved$title, original$title)
  )
  a$session$setInputs(reader_chat_history_new = 1L)
  a$save(second)
  a$session$close()
  if (mode == "postgres") {
    rill_store_close(store)
    store <- open()
  }
  index <- history_index(store, reader)
  stopifnot(
    length(index) == 2L,
    !grepl("draft-marker|interrupted-marker", canonical_json(index))
  )
  id_for <- function(run) {
    names(index)[vapply(
      index,
      \(item) identical(item$run_ids[[1L]], run$run_id),
      TRUE
    )]
  }
  stopifnot(identical(id, id_for(first)))
  if (mode == "postgres") {
    stopifnot(check_restart(store, reader, id, id_for(second)))
  }
  if (expire) {
    # Drop the structural ledger and reopen the same display records. A
    # caller without the trusted index cannot build a new chat from these IDs.
    stopifnot(
      store_expire_agent_runs(store, Sys.time() + 31 * 86400) == 3L,
      is.null(history_turns(store, reader, ids)),
      is.null(store_get_agent_run(store, reader, first$run_id))
    )
    if (mode == "postgres") {
      stopifnot(check_restart(store, reader, id, id_for(second)))
    }
  }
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
    length(restored) == 4L,
    !any(grepl(
      "draft-marker|interrupted-marker",
      vapply(restored, \(x) x@text, "")
    )),
    identical(restored[[3L]]@text, "How many passengers?"),
    grepl("120 people", restored[[4L]]@text, fixed = TRUE),
    grepl("data-document-id=", restored[[4L]]@text, fixed = TRUE),
    identical(restored[[1L]]@text, case$question),
    grepl("data-document-id=", restored[[2L]]@text, fixed = TRUE),
    length(c$select(id)) == 4L,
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
    length(c$select(id)) == 4L
  )
  rename <- function(tab, title) {
    tab$session$setInputs(
      reader_chat_history_rename = list(id = id, title = title)
    )
  }
  rename(b, "Ferry update")
  stopifnot(!length(c$conflicts()))
  rename(c, "Older tab")
  stopifnot(
    length(c$conflicts()) == 1L,
    grepl("Reopen history", c$conflicts(), fixed = TRUE)
  )
  c$session$setInputs(reader_chat_history_new = 2L)
  stopifnot(
    length(c$conflicts()) == 1L,
    identical(b$backend$get(part, id)$title, "Ferry update"),
    length(c$select(id)) == 4L
  )
  rename(c, "Ferry details")
  stopifnot(!length(b$conflicts()))
  b$backend$delete(part, id)
  stopifnot(
    length(b$conflicts()) == 1L,
    grepl("Conversation not deleted", b$conflicts(), fixed = TRUE)
  )
  stopifnot(identical(b$backend$get(part, id)$title, "Ferry details"))
  if ("--browser" %in% commandArgs(trailingOnly = TRUE)) {
    source("prototypes/conversation-history/browser.R")
    check_history_navigation(store, reader, first$pinned_inputs$document_id)
  }
  b$session$setInputs(reader_chat_history_delete = list(id = id))
  rename(c, "Deleted ferry")
  stopifnot(length(c$conflicts()) == 2L, !length(other$conflicts()))
  c$session$setInputs(reader_chat_history_new = 3L)
  c$backend$put(part, stale)
  original$id <- "late"
  c$backend$put(part, original)
  after <- history_session(store, reader)
  retained <- store_list_reader_feedback(store, reader)[[target$target_id]]
  stopifnot(identical(
    canonical_json(retained$snapshot),
    canonical_json(target$snapshot)
  ))
  bytes <- canonical_json(history_index(store, reader))
  stopifnot(
    is.null(after$backend$get(part, id)),
    is.null(after$backend$get(part, "late")),
    length(after$backend$list(part)) == 1L,
    !length(after$backend$search(part, "Ferry")),
    length(after$select(id_for(second))) == 2L,
    !grepl(
      "credential-marker|private-marker|cite_passages|18 minutes|120 people|How many passengers|Ferry details|Deleted ferry",
      bytes
    ),
    length(provider$requests("first")) == 4L,
    length(provider$requests("second")) == 2L
  )
  document_id <- first$pinned_inputs$document_id
  stopifnot(
    is.null(store_get_agent_run(store, reader, first$run_id)),
    is.null(store_get_agent_run(store, reader, followup$run_id)),
    identical(question_ids(store, reader, document_id), second$run_id)
  )
  store_disable_reader(store, reader, "operator:test", "Access revoked")
  after$backend$delete(part, id_for(second))
  stopifnot(
    !length(after$backend$list(part)),
    is.null(after$backend$get(part, id_for(second))),
    identical(question_ids(store, reader, document_id), second$run_id)
  )
  # Restore only this test fixture so we can exercise the final deletion.
  if (mode == "postgres") {
    DBI::dbExecute(
      store$pool,
      "UPDATE readers SET status = 'active', disabled_at = NULL WHERE reader_id = $1",
      params = list(reader)
    )
  } else {
    store$memory$readers$status[
      store$memory$readers$reader_id == reader
    ] <- "active"
  }
  stopifnot(length(after$select(id_for(second))) == 2L)
  after$backend$delete(part, id_for(second))
  stopifnot(
    !length(question_ids(store, reader, document_id)),
    is.null(store_get_latest_agent_run(
      store,
      reader,
      "question",
      "completed",
      history = TRUE
    )),
    !length(store_list_question_agent_runs(
      store,
      reader,
      document_id,
      history = TRUE
    )),
    length(store_list_reader_feedback(store, reader)) == 1L
  )
  cat(
    mode,
    if (expire) "after expiry" else "before expiry",
    "passed with three exchanges in two Conversations, two explicit deletions and no replay requests\n"
  )
}

exercise_history("memory")
exercise_history("postgres")
exercise_history("memory", expire = TRUE)
exercise_history("postgres", expire = TRUE)
