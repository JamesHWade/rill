capture_deletion_test_store <- function(backend, env = parent.frame()) {
  withr::local_envvar(DATABASE_URL = "", .local_envir = env)
  config <- ask_rill_test_config()
  store <- local_orientation_backend_store(backend, config$actor_id, env = env)
  allow_test_questions(store, config)
  list(store = store, config = config, reader = config$actor_id)
}

stored_entry_count <- function(store, entry_id) {
  if (identical(store$mode, "postgres")) {
    return(
      DBI::dbGetQuery(
        store$pool,
        "SELECT count(*)::integer AS n FROM entries WHERE entry_id = $1",
        params = list(entry_id)
      )$n
    )
  }
  sum(store$memory$entries$entry_id == entry_id)
}

expect_capture_deletion_contract <- function(backend) {
  test <- capture_deletion_test_store(backend, env = parent.frame())
  store <- test$store
  reader <- test$reader
  fakes <- local_fake_reader_agents()
  store_ensure_reader(store, "other")
  save <- function(reader_id, id = "one") {
    capture_document(
      store,
      capture_test_payload(capture_id = id),
      reader_id
    )
  }
  first <- save(reader)
  page <- save(reader, "two")
  theirs <- save("other")
  entry_id <- page$entry_id
  store_mark_opened(store, reader, entry_id)
  highlight_save(
    store,
    reader,
    "mark",
    page$document_id,
    "Source-grounded text",
    note = "Keep"
  )
  highlight_save(store, "other", "mark", theirs$document_id, "grounded text")
  link <- passage_link_create(store, reader, "mark")
  asked <- ask_rill(
    store,
    test$config,
    reader,
    "session",
    store_get_document(store, reader, entry_id),
    "What?",
    "key"
  )
  plan <- function() capture_deletion(store, reader, entry_id)
  testthat::expect_error(
    store_delete_capture(store, reader, plan()),
    class = "rill_capture_deletion_busy"
  )
  fakes$latest()$say("Private answer")
  fakes$latest()$end()
  wait_until(asked$live$ended)
  # One answer about another story quotes this page, and one doesn't.
  other <- store_list_entries(store, reader, "all")
  other <- other$entry_id[other$entry_id != entry_id][[1L]]
  ask_about_other <- function(key, ...) {
    asked <- ask_rill(
      store,
      test$config,
      reader,
      "session",
      store_get_document(store, reader, other),
      "What else?",
      key
    )
    captured <- store_get_document(store, reader, entry_id)
    fakes$latest()$evidence$open(captured, captured$markdown)
    if (...length()) {
      fakes$latest()$cite(...)
    }
    fakes$latest()$say("Something. [^1]")
    fakes$latest()$end()
    wait_until(asked$live$ended)
    asked$live$run$run_id
  }
  quoting <- ask_about_other("quotes", "Source-grounded text")
  kept <- ask_about_other("doesn't")

  testthat::expect_identical(
    plan(),
    list(
      entry_id = entry_id,
      document_ids = sort(c(first$document_id, page$document_id)),
      highlight_ids = "mark",
      noted_ids = "mark",
      passage_ids = link$passage_id,
      stays = FALSE,
      sent_link = FALSE,
      question_ids = sort(c(asked$live$run$run_id, quoting))
    )
  )
  store_delete_capture(store, reader, plan())

  testthat::expect_null(store_get_entry(store, reader, entry_id))
  testthat::expect_null(plan())
  testthat::expect_null(store_get_document_record(store, page$document_id))
  testthat::expect_identical(stored_entry_count(store, entry_id), 0L)
  testthat::expect_length(store_list_highlights(store, reader), 0L)
  testthat::expect_length(question_ids(store, reader, page$document_id), 0L)
  testthat::expect_null(store_get_agent_run(store, reader, quoting))
  testthat::expect_identical(
    store_get_agent_run(store, reader, kept)$status,
    "completed"
  )
  testthat::expect_error(
    passage_link_read(store, reader, link$passage_id),
    class = "rill_highlight_not_found"
  )
  testthat::expect_identical(
    store_list_feeds(store, reader, "capture")$entry_count,
    0L
  )

  # Another Reader's Capture of the same page is theirs.
  testthat::expect_length(store_list_highlights(store, "other"), 1L)
  testthat::expect_identical(
    store_get_document(store, "other", theirs$entry_id)$document_id,
    theirs$document_id
  )

  # Saving the page again starts over, even with the same request.
  again <- save(reader, "two")
  testthat::expect_identical(again$created, TRUE)
  testthat::expect_in(
    again$entry_id,
    store_list_entries(store, reader, "unread")$entry_id
  )
  testthat::expect_length(plan()$highlight_ids, 0L)
}

expect_capture_fallback_contract <- function(backend) {
  test <- capture_deletion_test_store(backend, env = parent.frame())
  store <- test$store
  reader <- test$reader
  story <- store_list_entries(store, reader, "all")[1L, ]
  public <- store_get_document(store, reader, story$entry_id)
  store_set_entry_flag(store, reader, story$entry_id, "starred", TRUE)
  mine <- capture_document(
    store,
    capture_test_payload(
      source_url = story$url,
      canonical_url = story$canonical_url
    ),
    reader
  )
  testthat::expect_identical(mine$entry_id, story$entry_id)
  highlight_save(store, reader, "mine", mine$document_id, "local document")

  plan <- capture_deletion(store, reader, story$entry_id)
  testthat::expect_identical(plan$stays, TRUE)
  store_delete_capture(store, reader, plan)

  entry <- store_get_entry(store, reader, story$entry_id)
  testthat::expect_identical(entry$starred, TRUE)
  testthat::expect_identical(
    store_get_document(store, reader, story$entry_id)$document_id,
    public$document_id
  )
  testthat::expect_null(store_get_document_record(store, mine$document_id))
  testthat::expect_length(store_list_highlights(store, reader), 0L)
}

expect_capture_agreement_contract <- function(backend) {
  test <- capture_deletion_test_store(backend, env = parent.frame())
  store <- test$store
  reader <- test$reader
  store_ensure_reader(store, "other")
  page <- capture_document(store, capture_test_payload(), reader)
  agreed <- capture_deletion(store, reader, page$entry_id)
  refuse <- function(plan, reader_id = reader) {
    testthat::expect_error(
      store_delete_capture(store, reader_id, plan),
      class = "rill_capture_deletion_changed"
    )
    testthat::expect_identical(
      store_get_document(store, reader, page$entry_id)$document_id,
      page$document_id
    )
  }

  testthat::expect_null(capture_deletion(store, "other", page$entry_id))
  refuse(agreed, "other")
  highlight_save(store, reader, "new", page$document_id, "grounded text")
  refuse(agreed)
  testthat::expect_length(store_list_highlights(store, reader), 1L)

  agreed <- capture_deletion(store, reader, page$entry_id)
  highlight_set_note(store, reader, "new", "A thought")
  refuse(agreed)

  # A story with only a public copy has nothing of the Reader's to delete.
  story <- store_list_entries(store, reader, "all")
  story <- story[story$entry_id != page$entry_id, ][1L, ]
  testthat::expect_null(capture_deletion(store, reader, story$entry_id))
}
