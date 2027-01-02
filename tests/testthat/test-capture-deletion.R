testthat::test_that("memory deletes a captured page and what was made from it", {
  expect_capture_deletion_contract("memory")
})

testthat::test_that("PostgreSQL deletes a captured page and what was made from it", {
  expect_capture_deletion_contract("postgres")
})

testthat::test_that("memory gives a story back its public copy", {
  expect_capture_fallback_contract("memory")
})

testthat::test_that("PostgreSQL gives a story back its public copy", {
  expect_capture_fallback_contract("postgres")
})

testthat::test_that("memory deletes only what the Reader agreed to", {
  expect_capture_agreement_contract("memory")
})

testthat::test_that("PostgreSQL deletes only what the Reader agreed to", {
  expect_capture_agreement_contract("postgres")
})

testthat::test_that("another device can't add to a page while it's being deleted", {
  test <- capture_deletion_test_store("postgres")
  store <- test$store
  page <- capture_document(store, capture_test_payload(), test$reader)
  mark <- function(id, passage) {
    highlight_save(store, test$reader, id, page$document_id, passage)
  }
  mark("first", "local document")
  # The second device gives up instead of waiting.
  connections <- lapply(1:2, \(index) pool::poolCheckout(store$pool))
  for (connection in connections) {
    DBI::dbExecute(connection, "SET lock_timeout = '200ms'")
    pool::poolReturn(connection)
  }
  delete_capture <- postgres_delete_capture
  attempts <- list(
    note = \() highlight_set_note(store, test$reader, "first", "New."),
    highlight = \() mark("second", "grounded text"),
    link = \() passage_link_create(store, test$reader, "first")
  )
  said <- NULL
  testthat::local_mocked_bindings(
    postgres_delete_capture = function(...) {
      said <<- vapply(
        attempts,
        \(attempt) {
          tryCatch(
            {
              attempt()
              "saved"
            },
            error = conditionMessage
          )
        },
        ""
      )
      delete_capture(...)
    }
  )

  store_delete_capture(
    store,
    test$reader,
    capture_deletion(store, test$reader, page$entry_id)
  )

  testthat::expect_match(said, "lock timeout", all = TRUE)
  testthat::expect_null(store_get_entry(store, test$reader, page$entry_id))
})

testthat::test_that("the dialog names what goes with a page", {
  plan <- list(
    entry_id = "entry",
    document_ids = "one",
    highlight_ids = character(),
    noted_ids = character(),
    passage_ids = character(),
    stays = FALSE,
    question_ids = character()
  )
  said <- function(...) {
    ui <- capture_deletion_ui(utils::modifyList(plan, list(...)), "<Tides>")
    doc <- xml2::read_html(as.character(ui))
    parts <- xml2::xml_find_all(doc, "//h4 | //p | //li | //button")
    cat(xml2::xml_text(parts, trim = TRUE), sep = "\n")
  }

  testthat::expect_snapshot({
    said()
    said(
      document_ids = c("one", "two"),
      highlight_ids = c("a", "b", "c"),
      noted_ids = "a",
      passage_ids = "p",
      question_ids = c("q", "r")
    )
    said(stays = TRUE, highlight_ids = "a", noted_ids = "a")
    said(document_ids = character(), sent_link = TRUE)
  })
})

testthat::test_that("only a captured copy offers to delete itself", {
  offers <- function(method, ...) {
    document <- list(
      title = "Tides",
      acquisition_method = method,
      word_count = 300L,
      markdown = "Tides.",
      provenance = list()
    )
    ui <- reader_article_header_ui(
      list(title = "Tides", library_access = TRUE),
      document,
      ...
    )
    grepl('id="delete_capture"', as.character(ui), fixed = TRUE)
  }

  testthat::expect_identical(offers("browser_capture"), TRUE)
  testthat::expect_identical(offers("link_capture"), TRUE)
  testthat::expect_identical(offers("web_extraction"), FALSE)
  testthat::expect_identical(
    offers("browser_capture", older_copy = "highlight"),
    FALSE
  )
})

testthat::test_that("deleting the open page closes it here and in another tab", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  config$refresh_on_start <- FALSE
  store <- rill_store(config)
  page <- capture_document(store, capture_test_payload(), config$actor_id)
  captures <- function() {
    store_list_feeds(store, config$actor_id, "capture")$entry_count
  }

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    session$setInputs(select_entry = list(id = page$entry_id))
    testthat::expect_match(output$reader_header$html, "delete_capture")

    session$setInputs(delete_capture = 1L)
    session$setInputs(cancel_delete_capture = 1L)
    session$setInputs(confirm_delete_capture = 1L)
    testthat::expect_identical(selected_id(), page$entry_id)
    testthat::expect_identical(captures(), 1L)

    session$setInputs(delete_capture = 2L)
    session$setInputs(confirm_delete_capture = 2L)
    testthat::expect_null(selected_id())
    testthat::expect_identical(captures(), 0L)
    testthat::expect_no_match(
      as.character(output$feed_nav$html),
      "Local captures"
    )

    # Another tab still has the page open when it goes.
    again <- capture_document(store, capture_test_payload(), config$actor_id)
    session$setInputs(select_entry = list(id = again$entry_id, nonce = 2))
    testthat::expect_identical(selected_id(), again$entry_id)
    store_delete_capture(
      store,
      config$actor_id,
      capture_deletion(store, config$actor_id, again$entry_id)
    )
    bump_refresh()
    session$flushReact()
    testthat::expect_null(selected_id())
  })
})

testthat::test_that("deleting the copy of a Feed's story keeps the story open", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  config$refresh_on_start <- FALSE
  store <- rill_store(config)
  story <- store_list_entries(store, config$actor_id, "all")[1L, ]
  public <- store_get_document(store, config$actor_id, story$entry_id)
  capture_document(
    store,
    capture_test_payload(
      source_url = story$url,
      canonical_url = story$canonical_url
    ),
    config$actor_id
  )

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "all")
    session$setInputs(select_entry = list(id = story$entry_id))
    testthat::expect_match(output$reader_body$html, "Source-grounded text")

    session$setInputs(delete_capture = 1L)
    session$setInputs(confirm_delete_capture = 1L)
    testthat::expect_identical(selected_id(), story$entry_id)
    testthat::expect_identical(
      selected_document()$document_id,
      public$document_id
    )
    testthat::expect_no_match(output$reader_body$html, "Source-grounded text")
    testthat::expect_no_match(output$reader_header$html, "delete_capture")
  })
})

testthat::test_that("a link without text can be deleted", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://example.net/essay")
    theirs <- send_link(store, "other", "https://example.net/essay")
    store_mark_opened(store, "reader", sent$entry_id)
    plan <- capture_deletion(store, "reader", sent$entry_id)
    testthat::expect_identical(plan$sent_link, TRUE)
    testthat::expect_null(capture_deletion(store, "other", sent$entry_id))

    store_delete_capture(store, "reader", plan)
    testthat::expect_identical(stored_entry_count(store, sent$entry_id), 0L)
    testthat::expect_null(store_get_sent_link(store, "reader", sent$entry_id))
    testthat::expect_identical(stored_entry_count(store, theirs$entry_id), 1L)
  }
})

testthat::test_that("a link deleted during its fetch stays deleted", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    url <- "https://example.net/essay"
    sent <- send_link(store, "reader", url)
    link <- claim_test_link(store, sent$entry_id)
    plan <- capture_deletion(store, "reader", sent$entry_id)
    store_delete_capture(store, "reader", plan)

    testthat::expect_null(
      store_fill_sent_link(store, link, sent_link_page(url))
    )
    testthat::expect_identical(stored_entry_count(store, sent$entry_id), 0L)
  }
})

testthat::test_that("deleting a link waits for its page to be saved", {
  store <- sent_link_test_store("postgres")
  sent <- send_link(store, "reader", "https://example.net/essay")
  plan <- capture_deletion(store, "reader", sent$entry_id)
  another_tab <- local_impatient_store(store)
  deleted <- NULL
  save <- save_capture
  testthat::local_mocked_bindings(save_capture = function(...) {
    deleted <<- tryCatch(
      store_delete_capture(another_tab, "reader", plan),
      error = conditionMessage
    )
    save(...)
  })
  fill_sent_link(store, sent$entry_id, "https://example.net/essay")

  testthat::expect_match(deleted, "lock timeout")
  testthat::expect_error(
    store_delete_capture(store, "reader", plan),
    class = "rill_capture_deletion_changed"
  )
})

testthat::test_that("text that arrives first stops a link's deletion", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    url <- "https://example.net/essay"
    sent <- send_link(store, "reader", url)
    plan <- capture_deletion(store, "reader", sent$entry_id)
    capture_document(
      store,
      capture_test_payload(source_url = url, canonical_url = url),
      "reader"
    )
    testthat::expect_error(
      store_delete_capture(store, "reader", plan),
      class = "rill_capture_deletion_changed"
    )
  }
})
