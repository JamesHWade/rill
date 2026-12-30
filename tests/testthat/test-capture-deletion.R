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
