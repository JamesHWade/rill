testthat::test_that("browser Notes has a separate, explicit destination", {
  testthat::expect_identical(notes_link_base(""), "")
  for (base in c("https://notes.example.org/", "http://127.0.0.1:8897/")) {
    testthat::expect_identical(notes_link_base(base), base)
  }
  for (bad in c(
    "malformed",
    "http://example.org/",
    "https://a:b@host/",
    "https://host/?file=other",
    "https://host/#other",
    "javascript:alert(1)"
  )) {
    testthat::expect_error(
      notes_link_base(bad),
      class = "rill_notes_base_invalid"
    )
  }
})

testthat::test_that("memory keeps citations separate from changing highlights", {
  expect_passage_links_contract("memory")
})

testthat::test_that("postgres keeps citations separate from changing highlights", {
  expect_passage_links_contract("postgres")
})

testthat::test_that("passage links use a clean configured address or the current reader", {
  testthat::expect_identical(passage_link_base(""), "")
  base <- "https://reader.example.org/reading/"
  testthat::expect_identical(passage_link_base(base), base)
  for (bad in c(
    "http://example.org",
    "https://a:b@host/",
    "https://example.org/?q=1",
    "https://example.org/#private",
    "javascript:alert(1)"
  )) {
    testthat::expect_error(
      passage_link_base(bad),
      class = "rill_link_base_invalid"
    )
  }
})

testthat::test_that("a citation replaces a stale copy of the same story in this tab", {
  store <- highlight_test_store()
  shiny::testServer(rill_server(newsletter_server_config(), store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    session$setInputs(select_entry = list(id = "story-1"))
    original <- selected_document()$document_id
    revised <- save_highlight_test_copy(
      store,
      highlight_test_markdown("Another crossing.")
    )
    mark_test_passage(store, "captain waved", id = "wave")
    link <- passage_link_create(store, "reader-1", "wave")
    testthat::expect_identical(selected_document()$document_id, original)
    session$setInputs(
      select_entry = list(
        id = "story-1",
        surface = "highlights",
        passage_id = link$passage_id
      )
    )
    testthat::expect_identical(
      selected_document()$document_id,
      revised$document_id
    )
    testthat::expect_null(older_copy())
  })
})

testthat::test_that("an answer's passage opens the copy it came from", {
  store <- highlight_test_store()
  shiny::testServer(rill_server(newsletter_server_config(), store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    session$setInputs(select_entry = list(id = "story-1"))
    original <- selected_document()$document_id
    save_highlight_test_copy(
      store,
      highlight_test_markdown("Another crossing.")
    )
    session$setInputs(
      select_entry = list(
        id = "story-1",
        surface = "story_list",
        document_id = original,
        nonce = 1
      )
    )
    testthat::expect_identical(selected_document()$document_id, original)
    testthat::expect_identical(older_copy(), "answer")
  })
})
