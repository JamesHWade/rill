testthat::test_that("a link without text says what Rill knows", {
  now <- as.POSIXct("2027-01-02 15:00:00", tz = "UTC")
  entry <- list(
    entry_id = "entry",
    title = "Why reading still matters",
    url = "https://example.net/essay?a=1&b=2",
    inserted_at = "2027-01-02 14:55:00 UTC"
  )
  link <- list(
    attempts = 1L,
    next_attempt_at = now + 60,
    token = NA_character_,
    reason = NA_character_
  )
  said <- function(...) {
    ui <- sent_link_header_ui(entry, utils::modifyList(link, list(...)), now)
    doc <- xml2::read_html(as.character(ui))
    parts <- xml2::xml_find_all(
      doc,
      "//h1 | //p | //div[@class='article-byline'] | //div/a | //button"
    )
    cat(gsub("\\s+", " ", xml2::xml_text(parts, trim = TRUE)), sep = "\n")
  }

  testthat::expect_snapshot({
    said()
    said(reason = "unreachable")
    said(reason = "unreachable", token = "someone")
    said(reason = "blocked", next_attempt_at = as.POSIXct(NA))
    said(reason = "file", next_attempt_at = as.POSIXct(NA))
    said(next_attempt_at = as.POSIXct(NA))
  })
})

testthat::test_that("an open link turns into its story when the text arrives", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  reader <- config$actor_id
  sent <- send_link(store, reader, "https://example.net/essay")
  shiny::testServer(rill_server(config, store), {
    session$setInputs(view = "all")
    session$setInputs(select_entry = list(id = sent$entry_id))

    testthat::expect_identical(selected_id(), sent$entry_id)
    testthat::expect_match(output$reader_header$html, "getting the text")
    testthat::expect_match(output$reader_header$html, 'id="delete_capture"')
    testthat::expect_match(output$reader_body$html, 'id="reader-document"')
    testthat::expect_no_match(output$reader_body$html, "data-document-id")
    testthat::expect_match(output$reader_toolbar$html, "toggle_star")
    testthat::expect_no_match(output$reader_toolbar$html, "Ask Rill")

    capture_document(
      store,
      capture_test_payload(
        source_url = "https://example.net/essay",
        canonical_url = "https://example.net/essay"
      ),
      reader
    )
    session$elapse(2100)
    testthat::expect_match(output$reader_header$html, "Captured copy")
    testthat::expect_match(output$reader_body$html, "Source-grounded text")
    testthat::expect_match(output$reader_toolbar$html, "Ask Rill")
  })
})

testthat::test_that("the browser doesn't get a link ready as a story", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  sent <- send_link(store, config$actor_id, "https://example.net/essay")
  ready <- list()
  later::with_temp_loop(shiny::testServer(rill_server(config, store), {
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rill-ready-story")) {
        ready[[length(ready) + 1L]] <<- message
      }
    }
    session$setInputs(ready_stories = list(ids = list(sent$entry_id)))
    later::run_now(0.1)
    testthat::expect_identical(ready, list(list(entry_id = sent$entry_id)))
  }))
})
