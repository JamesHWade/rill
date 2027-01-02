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

testthat::test_that("an open link takes the title that its page turns out to have", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  reader <- config$actor_id
  sent <- send_link(store, reader, "https://example.net/essay")
  shiny::testServer(rill_server(config, store), {
    session$setInputs(view = "all")
    session$setInputs(select_entry = list(id = sent$entry_id))
    testthat::expect_match(output$reader_header$html, "example.net/essay</h1>")

    # The hourly check, which runs in another process.
    link <- store_claim_sent_link(
      store,
      reader,
      sent$entry_id,
      now = Sys.time() + 1
    )
    store_fail_sent_link(store, link, "no_article", title = "A harbor film")
    session$elapse(2100)
    testthat::expect_match(output$reader_header$html, "find an article")
    testthat::expect_match(output$reader_header$html, "A harbor film</h1>")
  })
})

testthat::test_that("text that arrives before the first look still shows", {
  seen <- NULL
  store <- sent_link_test_store("memory")
  sent <- send_link(store, "reader", "https://example.net/essay")
  shiny::testServer(
    function(input, output, session) {
      copy <- shiny::reactiveVal(NULL)
      link <- sent_link_watch(
        session,
        store,
        "reader",
        entry_id = shiny::reactive(input$open),
        copy = copy,
        arrived = function(entry_id) {
          seen <<- c(seen, entry_id)
          copy("the text")
        }
      )
    },
    {
      fill_sent_link(store, sent$entry_id, "https://example.net/essay")
      session$setInputs(open = sent$entry_id)
      testthat::expect_identical(seen, sent$entry_id)
      testthat::expect_null(link())
    }
  )
})

testthat::test_that("a link's page survives a moment without the database", {
  away <- FALSE
  look <- store_get_sent_link
  testthat::local_mocked_bindings(store_get_sent_link = function(...) {
    if (away) stop("The database is away.") else look(...)
  })
  store <- sent_link_test_store("memory")
  sent <- send_link(store, "reader", "https://example.net/essay")
  shiny::testServer(
    function(input, output, session) {
      link <- sent_link_watch(
        session,
        store,
        "reader",
        entry_id = shiny::reactive(input$open),
        copy = \() NULL,
        arrived = \(entry_id) stop("Nothing arrived.")
      )
    },
    {
      session$setInputs(open = sent$entry_id)
      away <<- TRUE
      session$elapse(2100)
      testthat::expect_identical(link()$entry_id, sent$entry_id)
      away <<- FALSE
      session$elapse(30100)
      testthat::expect_identical(link()$entry_id, sent$entry_id)
    }
  )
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

testthat::test_that("the Reader can ask for a page again", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  status <- 404L
  local_sent_link_pages(\(url) sent_link_response(url = url, status = status))
  links <- sent_link_fetcher(store)
  sent <- send_link(store, config$actor_id, "https://example.net/essay")
  links$request(config$actor_id, sent$entry_id)
  later::with_temp_loop(shiny::testServer(
    rill_server(config, store, links = links),
    {
      session$setInputs(view = "all")
      session$setInputs(select_entry = list(id = sent$entry_id))
      testthat::expect_no_match(output$reader_header$html, "Try again")
      finish_sent_links(links)
      session$flushReact()
      testthat::expect_match(output$reader_header$html, "no such page")
      testthat::expect_match(output$reader_header$html, "Try again")

      status <<- 200L
      session$setInputs(retry_link = 1L)
      testthat::expect_match(output$reader_header$html, "getting the text")
      finish_sent_links(links)
      session$flushReact()
      testthat::expect_match(output$reader_body$html, "Because it does")
      testthat::expect_match(output$story_list$html, "Why reading still")
    }
  ))
})

testthat::test_that("an open link gives way to the story that has its page", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  known <- capture_document(store, capture_test_payload(), config$actor_id)
  local_sent_link_pages(function(url) {
    sent_link_response(
      url = if (grepl("short", url)) "https://example.com/notes/one" else url
    )
  })
  links <- sent_link_fetcher(store)
  short <- send_link(store, config$actor_id, "https://short.example/1")
  other <- send_link(store, config$actor_id, "https://example.net/essay")
  opened <- list()
  later::with_temp_loop(shiny::testServer(
    rill_server(config, store, links = links),
    {
      session$sendCustomMessage <- function(type, message) {
        if (identical(type, "rill-open-story")) {
          opened[[length(opened) + 1L]] <<- message
        }
      }
      session$setInputs(view = "all")
      session$setInputs(select_entry = list(id = short$entry_id))
      # Both finish before the page hears about either.
      for (sent in list(short, other)) {
        links$request(config$actor_id, sent$entry_id)
      }
      finish_sent_links(links)
      session$flushReact()
      testthat::expect_identical(
        opened,
        list(list(id = known$entry_id, instead_of = short$entry_id))
      )
      # Until the browser opens that story, the link stays on the screen.
      session$elapse(2100)
      testthat::expect_identical(selected_id(), short$entry_id)
      testthat::expect_match(output$reader_header$html, "getting the text")
    }
  ))
})
