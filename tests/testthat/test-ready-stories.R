testthat::test_that("stories are made ready one at a time for the latest request", {
  sent <- list()
  asked <- character()
  soon <- NULL
  turn <- function() {
    run <- soon
    soon <<- NULL
    if (is.function(run)) run()
  }
  shiny::testServer(
    function(input, output, session) {
      session$sendCustomMessage <- function(type, message) {
        testthat::expect_identical(type, "rill-ready-story")
        sent[[length(sent) + 1L]] <<- message
      }
      render <- function(entry_id) {
        asked <<- c(asked, entry_id)
        switch(
          entry_id,
          gone = NULL,
          broken = stop("no story"),
          list(
            document_id = paste0("document-", entry_id),
            toolbar = shiny::tags$div("Save"),
            header = shiny::tags$h1("Title"),
            body = shiny::tags$p("Text")
          )
        )
      }
      ready_stories_server(input, session, render, soon = function(run) {
        testthat::expect_null(soon)
        soon <<- run
        \() NULL
      })
    },
    {
      session$setInputs(ready_stories = list(ids = list("a", "b", "c")))
      turn()
      testthat::expect_identical(asked, "a")
      session$setInputs(ready_stories = list(ids = list("gone", "broken", "d")))
      replicate(3, turn())
      testthat::expect_identical(asked, c("a", "gone", "broken", "d"))
      testthat::expect_null(soon)
      testthat::expect_identical(
        sent[[1L]],
        list(
          entry_id = "a",
          document_id = "document-a",
          toolbar = "<div>Save</div>",
          header = "<h1>Title</h1>",
          body = "<p>Text</p>"
        )
      )
      testthat::expect_identical(sent[[2L]], list(entry_id = "gone"))
      testthat::expect_identical(sent[[3L]], list(entry_id = "broken"))
      testthat::expect_length(sent, 4L)

      session$setInputs(ready_stories = list(ids = list(1, 2)))
      session$setInputs(ready_stories = list(ids = NULL))
      testthat::expect_null(soon)
      session$setInputs(ready_stories = list(ids = as.list(letters)))
      replicate(10, turn())
      testthat::expect_identical(
        asked[-(1:4)],
        letters[seq_len(ready_stories_limit)]
      )
    }
  )
})

testthat::test_that("a very long story opens the usual way", {
  story <- list(
    document_id = "document",
    toolbar = "toolbar",
    header = "header",
    body = strrep("a", ready_story_bytes)
  )
  testthat::expect_null(ready_story_message(story))
  story$body <- "body"
  testthat::expect_identical(ready_story_message(story), story)
})

testthat::test_that("a ready story is what opening it would show", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  sent <- list()
  shiny::testServer(rill_server(config, store), {
    session$sendCustomMessage <- function(type, message) {
      sent[[length(sent) + 1L]] <<- list(type = type, message = message)
    }
    of_type <- function(type) {
      Filter(\(item) identical(item$type, type), sent) |>
        lapply(`[[`, "message")
    }
    session$setInputs(view = "all")
    session$setInputs(select_entry = list(id = "sample-entry-1", request = 1L))
    session$setInputs(ready_stories = list(ids = list("sample-entry-2")))
    for (turn in 1:3) {
      later::run_now(0)
    }
    ready <- of_type("rill-ready-story")
    testthat::expect_length(ready, 1L)
    testthat::expect_identical(selected_id(), "sample-entry-1")
    read_at <- store_get_entry(store, config$actor_id, "sample-entry-2")$read_at
    testthat::expect_identical(is.na(read_at %||% NA), TRUE)

    session$setInputs(select_entry = list(id = "sample-entry-2", request = 2L))
    testthat::expect_identical(
      output$reader_toolbar$html |> as.character(),
      ready[[1L]]$toolbar
    )
    testthat::expect_identical(
      output$reader_header$html |> as.character(),
      ready[[1L]]$header
    )
    # bslib numbers its accordions at random.
    same_ids <- \(html) gsub("(bslib-accordion[a-z-]*)-[0-9]+", "\\1", html)
    testthat::expect_identical(
      same_ids(as.character(output$reader_body$html)),
      same_ids(ready[[1L]]$body)
    )
    testthat::expect_identical(
      lapply(of_type("rill-selection-accepted"), `[[`, "request"),
      list(1L, 2L)
    )
  })
})

testthat::test_that("a refused story puts the open one back", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  refused <- list()
  draws <- 0L
  document_ui <- reader_document_ui
  testthat::local_mocked_bindings(reader_document_ui = function(...) {
    draws <<- draws + 1L
    document_ui(...)
  })
  shiny::testServer(rill_server(config, store), {
    session$sendCustomMessage <- function(type, message) {
      if (identical(type, "rill-selection-rejected")) {
        refused[[length(refused) + 1L]] <<- message
      }
    }
    session$setInputs(view = "all")
    session$setInputs(select_entry = list(id = "sample-entry-1", request = 1L))
    output$reader_body
    before <- draws
    session$setInputs(select_entry = list(id = "missing", request = 2L))
    testthat::expect_match(
      output$reader_toolbar$html,
      'data-story="sample-entry-1"',
      fixed = TRUE
    )
    output$reader_body
    testthat::expect_gt(draws, before)
    testthat::expect_identical(
      refused,
      list(list(entry_id = "missing", request = 2L))
    )
  })
})

testthat::test_that("an action meant for a refused story doesn't reach the open one", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  open <- "sample-entry-1"
  shiny::testServer(rill_server(config, store), {
    flags <- function() {
      entry <- store_get_entry(store, config$actor_id, open)
      c(
        saved = isTRUE(entry$saved),
        starred = isTRUE(entry$starred),
        read = store_scalar_string(as.character(entry$read_at %||% ""))
      )
    }
    session$setInputs(
      select_entry = NULL,
      toggle_save = NULL,
      toggle_star = NULL,
      mark_unread = NULL
    )
    session$setInputs(select_entry = list(id = open, request = 1L))
    session$setInputs(select_entry = list(id = "missing", request = 2L))
    session$setInputs(toggle_save = 1L, toggle_star = 1L, mark_unread = 1L)
    untouched <- c(saved = FALSE, starred = FALSE, read = TRUE)
    testthat::expect_identical(flags(), untouched)
    # The page answers for an earlier refusal.
    session$setInputs(refusal_seen = 1L)
    session$setInputs(toggle_save = 2L)
    testthat::expect_identical(flags(), untouched)

    session$setInputs(refusal_seen = 2L)
    session$setInputs(toggle_save = 3L)
    testthat::expect_identical(flags()[["saved"]], TRUE)

    # Opening another story ends it too.
    session$setInputs(select_entry = list(id = "missing", request = 3L))
    session$setInputs(select_entry = list(id = open, request = 4L))
    session$setInputs(toggle_star = 2L)
    testthat::expect_identical(flags()[["starred"]], TRUE)
  })
})
