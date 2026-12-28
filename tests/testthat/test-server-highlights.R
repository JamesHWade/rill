testthat::test_that("the browser's changes are saved, answered and undone", {
  store <- highlight_test_store()
  shiny::testServer(highlights_test_app(store), {
    answers <- capture_highlight_answers(session)
    document <- store_get_document(store, "reader-1", "story-1")
    marked <- function() as.character(output$story_highlights$html)
    testthat::expect_match(marked(), document$document_id, fixed = TRUE)
    testthat::expect_no_match(marked(), "reader-1", fixed = TRUE)
    ask <- function(action, ...) {
      request <- paste0("request-", length(answers()) + 1L)
      session$setInputs(
        highlight_action = list(action = action, request = request, ...)
      )
      answer <- utils::tail(answers(), 1L)[[1L]]
      testthat::expect_identical(answer$request, request)
      answer
    }

    saved <- ask(
      "save",
      highlight_id = "mine",
      document_id = document$document_id,
      passage = "ferrywaslate",
      occurrence = 2L,
      note = "<b>Again</b>"
    )
    testthat::expect_identical(saved$ok, TRUE)
    testthat::expect_match(marked(), 'data-occurrence="2"', fixed = TRUE)
    testthat::expect_match(marked(), "&lt;b&gt;Again&lt;/b&gt;", fixed = TRUE)
    ask(
      "save",
      highlight_id = "mine",
      document_id = document$document_id,
      passage = "ferrywaslate",
      occurrence = 2L,
      note = "Again",
      was = list("<b>Again</b>")
    )
    testthat::expect_no_match(marked(), "&lt;b&gt;", fixed = TRUE)

    deleted <- ask("note", highlight_id = "mine", note = NULL)
    testthat::expect_no_match(marked(), "Again")
    ask("undo", undo = deleted$undo)
    testthat::expect_match(marked(), "Again")
    removed <- ask("remove", highlight_id = "mine")
    testthat::expect_no_match(marked(), "ferry was late")
    ask("undo", undo = removed$undo)
    testthat::expect_match(marked(), "ferry was late")
  })
})

testthat::test_that("a change that can't be saved says why", {
  store <- highlight_test_store()
  logged <- list()
  testthat::local_mocked_bindings(
    telemetry_log = \(...) logged[[length(logged) + 1L]] <<- list(...)
  )
  shiny::testServer(highlights_test_app(store), {
    answers <- capture_highlight_answers(session)
    document <- store_get_document(store, "reader-1", "story-1")
    save <- function(...) {
      session$setInputs(
        highlight_action = utils::modifyList(
          list(
            action = "save",
            request = rill_id(length(answers())),
            highlight_id = "mine",
            document_id = document$document_id,
            passage = "captain waved"
          ),
          list(...)
        )
      )
      utils::tail(answers(), 1L)[[1L]]
    }

    lost <- save(passage = "a private thought")
    testthat::expect_match(lost$message, "couldn't find that passage")
    testthat::expect_identical(lost$gone, TRUE)
    testthat::expect_match(
      save(note = strrep("a", 5001L))$message,
      "longer than 5000 characters"
    )
    testthat::expect_match(
      save(action = "note", note = "Kind.")$message,
      "removed that highlight somewhere else"
    )
    save()
    joined <- save(highlight_id = "wider", passage = "and the captain waved")
    save(action = "note", highlight_id = "wider", note = "Kind.")
    testthat::expect_match(
      save(action = "undo", undo = joined$undo)$message,
      "Not undone, because that highlight has changed since."
    )
    note <- \() highlight_get(store, "reader-1", "wider")$note
    save(action = "note", highlight_id = "wider", note = "Two.", was = list())
    testthat::expect_identical(note(), "Kind.\n\nTwo.")
    save(
      action = "note",
      highlight_id = "wider",
      note = "2.",
      was = list("Two.")
    )
    testthat::expect_identical(note(), "Kind.\n\n2.")
    save(action = "note", highlight_id = "wider", note = NULL)
    testthat::expect_null(note())
    testthat::expect_length(logged, 0L)

    testthat::with_mocked_bindings(
      answer <- save(note = "a private thought"),
      store_change_highlights = \(...) stop("near 'a private thought'")
    )
    testthat::expect_identical(answer$ok, FALSE)
    testthat::expect_identical(answer$gone, FALSE)
    testthat::expect_null(answer$message)
    testthat::expect_length(logged, 1L)
    testthat::expect_no_match(
      paste(unlist(logged), collapse = " "),
      "private thought"
    )

    # Nothing answers a request that makes no sense.
    count <- length(answers())
    session$setInputs(highlight_action = list(action = "undo", request = "a"))
    session$setInputs(highlight_action = list(action = "drop", request = "b"))
    session$setInputs(highlight_action = "save")
    testthat::expect_length(answers(), count)
  })
})

testthat::test_that("a story still opens when its highlights can't be read", {
  store <- highlight_test_store()
  testthat::local_mocked_bindings(
    store_list_highlights = \(...) stop("The database went away.")
  )
  shiny::testServer(highlights_test_app(store), {
    testthat::expect_match(
      as.character(output$story_highlights$html),
      'id="story-highlights"',
      fixed = TRUE
    )
  })
})

testthat::test_that("a changed story leads to the copy the Reader highlighted", {
  config <- newsletter_server_config()
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved")
  mark_test_passage(store, "Bring a coat")
  older <- store_get_document(store, "reader-1", "story-1")
  newer <- save_highlight_test_copy(
    store,
    sub("- Bring a coat.\n", "", highlight_test_markdown(), fixed = TRUE)
  )

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    session$setInputs(select_entry = list(id = "story-1"))
    marked <- function() as.character(output$story_highlights$html)
    header <- function() as.character(output$reader_header$html)
    changed <- as.character(output$changed_highlights$html)
    testthat::expect_match(changed, "One of your highlights isn't in the new")
    testthat::expect_match(
      changed,
      'data-highlight-id="Bring a coat"',
      fixed = TRUE
    )
    testthat::expect_match(marked(), newer$document_id, fixed = TRUE)
    testthat::expect_no_match(marked(), "coat")

    session$setInputs(highlighted_copy = list(highlight_id = "Bring a coat"))
    testthat::expect_match(header(), "The copy you highlighted")
    testthat::expect_match(marked(), older$document_id, fixed = TRUE)
    testthat::expect_match(marked(), "coat")
    testthat::expect_null(output$changed_highlights)

    session$setInputs(read_current_copy = 1)
    testthat::expect_no_match(header(), "The copy you highlighted")
    testthat::expect_match(marked(), newer$document_id, fixed = TRUE)

    # Highlighting is not an opinion about the story, and says nothing about
    # where the Reader is in it.
    state <- store_get_entry(store, "reader-1", "story-1")
    testthat::expect_identical(c(state$starred, state$saved), c(FALSE, FALSE))
  })
})

testthat::test_that("the Highlights page opens a story and takes it back", {
  store <- highlight_test_store()
  older <- store_get_document(store, "reader-1", "story-1")
  mark_test_passage(store, "captain waved", note = "Twice.")
  mark_test_passage(store, "Bring a coat")
  html <- \(value) as.character(value$html)

  shiny::testServer(rill_server(newsletter_server_config(), store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_highlights(session)
    testthat::expect_match(html(output$reader_header), 'id="rill-highlights"')
    testthat::expect_identical(
      output$highlights_count,
      "2 passages from 1 story"
    )
    session$setInputs(highlight_search = " twice ")
    testthat::expect_identical(output$highlights_count, "1 of 2 passages")
    testthat::expect_no_match(html(output$highlights_list), "Bring a coat")
    file <- readLines(output$download_highlights, encoding = "UTF-8")
    testthat::expect_identical(
      utils::tail(file, 3L),
      c("> captain waved", "", "Twice.")
    )

    # The passage is in the story as it is now.
    save_highlight_test_copy(store, highlight_test_markdown("One more line."))
    current <- store_get_document(store, "reader-1", "story-1")
    open_highlight(session, "captain waved")
    testthat::expect_match(html(output$reader_body), current$document_id)
    testthat::expect_match(html(output$reader_body), 'surface="highlights"')
    testthat::expect_match(
      html(output$reader_toolbar),
      "rillShowHighlights()",
      fixed = TRUE
    )
    testthat::expect_match(html(output$story_highlights), "captain waved")

    session$setInputs(close_reader = list(nonce = 1))
    testthat::expect_match(html(output$reader_header), 'value="twice"')

    # Now only the copy the Reader marked has it.
    save_highlight_test_copy(store, "Something else entirely.")
    open_highlight(session, "captain waved")
    testthat::expect_match(html(output$reader_body), older$document_id)
    testthat::expect_match(
      html(output$reader_header),
      "The copy you highlighted"
    )
    session$setInputs(read_current_copy = 1)
    testthat::expect_match(html(output$reader_body), "Something else entirely")

    # A story from the queue closes to Orientation, and the search has gone.
    session$setInputs(
      select_entry = list(id = "story-1", surface = "story_list")
    )
    session$setInputs(close_reader = list(nonce = 2))
    testthat::expect_no_match(html(output$reader_header), "rill-highlights")
    show_highlights(session)
    testthat::expect_identical(
      output$highlights_count,
      "2 passages from 1 story"
    )
    show_newsletter(session)
    testthat::expect_match(html(output$reader_header), "rill-newsletter")
  })
})

testthat::test_that("a highlighted story opens after its feed is archived", {
  store <- highlight_test_store()
  document <- store_get_document(store, "reader-1", "story-1")
  mark_test_passage(store, "captain waved")
  feed_id <- store_get_entry(store, "reader-1", "story-1")$feed_id
  store_unsubscribe_feed(store, "reader-1", feed_id)

  shiny::testServer(rill_server(newsletter_server_config(), store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_highlights(session)
    open_highlight(session, "captain waved")
    testthat::expect_match(
      as.character(output$reader_body$html),
      document$document_id
    )
  })
})

testthat::test_that("the page keeps up with other devices", {
  store <- highlight_test_store()
  shiny::testServer(rill_server(newsletter_server_config(), store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_highlights(session)
    page <- \() as.character(output$reader_header$html)
    testthat::expect_match(page(), "Nothing highlighted yet")
    mark_test_passage(store, "captain waved")
    show_highlights(session)
    testthat::expect_no_match(page(), "Nothing highlighted yet")

    highlight_remove(store, "reader-1", "captain waved")
    open_highlight(session, "captain waved")
    testthat::expect_match(page(), "Nothing highlighted yet")
  })
})

testthat::test_that("the page says when it can't get the highlights", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved")
  down <- TRUE
  stories <- highlighted_stories
  testthat::local_mocked_bindings(
    highlighted_stories = function(...) {
      if (down) stop("no database for 'captain waved'") else stories(...)
    },
    telemetry_log = function(level, name, attributes) {
      if (identical(name, "highlights.failed")) logged <<- attributes
    }
  )
  logged <- NULL
  shiny::testServer(rill_server(newsletter_server_config(), store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_highlights(session)
    page <- \() as.character(output$reader_header$html)
    testthat::expect_match(page(), "get your highlights")
    down <<- FALSE
    session$setInputs(retry_highlights = 1)
    testthat::expect_match(page(), "highlights_list")
  })
  testthat::expect_identical(
    logged,
    list("highlights.action" = "list", "error.type" = "simpleError")
  )
})
