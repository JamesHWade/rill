highlight_test_markdown <- function(...) {
  paste(
    "The ferry was late. Nobody minded, and the *captain* waved.",
    "",
    "- Bring a coat.",
    "- Bring a [map](https://example.com/map).",
    "",
    "The ferry was late again on Tuesday, \u201cas usual\u201d.",
    ...,
    sep = "\n"
  )
}

# One story in a followed Feed. Returns the store, with its first copy.
highlight_test_store <- function(backend = "memory", env = parent.frame()) {
  store <- local_orientation_backend_store(backend, "reader-1", env = env)
  add_newsletter_test_story(store, 1L)
  save_highlight_test_copy(store, highlight_test_markdown())
  store
}

# Save another copy of the story, as a refresh does, and return it.
save_highlight_test_copy <- function(store, markdown) {
  store_save_document(
    store,
    new_rill_document(
      entry_id = "story-1",
      source_url = "https://example.com/1",
      markdown = markdown,
      title = "Story 1",
      acquisition_method = "sample",
      producer = "highlight-fixture"
    )
  )
  store_get_document(store, "reader-1", "story-1")
}

mark_test_passage <- function(store, passage, ..., id = passage) {
  document <- store_get_document(store, "reader-1", "story-1")
  highlight_save(store, "reader-1", id, document$document_id, passage, ...)
}

highlight_test_passages <- function(store, reader_id = "reader-1") {
  vapply(store_list_highlights(store, reader_id), `[[`, "", "passage")
}

expect_highlight_store_contract <- function(store) {
  now <- as.POSIXct("2026-12-27 15:00:00", tz = "UTC")
  document <- store_get_document(store, "reader-1", "story-1")
  saved <- mark_test_passage(
    store,
    "ferry was late",
    occurrence = 2L,
    note = " Not \r\n<b>news</b>. ",
    id = "second",
    now = now
  )
  mark_test_passage(store, "captain waved", id = "first", now = now + 60)

  highlights <- store_list_highlights(store, "reader-1")
  testthat::expect_identical(
    vapply(highlights, `[[`, "", "highlight_id"),
    c("first", "second")
  )
  second <- highlights[[2L]]
  testthat::expect_identical(
    second[c("document_id", "entry_id", "passage", "note")],
    list(
      document_id = document$document_id,
      entry_id = "story-1",
      passage = "ferry was late",
      note = "Not \n<b>news</b>."
    )
  )
  testthat::expect_identical(
    c(second$occurrence, second$occurrences),
    c(2L, 2L)
  )
  testthat::expect_equal(second$created_at, now)
  testthat::expect_null(highlights[[1L]]$note)
  testthat::expect_null(saved$undo)

  testthat::expect_length(
    store_list_highlights(store, "reader-1", since = now + 30),
    1L
  )
  testthat::expect_length(
    store_list_highlights(store, "reader-1", entry_id = "another"),
    0L
  )
  testthat::expect_length(store_list_highlights(store, "reader-2"), 0L)
  testthat::expect_error(
    highlight_remove(store, "reader-2", "first"),
    class = "rill_highlight_not_found"
  )
  testthat::expect_error(
    highlight_save(
      store,
      "reader-2",
      "theirs",
      document$document_id,
      "captain waved"
    ),
    class = "rill_highlight_not_found"
  )

  changed <- highlight_set_note(store, "reader-1", "second", "", now + 90)
  testthat::expect_null(highlight_get(store, "reader-1", "second")$note)
  highlight_undo(store, "reader-1", changed$undo)
  testthat::expect_identical(
    highlight_get(store, "reader-1", "second")$note,
    second$note
  )
  removed <- highlight_remove(store, "reader-1", "second")
  testthat::expect_identical(highlight_test_passages(store), "captain waved")
  highlight_undo(store, "reader-1", removed$undo)
  testthat::expect_equal(highlight_get(store, "reader-1", "second"), second)
}

expect_highlight_joining_contract <- function(store) {
  now <- as.POSIXct("2026-12-27 15:00:00", tz = "UTC")
  mark_test_passage(store, "Nobody minded", note = "One", now = now)
  mark_test_passage(store, "captain waved", note = "Two", now = now + 1)
  before <- store_list_highlights(store, "reader-1")

  joined <- mark_test_passage(
    store,
    "minded, and the captain",
    note = "Three",
    now = now + 2
  )

  testthat::expect_identical(
    highlight_test_passages(store),
    "Nobody minded, and the captain waved"
  )
  testthat::expect_identical(joined$highlight$note, "One\n\nTwo\n\nThree")
  testthat::expect_equal(joined$highlight$created_at, now + 2)
  highlight_undo(store, "reader-1", joined$undo)
  testthat::expect_equal(store_list_highlights(store, "reader-1"), before)

  # One that's put back joins what has been marked there since.
  removed <- highlight_remove(store, "reader-1", "captain waved")
  mark_test_passage(store, "minded, and the captain", note = "Three")
  highlight_undo(store, "reader-1", removed$undo)
  highlight <- store_list_highlights(store, "reader-1")
  testthat::expect_length(highlight, 1L)
  testthat::expect_identical(
    highlight[[1L]]$passage,
    "Nobody minded, and the captain waved"
  )
  testthat::expect_identical(highlight[[1L]]$note, "One\n\nThree\n\nTwo")
}

expect_highlight_pin_contract <- function(store) {
  older <- store_get_document(store, "reader-1", "story-1")
  readable <- function(reader_id = "reader-1") {
    c(
      store_get_document_by_id(store, reader_id, older$document_id)$entry_id,
      store_get_entry_for_document_pin(
        store,
        reader_id,
        older$document_id
      )$entry_id
    )
  }
  mark_test_passage(store, "captain waved")
  save_highlight_test_copy(store, "Something else entirely.")
  feed_id <- store_get_entry(store, "reader-1", "story-1")$feed_id
  store_unsubscribe_feed(store, "reader-1", feed_id)

  testthat::expect_null(store_get_entry(store, "reader-1", "story-1"))
  testthat::expect_identical(readable(), c("story-1", "story-1"))
  testthat::expect_null(readable("reader-2"))
  removed <- highlight_remove(store, "reader-1", "captain waved")
  testthat::expect_null(readable())
  highlight_undo(store, "reader-1", removed$undo)
  testthat::expect_identical(readable(), c("story-1", "story-1"))
}

# The highlights of one open story, without the rest of the app.
highlights_test_app <- function(store) {
  function(input, output, session) {
    highlights_server(
      input,
      output,
      session,
      store,
      "reader-1",
      document = \() store_get_document(store, "reader-1", "story-1"),
      older = \() FALSE
    )
  }
}

# What the server has told the browser about its changes so far.
capture_highlight_answers <- function(session) {
  answers <- list()
  session$sendCustomMessage <- function(type, message) {
    testthat::expect_identical(type, "rill-highlight-result")
    answers[[length(answers) + 1L]] <<- message
  }
  \() answers
}
