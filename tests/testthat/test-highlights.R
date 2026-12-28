testthat::test_that("memory keeps highlights", {
  expect_highlight_store_contract(highlight_test_store())
})

testthat::test_that("PostgreSQL keeps highlights", {
  expect_highlight_store_contract(highlight_test_store("postgres"))
})

testthat::test_that("memory joins highlights that overlap", {
  expect_highlight_joining_contract(highlight_test_store())
})

testthat::test_that("PostgreSQL joins highlights that overlap", {
  expect_highlight_joining_contract(highlight_test_store("postgres"))
})

testthat::test_that("memory keeps the copy behind a highlight", {
  expect_highlight_pin_contract(highlight_test_store())
})

testthat::test_that("PostgreSQL keeps the copy behind a highlight", {
  expect_highlight_pin_contract(highlight_test_store("postgres"))
})

testthat::test_that("merging two feeds keeps their highlights", {
  for (backend in c("memory", "postgres")) {
    store <- highlight_test_store(backend)
    mark_test_passage(store, "captain waved")
    from <- store_get_entry(store, "reader-1", "story-1")$feed_id
    into <- setdiff(store_list_feeds(store, "reader-1")$feed_id, from)[[1L]]
    copy <- sample_rill_data()$entries[1L, , drop = FALSE]
    copy$entry_id <- "story-1-kept"
    copy$external_id <- "story-1"
    copy$feed_id <- into
    store_upsert_entries(store, copy)

    store_merge_feed(store, from, into)

    testthat::expect_identical(
      store_list_highlights(store, "reader-1")[[1L]]$entry_id,
      "story-1-kept"
    )
  }
})

testthat::test_that("the browser can ask to save the same highlight twice", {
  store <- highlight_test_store()
  first <- mark_test_passage(store, "Nobody minded", note = "One", id = "a")
  again <- mark_test_passage(store, "Nobody minded", note = "One", id = "a")

  testthat::expect_identical(again$highlight$note, "One")
  testthat::expect_null(again$undo)
  testthat::expect_length(store_list_highlights(store, "reader-1"), 1L)
})

testthat::test_that("a note changed before it's saved again replaces the first one", {
  store <- highlight_test_store()
  save <- function(..., passage = "Nobody minded", id = "a") {
    mark_test_passage(store, passage, id = id, ...)$highlight$note
  }
  save(note = "One")
  testthat::expect_identical(save(note = "Two", was = "One"), "Two")
  # Another device has added to it since.
  highlight_set_note(store, "reader-1", "a", "Mine.\n\nTwo")
  testthat::expect_identical(save(note = "2", was = list("Two")), "Mine.\n\n2")
  testthat::expect_identical(save(note = "Three"), "Mine.\n\n2\n\nThree")
  testthat::expect_identical(save(note = "", was = "2"), "Mine.\n\nThree")
  testthat::expect_identical(save(), "Mine.\n\nThree")
})

testthat::test_that("an open note goes to the highlight that took its own in", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", id = "first", note = "Kind.")
  mark_test_passage(
    store,
    "Nobody minded",
    id = "other",
    note = "Kind. Not so."
  )
  mark_test_passage(store, "minded, and the captain", id = "joined")

  mark_test_passage(
    store,
    "captain waved",
    id = "written",
    note = "Kinder.",
    was = list("Kinder", "Kind.")
  )

  highlight <- store_list_highlights(store, "reader-1")
  testthat::expect_length(highlight, 1L)
  testthat::expect_identical(
    highlight[[1L]]$note,
    "Kind. Not so.\n\nKinder."
  )
})

testthat::test_that("joined notes keep everything, however long that is", {
  store <- highlight_test_store()
  long <- strrep(c("a", "b"), 3000L)
  mark_test_passage(store, "Nobody minded", id = "a", note = long[[1L]])
  mark_test_passage(store, "captain waved", id = "b", note = long[[2L]])

  both <- mark_test_passage(store, "minded, and the captain", id = "c")

  testthat::expect_identical(
    both$highlight$note,
    paste(long, collapse = "\n\n")
  )
  # It can be changed without making it shorter first, but not made longer.
  shorter <- sub("a", "", both$highlight$note)
  highlight_set_note(store, "reader-1", "c", shorter)
  testthat::expect_error(
    highlight_set_note(store, "reader-1", "c", paste(shorter, "c")),
    class = "rill_highlight_note_too_long"
  )
  highlight_remove(store, "reader-1", "c")
  again <- mark_test_passage(
    store,
    "minded",
    id = "d",
    note = sub("b", "", shorter),
    was = shorter
  )
  testthat::expect_identical(again$highlight$note, sub("b", "", shorter))
})

testthat::test_that("a note keeps what another device wrote since", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", id = "a")
  change <- function(note, was) {
    changed <- highlight_set_note(store, "reader-1", "a", note, was = was)
    changed$highlight$note
  }

  testthat::expect_identical(change("One", list()), "One")
  testthat::expect_identical(change("Two", list()), "One\n\nTwo")
  testthat::expect_identical(change("1", "One"), "1\n\nTwo")
  testthat::expect_identical(change("Uno", "One"), "1\n\nTwo\n\nUno")
  testthat::expect_identical(change("", "One"), "1\n\nTwo\n\nUno")
  testthat::expect_identical(change("", c("One", "Uno")), "1\n\nTwo")
  testthat::expect_null(change("", "1\n\nTwo"))
})

testthat::test_that("deleting some of a note can be undone", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", id = "a", note = "One")
  highlight_set_note(store, "reader-1", "a", "Two", was = list())

  deleted <- highlight_set_note(store, "reader-1", "a", "", was = "One")
  testthat::expect_identical(deleted$highlight$note, "Two")
  highlight_undo(store, "reader-1", deleted$undo)

  testthat::expect_identical(
    highlight_get(store, "reader-1", "a")$note,
    "One\n\nTwo"
  )
})

testthat::test_that("saving again after another device joined it adds nothing", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", id = "a", note = "One")
  mark_test_passage(store, "minded, and the captain", id = "b", note = "Two")

  mark_test_passage(store, "captain waved", id = "a", note = "One")

  highlight <- store_list_highlights(store, "reader-1")
  testthat::expect_length(highlight, 1L)
  testthat::expect_identical(highlight[[1L]]$highlight_id, "b")
  testthat::expect_identical(highlight[[1L]]$note, "One\n\nTwo")
})

testthat::test_that("a change isn't undone when there's something newer", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", id = "a", note = "One")
  joined <- mark_test_passage(store, "minded, and the captain", id = "b")
  highlight_set_note(store, "reader-1", "b", "One, and more.")
  deleted <- highlight_set_note(store, "reader-1", "b", NULL)
  highlight_set_note(store, "reader-1", "b", "Something new.")
  removed <- highlight_remove(store, "reader-1", "b")
  highlight_undo(store, "reader-1", removed$undo)

  # This one is undone already.
  testthat::expect_identical(
    highlight_undo(store, "reader-1", removed$undo),
    list()
  )
  highlight_set_note(store, "reader-1", "b", "Newer.")
  before <- store_list_highlights(store, "reader-1")
  for (change in list(joined, deleted, removed)) {
    testthat::expect_error(
      highlight_undo(store, "reader-1", change$undo),
      class = "rill_highlight_changed"
    )
  }
  testthat::expect_identical(store_list_highlights(store, "reader-1"), before)
})

testthat::test_that("highlighting inside a highlight changes nothing", {
  store <- highlight_test_store()
  mark_test_passage(store, "Nobody minded", id = "a")

  testthat::expect_identical(
    mark_test_passage(store, "minded", id = "b")$highlight$highlight_id,
    "a"
  )
  testthat::expect_identical(highlight_test_passages(store), "Nobody minded")
  mark_test_passage(store, "minded", id = "c", note = "Really?")
  testthat::expect_identical(highlight_test_passages(store), "Nobody minded")
})

testthat::test_that("a highlight crosses markup, lists and odd spacing", {
  store <- highlight_test_store()
  mark_test_passage(
    store,
    "the captain\nwaved.\n\n  Bring a coat.Bring a\u00a0map.",
    id = "a"
  )

  testthat::expect_identical(
    highlight_test_passages(store),
    "the captain waved. Bring a coat. Bring a map."
  )
})

testthat::test_that("only passages of the story can be highlighted", {
  store <- highlight_test_store()
  refused <- function(...) {
    testthat::expect_error(
      mark_test_passage(store, ..., id = "a"),
      class = "rill_highlight_not_found"
    )
  }
  refused("The train was late")
  refused("ferry was late", occurrence = 3L)
  refused("ferry was late", occurrence = NA)
  refused("  ")
  testthat::expect_error(
    mark_test_passage(store, "captain", note = strrep("a", 5001L)),
    class = "rill_highlight_note_too_long"
  )
  testthat::expect_error(
    mark_test_passage(store, "captain", note = 1),
    class = "rill_highlight_invalid"
  )
  testthat::expect_length(store_list_highlights(store, "reader-1"), 0L)
})

testthat::test_that("highlights move to a newer copy that still has the passage", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", id = "moved")
  mark_test_passage(store, "ferry was late", occurrence = 2L, id = "second")
  mark_test_passage(store, "Bring a coat", id = "gone")
  newer <- save_highlight_test_copy(
    store,
    paste(
      "A new opening.",
      sub("- Bring a coat.\n", "", highlight_test_markdown(), fixed = TRUE)
    )
  )

  shown <- highlights_in_copy(store_list_highlights(store, "reader-1"), newer)

  ids <- \(highlights) vapply(highlights, `[[`, "", "highlight_id")
  testthat::expect_identical(ids(shown$here), c("moved", "second"))
  testthat::expect_identical(shown$here[[2L]]$occurrence, 2L)
  testthat::expect_identical(ids(shown$missing), "gone")

  # Three places now say it, so there's no telling which one was meant.
  newest <- save_highlight_test_copy(
    store,
    highlight_test_markdown("The ferry was late once more.")
  )
  shown <- highlights_in_copy(store_list_highlights(store, "reader-1"), newest)
  testthat::expect_identical(ids(shown$missing), "second")
})

testthat::test_that("a new highlight can join one from an older copy", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", id = "old", note = "Kind.")
  newer <- save_highlight_test_copy(
    store,
    paste("A new opening.", highlight_test_markdown())
  )

  mark_test_passage(store, "minded, and the captain", id = "new")

  highlight <- store_list_highlights(store, "reader-1")[[1L]]
  testthat::expect_identical(highlight$document_id, newer$document_id)
  testthat::expect_identical(highlight$passage, "minded, and the captain waved")
  testthat::expect_identical(highlight$note, "Kind.")
})

testthat::test_that("two devices can't change the same highlights at once", {
  store <- highlight_test_store("postgres")
  mark_test_passage(store, "captain waved", id = "first", note = "Kind.")
  # The second device gives up instead of waiting.
  connections <- lapply(1:2, \(index) pool::poolCheckout(store$pool))
  for (connection in connections) {
    DBI::dbExecute(connection, "SET lock_timeout = '200ms'")
    pool::poolReturn(connection)
  }
  list_highlights <- store_list_highlights
  second <- NULL
  testthat::local_mocked_bindings(
    store_list_highlights = function(...) {
      found <- list_highlights(...)
      if (is.null(second)) {
        second <<- "asking"
        second <<- tryCatch(
          highlight_set_note(store, "reader-1", "first", "Kinder."),
          error = conditionMessage
        )
      }
      found
    }
  )

  mark_test_passage(store, "minded, and the captain", id = "joined")

  testthat::expect_match(second, "lock timeout")
  testthat::expect_identical(
    highlight_get(store, "reader-1", "joined")$note,
    "Kind."
  )
})
