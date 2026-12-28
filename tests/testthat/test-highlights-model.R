testthat::test_that("a question sees the highlights in the open copy", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", note = "Kind.")
  mark_test_passage(store, "Nobody minded")
  seen <- function(reader_id = "reader-1", ...) {
    document <- store_get_document(store, "reader-1", "story-1")
    vapply(
      question_highlights(store, reader_id, document, ...),
      `[[`,
      "",
      "passage"
    )
  }

  testthat::expect_identical(seen(), c("Nobody minded", "captain waved"))
  testthat::expect_length(seen("reader-2"), 0L)
  testthat::expect_length(seen(pinned = list(question = "Why?")), 0L)
  testthat::expect_identical(
    seen(pinned = list(highlight_ids = list("captain waved", "gone"))),
    "captain waved"
  )
  save_highlight_test_copy(store, "The captain waved. That was all.")
  testthat::expect_identical(seen(), "captain waved")
})

testthat::test_that("the longest highlight still goes with a question", {
  store <- highlight_test_store()
  passage <- strrep("\u6f22", 2000L)
  document <- save_highlight_test_copy(store, passage)
  mark_test_passage(store, passage, id = "long", note = strrep("\u5b57", 5000L))
  sent <- \() question_highlights(store, "reader-1", document)
  testthat::expect_length(sent(), 1L)

  # Joined ones are longer still. Their beginnings go.
  document <- save_highlight_test_copy(store, strrep(passage, 2L))
  mark_test_passage(store, strrep(passage, 2L), id = "longer", note = "More.")
  highlight_set_note(store, "reader-1", "longer", strrep("\u5b57", 5000L))
  mark_test_passage(store, passage, id = "again", note = passage)
  testthat::expect_length(sent(), 1L)
  testthat::expect_identical(nchar(sent()[[1L]]$passage), 2001L)
  testthat::expect_identical(nchar(sent()[[1L]]$sent_note), 5001L)
})

testthat::test_that("the newsletter sees what was marked since the last issue", {
  now <- as.POSIXct("2026-12-27 15:00:00", tz = "UTC")
  for (backend in c("memory", "postgres")) {
    store <- highlight_test_store(backend)
    title <- store_get_entry(store, "reader-1", "story-1")$title
    mark_test_passage(store, "captain waved", now = now - 9 * 86400)
    mark_test_passage(store, "Bring a coat", now = now - 9 * 86400)
    mark_test_passage(store, "Nobody minded", now = now)
    note <- strrep("Long. ", 200L)
    highlight_set_note(store, "reader-1", "Bring a coat", note, now)

    found <- newsletter_highlights(store, "reader-1", now - 7 * 86400)
    testthat::expect_identical(
      vapply(found, `[[`, "", "passage"),
      c("Nobody minded", "Bring a coat")
    )
    testthat::expect_identical(found[[1L]]$story, title)
    testthat::expect_identical(found[[2L]]$note, trimws(note))
    testthat::expect_identical(nchar(found[[2L]]$sent_note), 501L)
    testthat::expect_identical(
      newsletter_highlights(store, "reader-2", now - 7 * 86400),
      list()
    )
  }
})

testthat::test_that("the latest highlights go when there are too many", {
  marked <- lapply(1:4, function(index) {
    list(
      passage = strrep(letters[[index]], 100L),
      updated_at = .POSIXct(c(3, 1, 4, 2)[[index]])
    )
  })
  kept <- recent_highlights(marked, max_bytes = 250L)
  testthat::expect_identical(kept, marked[c(1L, 3L)])
})

testthat::test_that("Orientation never sees a highlight", {
  store <- highlight_test_store()
  mark_test_passage(store, "captain waved", note = "Mine alone.")
  sent <- NULL
  agent <- orientation_test_agent(run_async = function(prompt, ...) {
    sent <<- c(sent, prompt)
    promises::promise_resolve(orientation_test_agent_result())
  })
  testthat::local_mocked_bindings(
    store_list_highlights = \(...) stop("Orientation read the highlights.")
  )
  ended <- await_orientation(maintain_test_orientation(
    store,
    agent_factory = function(candidates, ...) {
      sent <<- as.character(canonical_json(candidates))
      agent
    }
  ))

  testthat::expect_match(sent[[1L]], "Nobody minded")
  testthat::expect_no_match(sent, "Mine alone")
  testthat::expect_no_match(ended$run$terminal_reason, "setup_error")
})
