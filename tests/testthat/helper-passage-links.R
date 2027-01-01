expect_passage_links_contract <- function(backend) {
  store <- highlight_test_store(backend)
  mark_test_passage(store, "ferry was late", occurrence = 2L, id = "late")
  link <- passage_link_create(store, "reader-1", "late")
  id <- link$passage_id
  testthat::expect_identical(link$occurrence, 2L)
  testthat::expect_identical(
    passage_link_create(store, "reader-1", "late"),
    link
  )
  testthat::expect_error(
    passage_link_read(store, "reader-2", id),
    class = "rill_highlight_not_found"
  )
  testthat::expect_error(
    passage_link_create(store, "reader-2", "late"),
    class = "rill_highlight_not_found"
  )
  mark_test_passage(store, "late again on Tuesday", id = "joined")
  testthat::expect_identical(
    length(store_list_highlights(store, "reader-1")),
    1L
  )
  highlight_remove(store, "reader-1", "joined")
  save_highlight_test_copy(store, "The revised story.")
  testthat::expect_identical(passage_link_read(store, "reader-1", id), link)
  testthat::expect_error(
    passage_link_read(store, "reader-1", list(id)),
    class = "rill_highlight_not_found"
  )
}

expect_quote_link_contract <- function(backend) {
  store <- highlight_test_store(backend)
  document <- store_get_document(store, "reader-1", "story-1")
  text <- evidence_text(document$markdown)
  second <- gregexpr("ferry was late", text, fixed = TRUE)[[1L]][[2L]]
  quote <- list(start = second, end = second + nchar("ferry was late") - 1L)

  id <- passage_link_quote(store, "reader-1", document$document_id, quote)

  link <- passage_link_read(store, "reader-1", id)
  testthat::expect_identical(link$passage, "ferry was late")
  testthat::expect_identical(link$occurrence, 2L)
  testthat::expect_identical(
    passage_link_read(
      store,
      "reader-1",
      passage_link_quote(
        store,
        "reader-1",
        document$document_id,
        list(quote = "Nobody minded")
      )
    )$passage,
    "Nobody minded"
  )
  # The same link as for a highlight there.
  mark_test_passage(store, "ferry was late", occurrence = 2L, id = "late")
  testthat::expect_identical(
    passage_link_create(store, "reader-1", "late")$passage_id,
    id
  )
  testthat::expect_error(
    passage_link_quote(store, "reader-2", "no-such-copy", quote),
    class = "rill_highlight_not_found"
  )
}
