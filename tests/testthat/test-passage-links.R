for (backend in c("memory", "postgres")) {
  testthat::test_that(
    paste(backend, "keeps citations separate from changing highlights"),
    {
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
  )
}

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
