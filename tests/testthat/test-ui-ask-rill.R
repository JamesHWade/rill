testthat::test_that("the Reader sees how much of a long story Rill can use", {
  document <- sample_rill_data()$documents[[1]]
  testthat::expect_null(reader_agent_document_note_ui(document))

  document$markdown <- strrep("A long story. ", 12000L)
  testthat::expect_match(
    as.character(reader_agent_document_note_ui(document)),
    "Rill answers from its first 71%.",
    fixed = TRUE
  )
})
