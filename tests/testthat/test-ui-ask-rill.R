testthat::test_that("the Reader sees how much of a long story Rill can use", {
  document <- sample_rill_data()$documents[[1]]
  testthat::expect_null(reader_agent_document_note_ui(document))

  document$markdown <- strrep("A long story. ", 12000L)
  testthat::expect_match(
    as.character(reader_agent_document_note_ui(document)),
    "Rill starts with its first 71%, and reads on",
    fixed = TRUE
  )
})

testthat::test_that("the greeting offers questions to start with", {
  greeting <- xml2::read_html(commonmark::markdown_html(
    as.character(ask_rill_greeting())
  ))
  testthat::expect_length(
    xml2::xml_find_all(greeting, "//li/span[@class = 'suggestion submit']"),
    4L
  )
})

testthat::test_that("the status says what Rill is looking up", {
  running <- list(status = "running")
  testthat::expect_match(
    as.character(reader_agent_status_ui(
      running,
      activity = "Searching your Library\u2026"
    )),
    "Searching your Library\u2026"
  )
  testthat::expect_match(
    as.character(reader_agent_status_ui(running)),
    "Answering\u2026"
  )
})

testthat::test_that("a copied answer has no citation markers", {
  button <- copy_answer_ui(list(response_text = "It says so. [^1] It does."))
  testthat::expect_identical(
    button$attribs[["data-answer"]],
    "It says so. It does."
  )
})

testthat::test_that("a copied partial answer keeps its warning", {
  button <- copy_answer_ui(list(
    terminal_reason = "max_tokens",
    response_text = "It starts in"
  ))
  testthat::expect_identical(
    button$attribs[["data-answer"]],
    "Partial answer\n\nIt starts in"
  )
})
