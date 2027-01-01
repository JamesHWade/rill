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
  greeting <- xml2::read_html(as.character(ask_rill_greeting()$content))
  testthat::expect_length(
    xml2::xml_find_all(greeting, "//li/button[@class = 'suggestion submit']"),
    4L
  )
})

testthat::test_that("the panel says where a question goes and what is sent", {
  config <- list(agent_model = "openai")
  html <- as.character(ask_rill_destination_ui(config))
  testthat::expect_match(html, "Goes to OpenAI", fixed = TRUE)
  testthat::expect_match(html, "the story\u2019s text, your highlights")
  testthat::expect_no_match(html, "Reader Memory")
  testthat::expect_match(html, "on the web")

  config$agent_web <- FALSE
  testthat::expect_no_match(
    as.character(ask_rill_destination_ui(config)),
    "web"
  )

  config$reader_memory_enabled <- TRUE
  testthat::expect_match(
    as.character(ask_rill_destination_ui(config)),
    "your accepted Reader Memory, and what it looks up"
  )
})

testthat::test_that("the menu keeps Delete off until there are questions", {
  menu <- htmltools::tagQuery(ask_rill_menu_ui())
  testthat::expect_identical(
    menu$find("#delete_questions")$selectedTags()[[1L]]$attribs$disabled,
    NA
  )
  testthat::expect_identical(
    menu$find("#ask_rill_menu")$selectedTags()[[1L]]$attribs[[
      "data-bs-auto-close"
    ]],
    "true"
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
