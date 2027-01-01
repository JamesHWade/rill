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

testthat::test_that("progress keeps what Rill has done", {
  now <- function(steps, activity = "", writing = FALSE, status = "running") {
    live <- list(
      run = list(status = status),
      steps = steps,
      activity = activity
    )
    rill_element_data(answer_progress(live, writing))[c("done", "now")]
  }
  looked <- c(
    "Searching your Library for \u201ctides\u201d\u2026",
    "Reading \u201cA & B\u201d\u2026"
  )
  testthat::expect_identical(
    now(character())$now,
    "Reading the story\u2026"
  )
  testthat::expect_identical(
    now(looked, looked[[2L]]),
    list(
      done = "Searched your Library for \u201ctides\u201d",
      now = "Reading \u201cA & B\u201d\u2026"
    )
  )
  testthat::expect_identical(
    now(looked, writing = TRUE),
    list(
      done = paste0(
        "Searched your Library for \u201ctides\u201d\n",
        "Read \u201cA & B\u201d"
      ),
      now = "Writing a draft. Passages unchecked."
    )
  )
  testthat::expect_identical(
    now(looked, looked[[2L]], status = "cancelling")$now,
    "Stopping\u2026"
  )
})

testthat::test_that("what follows a question names its run", {
  run <- list(run_id = "run-1", status = "running")
  live <- list(run = run, steps = character(), activity = "")
  for (element in c(answer_progress(live), answer_outcome(run))) {
    testthat::expect_identical(rill_element_data(element)$`run-id`, "run-1")
  }
})

testthat::test_that("everything Rill says it's doing has a way to say it's done", {
  doing <- function(name, ...) {
    research_activity(
      ellmer::ContentToolRequest("1", name, list(...)),
      list(title = \(number) "Tides")
    )
  }
  activities <- c(
    doing("search_library", query = "tides"),
    doing("search_library"),
    doing("search_highlights", query = "tides"),
    doing("search_highlights"),
    doing("read_story", number = 2L),
    doing("open_link", url = "https://example.com/a"),
    doing("reader_memory"),
    doing("cite_passages")
  )
  testthat::expect_length(activities, 8L)
  testthat::expect_match(activities, "^[A-Z][a-z]+ing .*\u2026$")
  testthat::expect_no_match(
    research_activity_done(activities),
    "^[A-Z][a-z]+ing |\u2026"
  )
})

testthat::test_that("a question without a whole answer says why", {
  outcome <- \(...) rill_element_data(answer_outcome(list(...)))
  testthat::expect_identical(
    outcome(status = "cancelled")[c("message", "retry")],
    list(message = "You stopped this answer.", retry = "Ask again")
  )
  testthat::expect_identical(outcome(status = "interrupted")$retry, "Retry")
  # Asking again would run out of room again.
  testthat::expect_null(
    outcome(
      status = "completed",
      terminal_reason = "max_tokens",
      response_text = "It starts in"
    )$retry
  )
})

testthat::test_that("an answer's copy has no markers and keeps its warning", {
  copied <- \(...) answer_copy_text(list(...))
  testthat::expect_identical(
    copied(response_text = "It says so. [^1] It does."),
    "It says so. It does."
  )
  testthat::expect_identical(
    copied(terminal_reason = "max_tokens", response_text = "It starts in"),
    "Partial answer\n\nIt starts in"
  )
})

testthat::test_that("an answer ends with its own actions", {
  run <- list(
    run_id = "run-1",
    status = "completed",
    terminal_reason = "complete",
    response_text = "It says \"so\".\n\nIt <does>."
  )
  parts <- strsplit(answer_with_actions(run), "\n\n<rill-answer", fixed = TRUE)
  testthat::expect_identical(parts[[1L]][[1L]], answer_message(run))
  data <- rill_element_data(paste0("<rill-answer", parts[[1L]][[2L]]))
  testthat::expect_identical(data$`run-id`, "run-1")
  testthat::expect_identical(data$text, answer_copy_text(run))
  # A blank line would end the element early.
  testthat::expect_no_match(parts[[1L]][[2L]], "\n")
})

testthat::test_that("only a Rill with a notes folder offers to save a note", {
  actions <- function(config) {
    page <- htmltools::tagQuery(ask_rill_templates_ui(config))
    buttons <- page$find("button")$selectedTags()
    unname(unlist(lapply(buttons, \(x) x$attribs[["data-answer-action"]])))
  }
  without <- c("copy", "ask_again", "rate_response")
  testthat::expect_identical(actions(list()), without)
  testthat::expect_identical(
    actions(list(notes_dir = tempdir())),
    c("save_as_note", without)
  )
})

testthat::test_that("a passage opens in one card that evidence.js can fill in", {
  card <- xml2::read_html(as.character(passage_card_ui()))
  parts <- xml2::xml_attr(
    xml2::xml_find_all(card, "//*[@data-card]"),
    "data-card"
  )
  script <- readLines(
    rill_package_file("app", "www", "evidence.js"),
    warn = FALSE
  )
  used <- unlist(regmatches(script, gregexpr('part\\("[a-z]+"\\)', script)))
  testthat::expect_setequal(
    setdiff(gsub('part\\("|"\\)', "", used), parts),
    character()
  )
  label <- xml2::xml_attr(
    xml2::xml_find_first(card, "//*[@role='dialog']"),
    "aria-labelledby"
  )
  testthat::expect_length(
    xml2::xml_find_all(card, sprintf("//*[@id='%s']", label)),
    1L
  )
  # Each action stays hidden until a passage can use it.
  testthat::expect_length(
    xml2::xml_find_all(card, "//footer/*[not(@hidden)]"),
    0L
  )
})
