testthat::test_that("the questions sit where the Reader finishes the picks", {
  store <- local_orientation_backend_store("memory", "reader")
  verdict <- list(
    questions = shiny::tags$div(id = "questions"),
    told = shiny::tags$div(id = "told")
  )
  page <- function(state = "open", picks = 2L, ...) {
    orientation <- verdict_test_orientation(store, "reader", "revision", picks)
    orientation$picks <- lapply(orientation$picks, function(pick) {
      pick$state <- state
      pick
    })
    xml2::read_html(as.character(
      orientation_ui(orientation, list(), verdict = verdict, ...)
    ))
  }
  count <- \(page, path) length(xml2::xml_find_all(page, path))

  open <- page()
  testthat::expect_identical(
    count(
      open,
      "//div[contains(@class, 'stream-mouth')]/*[1][@id='questions']"
    ),
    1L
  )
  testthat::expect_identical(
    count(open, "//h1/following-sibling::*[1][@id='told']"),
    1L
  )
  for (rest in list(
    page("read", can_look_again = TRUE),
    page(picks = 0L, can_look_again = TRUE)
  )) {
    testthat::expect_identical(count(rest, "//*[@id='told']"), 1L)
    testthat::expect_identical(
      count(
        rest,
        "//*[@id='questions']/following-sibling::*[@id='look_again']"
      ),
      1L
    )
  }
  testthat::expect_no_match(as.character(open), "Rate this Orientation")
})

testthat::test_that("the questions fit how many picks there were", {
  effect <- orientation_verdict_effect(list(
    destination = list(kind = "provider", name = "OpenAI")
  ))
  panel <- function(picks) {
    cards <- lapply(seq_len(picks), function(index) {
      list(
        document_id = paste0("document-", index),
        source = list(title = if (index > 1L) paste("Story", index))
      )
    })
    xml2::read_html(as.character(
      orientation_verdict_ui("reader", "revision", cards, effect)
    ))
  }
  asked <- function(picks) {
    trimws(xml2::xml_text(xml2::xml_find_all(
      panel(picks),
      "//*[@class='verdict-question' or @data-question or @data-document-id]"
    )))
  }

  testthat::expect_identical(asked(0L), c("Is that right?", "Yes", "No"))
  testthat::expect_identical(
    asked(1L),
    c(
      c("Was this the right story?", "Yes", "No"),
      c("Did Rill's notes help?", "Yes", "Some", "No")
    )
  )
  testthat::expect_identical(
    asked(2L),
    c(
      c("Were these the right stories?", "Yes", "Some", "No"),
      c("Untitled", "Story 2"),
      c("Did Rill's notes help?", "Yes", "Some", "No")
    )
  )
  section <- xml2::xml_find_first(panel(2L), "//section")
  testthat::expect_identical(
    xml2::xml_attr(section, "data-before"),
    "OpenAI gets your answers the next time Rill picks."
  )
  testthat::expect_identical(
    xml2::xml_attr(xml2::xml_find_first(section, ".//textarea"), "maxlength"),
    "500"
  )
})

testthat::test_that("what the Reader wrote is only ever text", {
  store <- local_orientation_backend_store("memory", "reader")
  target <- orientation_test_verdict_target(store, "reader")
  words <- "\"><script>alert(1)</script>"
  orientation_verdict_save(store, "reader", target, words = words)
  record <- store_list_reader_feedback(store, "reader")[[1L]]
  effect <- list(before = "Before.", after = "After.")
  for (html in list(
    orientation_told_ui("reader", record, effect),
    orientation_verdict_ui("reader", "revision-1", list(), effect, record),
    orientation_verdict_dialog(record, effect)
  )) {
    page <- xml2::read_html(as.character(html))
    testthat::expect_length(
      xml2::xml_find_all(page, "//script[contains(., 'alert')]"),
      0L
    )
    saved <- xml2::xml_find_first(page, "//*[@data-verdict='revision-1']")
    testthat::expect_identical(
      jsonlite::fromJSON(xml2::xml_attr(saved, "data-saved"))$words,
      words
    )
    testthat::expect_identical(
      xml2::xml_attr(saved, "data-reader"),
      digest::digest("reader", algo = "xxhash64")
    )
  }
  # Nothing told yet still leaves a place for words about the last picks.
  testthat::expect_match(
    as.character(orientation_told_ui("reader", NULL, effect)),
    'data-verdict=""',
    fixed = TRUE
  )
})

testthat::test_that("My saved ratings opens the same questions", {
  store <- local_orientation_backend_store("memory", "reader")
  target <- orientation_test_verdict_target(store, "reader")
  orientation_verdict_save(store, "reader", target, stories = "some")
  dialog <- NULL
  shiny::testServer(
    function(input, output, session) {
      reader_feedback_server(
        store,
        "reader",
        shiny::reactiveVal(NULL),
        session,
        verdict_dialog = \(record, return_focus) {
          orientation_verdict_dialog(record, list(), return_focus)
        }
      )
    },
    {
      session$.__enclos_env__$sendModal <- function(type, message) {
        dialog <<- as.character(message$html)
      }
      session$setInputs(
        saved_feedback_id = target$target_id,
        edit_feedback = 1
      )
    }
  )
  testthat::expect_match(dialog, "What you said about this Orientation")
  testthat::expect_match(dialog, "A ferry route", fixed = TRUE)
  testthat::expect_no_match(dialog, "feedback_save", fixed = TRUE)
})
