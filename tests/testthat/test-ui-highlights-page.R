testthat::test_that("the page lists passages and notes as text", {
  stories <- list(highlighted_test_story(
    title = "A <i>title</i>",
    author = "Nadia Ferrow",
    site = "The Long Kitchen",
    passages = c("The <b>captain</b>.", "Bring a coat."),
    notes = c("<script>alert(1)</script>", NA)
  ))
  html <- as.character(highlights_list_ui(
    stories,
    now = as.POSIXct("2026-12-27", tz = "UTC")
  ))
  testthat::expect_no_match(html, "<b>|<i>|<script>")
  page <- xml2::read_html(html)
  text <- \(xpath) trimws(xml2::xml_text(xml2::xml_find_all(page, xpath)))
  testthat::expect_identical(text("//h2"), "A <i>title</i>")
  testthat::expect_identical(
    text("//*[@class='highlighted-story-source']"),
    "The Long Kitchen \u00b7 Nadia Ferrow"
  )
  testthat::expect_identical(
    text("//*[@class='highlight-row-passage']"),
    c("The <b>captain</b>.", "Bring a coat.")
  )
  testthat::expect_identical(
    text("//*[@class='highlight-row-note' and not(@hidden)]"),
    "<script>alert(1)</script>"
  )
  testthat::expect_identical(
    text("//*[@data-row-action='note']"),
    c("Edit note", "Add a note")
  )
  testthat::expect_identical(text("//time"), c("Thursday", "Thursday"))
})

testthat::test_that("the page says how many passages there are", {
  one <- highlighted_test_story()
  two <- highlighted_test_story(passages = c("One.", "Two."))
  testthat::expect_identical(
    highlights_count_text(list(one), list(one)),
    "1 passage from 1 story"
  )
  testthat::expect_identical(
    highlights_count_text(list(one, two), list(one, two)),
    "3 passages from 2 stories"
  )
  testthat::expect_identical(
    highlights_count_text(list(one), list(one, two), "captain"),
    "1 of 3 passages"
  )
})

testthat::test_that("the page has something to say without a list", {
  testthat::expect_match(
    as.character(highlights_page_ui("none", "reader-1")),
    "Nothing highlighted yet"
  )
  problem <- as.character(highlights_page_ui("problem", "reader-1"))
  testthat::expect_match(problem, "retry_highlights")
  testthat::expect_no_match(problem, "Nothing highlighted yet")
  testthat::expect_match(
    as.character(highlights_page_ui("some", "reader-1", "a \"search\"")),
    'value="a &quot;search&quot;"',
    fixed = TRUE
  )
})

testthat::test_that("the page has one place for unsaved notes, whatever it shows", {
  for (kind in c("some", "none", "problem")) {
    html <- as.character(highlights_page_ui(kind, "reader-1"))
    testthat::expect_no_match(html, "reader-1")
    boxes <- xml2::xml_find_all(
      xml2::read_html(html),
      "//section[@class='unsaved-notes' and @data-reader and @hidden]"
    )
    testthat::expect_length(boxes, 1L)
  }
})

testthat::test_that("highlights are dated in the Reader's timezone", {
  now <- as.POSIXct("2026-12-27 03:00", tz = "UTC")
  day <- \(time) {
    highlight_day(as.POSIXct(time, tz = "UTC"), "America/New_York", now)
  }
  testthat::expect_identical(day("2026-12-26 12:00"), "Today")
  testthat::expect_identical(day("2026-12-26 04:00"), "Yesterday")
  testthat::expect_identical(day("2026-12-24 12:00"), "Thursday")
  testthat::expect_identical(day("2026-12-19 12:00"), "December 19")
  testthat::expect_identical(day("2025-12-26 12:00"), "December 26, 2025")
  now <- as.POSIXct("2027-01-01 12:00", tz = "UTC")
  testthat::expect_identical(day("2026-12-19 12:00"), "December 19, 2026")
})

testthat::test_that("the page says when highlights leave Rill", {
  store <- highlight_test_store()
  config <- newsletter_server_config()
  said <- function() {
    highlight_uses_text(
      question_destination_state(store, "reader-1", config),
      newsletter_destination_state(store, "reader-1", config)
    )
  }
  testthat::expect_null(said())
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  testthat::expect_identical(
    said(),
    "They go to OpenAI each week for your newsletter."
  )
  set_questions_enabled(store, "reader-1", TRUE, config)
  testthat::expect_identical(
    said(),
    paste(
      "They go to OpenAI when you ask about their story and each week for your",
      "newsletter."
    )
  )
})
