testthat::test_that("memory lists the stories a Reader highlighted", {
  expect_highlighted_stories_contract(highlight_test_store())
})

testthat::test_that("PostgreSQL lists the stories a Reader highlighted", {
  expect_highlighted_stories_contract(highlight_test_store("postgres"))
})

testthat::test_that("a search takes words from the title, passage and note", {
  stories <- list(
    highlighted_test_story(
      title = "The ferry\u2019s logbook",
      passages = c("The captain waved.", "Bring a coat."),
      notes = c("Every morning", NA)
    ),
    highlighted_test_story(title = "Recipe cards", passages = "Until it waved.")
  )
  found <- function(query) {
    unlist(lapply(
      search_highlighted_stories(stories, query),
      \(story) vapply(story$highlights, `[[`, "", "passage")
    ))
  }

  testthat::expect_length(found(""), 3L)
  testthat::expect_length(found("  WAVED "), 2L)
  testthat::expect_identical(found("morning captain"), "The captain waved.")
  testthat::expect_identical(found("cards until"), "Until it waved.")
  testthat::expect_length(found("ferry's"), 2L)
  testthat::expect_null(found("Every coat"))
  testthat::expect_null(found(".*"))
})

testthat::test_that("the Markdown file has each story, passage and note", {
  stories <- list(
    highlighted_test_story(
      title = "A [draft] of 1984",
      author = "Nadia Ferrow",
      site = "The Long Kitchen",
      url = "https://example.com/a_(b)",
      passages = c("Flour until it *feels* right.", "2. Stir."),
      notes = c("One\nTwo\n\n- <b>Three</b>", NA)
    ),
    highlighted_test_story(
      title = "Mail",
      url = "mailto:x@example.com",
      passages = "Hi."
    )
  )
  testthat::expect_snapshot(cat(highlights_markdown(
    stories,
    "feels_ right",
    now = as.POSIXct("2026-12-27", tz = "UTC")
  )))
})

testthat::test_that("Markdown shows a passage or note as it was written", {
  for (text in c(
    "Plain words, with a snake_case_name and 3 * 4.",
    "*a* _b_ __c__ `d` ~~e~~ ==f== $g$ \\h",
    "[link](https://example.com) ![image](x.png) <b>tag</b> <!-- no -->",
    "&amp; &#35; AT&T & co",
    "# Not a heading",
    "> Not a quotation",
    "- Not a list\n+ nor this\n* nor this\n1. nor this\n2) nor this",
    "Not a heading\n===\nnor this\n---",
    "| not | a |\n| --- | --- |\n| table | here |",
    "```\nnot code\n```",
    "\"Quotes\" \u2026 \u201c\u4f60\u597d\u201d \U1F9A6 https://example.com/a_b_c",
    "Ends with a backslash\\",
    "    four spaces"
  )) {
    html <- commonmark::markdown_html(
      paste0(
        "> ",
        markdown_literal(gsub("\n", " ", text)),
        "\n\n",
        markdown_literal(text)
      ),
      extensions = TRUE
    )
    shown <- xml2::read_html(html)
    testthat::expect_identical(
      xml2::xml_name(xml2::xml_children(xml2::xml_find_first(shown, "//body"))),
      c("blockquote", "p"),
      info = text
    )
    plain <- \(text) gsub("[\\s\\p{Z}]+", " ", trimws(text), perl = TRUE)
    testthat::expect_identical(
      trimws(plain(xml2::xml_text(xml2::xml_find_first(shown, "//body/p")))),
      trimws(plain(text)),
      info = text
    )
    testthat::expect_length(
      xml2::xml_find_all(
        shown,
        "//em | //strong | //code | //del | //img | //b"
      ),
      0L
    )
  }
})

testthat::test_that("a passage opens in the copy that has it", {
  store <- highlight_test_store()
  older <- store_get_document(store, "reader-1", "story-1")
  mark_test_passage(store, "captain waved")
  opened <- \() highlight_selection(store, "reader-1", "captain waved")
  testthat::expect_identical(
    opened(),
    list(entry_id = "story-1", pinned = NULL, outside_library = FALSE)
  )

  save_highlight_test_copy(store, highlight_test_markdown("One more line."))
  testthat::expect_null(opened()$pinned)

  save_highlight_test_copy(store, "Something else entirely.")
  testthat::expect_identical(opened()$pinned, older$document_id)
  testthat::expect_identical(opened()$outside_library, FALSE)

  feed_id <- store_get_entry(store, "reader-1", "story-1")$feed_id
  store_unsubscribe_feed(store, "reader-1", feed_id)
  testthat::expect_identical(opened()$pinned, older$document_id)
  testthat::expect_identical(opened()$outside_library, TRUE)
  testthat::expect_error(
    highlight_selection(store, "reader-2", "captain waved"),
    class = "rill_highlight_not_found"
  )
})
