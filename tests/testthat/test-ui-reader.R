testthat::test_that("an episode identifies the player in the selected Feed copy", {
  rss <- paste0(
    "<rss><channel><title>Show</title><item><title>Episode</title>",
    "<link>https://show.example/1</link>",
    "<enclosure url='https://cdn.example/1.mp3' type='audio/mpeg'/>",
    "</item></channel></rss>"
  )
  entry <- as.list(
    parse_feed_document(rss, "https://show.example/feed")$entries
  )
  document <- document_fallback(entry)
  entry$feed_content <- "The publisher has since removed this recording."

  header <- as.character(reader_article_header_ui(
    entry,
    document,
    can_prepare = FALSE,
    preparation = "waiting"
  ))
  body <- as.character(reader_document_ui(
    document,
    entry$entry_id,
    "story_list"
  ))
  for (html in c(header, body)) {
    testthat::expect_match(html, "Feed copy")
    testthat::expect_match(html, "Audio player")
    testthat::expect_no_match(html, "excerpt|min read|Full article unavailable")
  }
  testthat::expect_match(body, "plays from the original source")
  testthat::expect_match(body, document$document_id, fixed = TRUE)
  testthat::expect_identical(document$acquisition_method, "feed_fallback")
  testthat::expect_identical(
    document_record_hash(document),
    document$record_hash
  )
})

testthat::test_that("the end of the queue starts hidden and names itself", {
  page <- xml2::read_html(as.character(queue_end_ui()))
  end <- xml2::xml_find_first(page, ".//section[@id = 'queue-end']")
  testthat::expect_true(xml2::xml_has_attr(end, "hidden"))
  testthat::expect_identical(
    xml2::xml_attr(end, "aria-labelledby"),
    xml2::xml_attr(xml2::xml_find_first(end, ".//h1"), "id")
  )
  testthat::expect_identical(
    xml2::xml_attr(xml2::xml_find_all(end, ".//button"), "onclick"),
    c("rillOpenNextUnread()", "rillLeaveQueueEnd()", "rillOpenQueue()")
  )
})
