testthat::test_that("JSON feeds become normalized entries", {
  json <- paste0(
    '{"version": "https:\\/\\/jsonfeed.org\\/version\\/1.1", "title": "Notes",',
    '"home_page_url": "https://notes.example/", "items": [',
    '{"id": 1700000000123, "url": "/one", "title": "Ben &amp; Jo",',
    '"content_html": "<p>First</p><p>Second</p>",',
    '"date_published": "2024-01-02T03:04:05+01:00",',
    '"authors": [{"name": "Ada"}],',
    '"attachments": [{"url": "https://cdn.example/1.mp3",',
    '"mime_type": "audio/mpeg"}]},',
    '{"id": "two", "external_url": "https://other.example/story",',
    '"content_text": "1 < 2", "author": {"name": "Grace"},',
    '"image": "https://notes.example/two.png"}]}'
  )

  parsed <- parse_feed_document(json, "https://notes.example/feed.json")

  testthat::expect_identical(parsed$feed$title, "Notes")
  testthat::expect_identical(parsed$feed$site_url, "https://notes.example/")
  entries <- parsed$entries
  testthat::expect_identical(entries$external_id, c("1700000000123", "two"))
  testthat::expect_identical(
    entries$url,
    c("https://notes.example/one", "https://other.example/story")
  )
  testthat::expect_identical(entries$title, c("Ben & Jo", "1 < 2"))
  testthat::expect_identical(entries$author, c("Ada", "Grace"))
  testthat::expect_identical(entries$summary, c("First Second", NA))
  testthat::expect_identical(entries$feed_content[[2L]], "<p>1 &lt; 2</p>")
  testthat::expect_identical(
    entries$published_at,
    c("2024-01-02 02:04:05 UTC", NA)
  )
  testthat::expect_identical(
    entries$preview_image_url,
    c(NA, "https://notes.example/two.png")
  )
  testthat::expect_match(
    entries$feed_content[[1L]],
    "<audio controls=\"controls\" src=\"https://cdn.example/1.mp3\">",
    fixed = TRUE
  )
})

testthat::test_that("an empty JSON feed is a feed", {
  json <- '{"version": "https://jsonfeed.org/version/1", "title": "Notes"}'

  parsed <- parse_feed_document(json, "https://notes.example/feed.json")

  testthat::expect_identical(parsed$entries, empty_entries())
})
