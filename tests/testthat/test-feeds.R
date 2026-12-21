testthat::test_that("RSS items become normalized entries", {
  rss <- paste0(
    "<?xml version='1.0'?><rss version='2.0'><channel>",
    "<title>Example RSS</title><link>https://example.com</link>",
    "<item><guid>post-1</guid><title>First post</title>",
    "<link>https://example.com/first</link>",
    "<description><![CDATA[<p>Hello <strong>reader</strong>.</p>]]></description>",
    "<pubDate>Sun, 30 Aug 2026 12:00:00 GMT</pubDate></item>",
    "</channel></rss>"
  )

  result <- parse_feed_document(rss, "https://example.com/feed.xml")

  testthat::expect_equal(result$feed$title, "Example RSS")
  testthat::expect_equal(nrow(result$entries), 1L)
  testthat::expect_equal(result$entries$external_id, "post-1")
  testthat::expect_match(result$entries$summary, "Hello reader")
})

testthat::test_that("feed parsing repairs illegal text terminators", {
  rss <- paste0(
    "<rss version='2.0'><channel><title>Example RSS</title>",
    "<item><guid>post-1</guid><title>First post</title>",
    "<link>https://example.com/first</link>",
    "<description>ordinary ]]> text</description>",
    "</item></channel></rss>"
  )

  result <- parse_feed_document(rss, "https://example.com/feed.xml")

  testthat::expect_identical(
    result$entries$feed_content,
    "ordinary ]]> text"
  )
})

testthat::test_that("feed parsing preserves valid CDATA content", {
  rss <- paste0(
    "<rss version='2.0'><channel><title>Example RSS</title>",
    "<item><guid>post-1</guid><title>First post</title>",
    "<link>https://example.com/first</link>",
    "<description><![CDATA[<p>CDATA source</p>]]></description>",
    "</item></channel></rss>"
  )

  result <- parse_feed_document(rss, "https://example.com/feed.xml")

  testthat::expect_identical(
    result$entries$feed_content,
    "<p>CDATA source</p>"
  )
})

testthat::test_that("feed parsing repairs text beside valid CDATA", {
  rss <- paste0(
    "<rss version='2.0'><channel><title>Example RSS</title>",
    "<item><guid>post-1</guid><title>First post</title>",
    "<link>https://example.com/first</link>",
    "<description><![CDATA[<p>CDATA source</p>]]> ordinary ]]>",
    " text <![CDATA[<em>more</em>]]></description>",
    "</item></channel></rss>"
  )

  result <- parse_feed_document(rss, "https://example.com/feed.xml")

  testthat::expect_identical(
    result$entries$feed_content,
    "<p>CDATA source</p> ordinary ]]> text <em>more</em>"
  )
})

testthat::test_that("HTML directory pages are not treated as XML feeds", {
  response <- httr2::response(headers = list("content-type" = "text/xml"))

  testthat::expect_identical(
    looks_like_feed(
      response,
      "<!DOCTYPE HTML PUBLIC '-//W3C//DTD HTML 4.01//EN'><html><head>"
    ),
    FALSE
  )
})

testthat::test_that("Atom links and authors are recognized", {
  atom <- paste0(
    "<?xml version='1.0'?><feed xmlns='http://www.w3.org/2005/Atom'>",
    "<title>Example Atom</title><link rel='alternate' href='https://example.org'/>",
    "<entry><id>tag:example.org,2026:1</id><title>An atom entry</title>",
    "<link rel='alternate' href='/post'/><author><name>Ada</name></author>",
    "<updated>2026-08-30T12:00:00Z</updated><summary>Useful notes</summary>",
    "</entry></feed>"
  )

  result <- parse_feed_document(atom, "https://example.org/atom.xml")

  testthat::expect_equal(result$feed$title, "Example Atom")
  testthat::expect_equal(result$entries$url, "https://example.org/post")
  testthat::expect_equal(result$entries$author, "Ada")
})

testthat::test_that("preferred feed fields win regardless of element order", {
  rss <- paste0(
    "<rss version='2.0' xmlns:atom='http://www.w3.org/2005/Atom' ",
    "xmlns:content='http://purl.org/rss/1.0/modules/content/' ",
    "xmlns:media='http://search.yahoo.com/mrss/'><channel>",
    "<title>Example</title>",
    "<atom:link rel='self' href='https://example.com/feed/'/>",
    "<link>https://example.com</link>",
    "<item><title>Excerpt first</title><link>https://example.com/1</link>",
    "<description>Short excerpt</description>",
    "<content:encoded><![CDATA[<p>Full article</p>]]></content:encoded>",
    "</item>",
    "<item><title>Media first</title><link>https://example.com/2</link>",
    "<media:content url='https://example.com/2.jpg' medium='image'/>",
    "<description>Plain description</description></item>",
    "<item><title>Permalink only</title>",
    "<guid>https://example.com/3</guid><description>Text</description></item>",
    "</channel></rss>"
  )
  atom <- paste0(
    "<feed xmlns='http://www.w3.org/2005/Atom'><title>Example Atom</title>",
    "<entry><id>tag:example.org,2026:1</id><title>Entry</title>",
    "<link href='https://example.org/1'/>",
    "<author><name>Jane Doe</name><uri>https://jane.example</uri>",
    "<email>jane@example.org</email></author>",
    "<updated>2026-09-02T00:00:00Z</updated>",
    "<published>2026-09-01T12:00:00Z</published>",
    "<summary>Summary</summary><content type='html'>Full content</content>",
    "</entry></feed>"
  )

  rss_result <- parse_feed_document(rss, "https://example.com/feed/")
  atom_result <- parse_feed_document(atom, "https://example.org/atom.xml")

  testthat::expect_identical(rss_result$feed$site_url, "https://example.com")
  testthat::expect_identical(
    rss_result$entries$feed_content,
    c("<p>Full article</p>", "Plain description", "Text")
  )
  testthat::expect_identical(
    rss_result$entries$url[[3L]],
    "https://example.com/3"
  )
  testthat::expect_identical(atom_result$entries$author, "Jane Doe")
  testthat::expect_identical(atom_result$entries$feed_content, "Full content")
  testthat::expect_identical(
    atom_result$entries$published_at,
    "2026-09-01 12:00:00 UTC"
  )
})

testthat::test_that("feed dates keep RFC 822 offsets and explicit times", {
  dates <- c(
    "Mon, 06 Sep 2021 16:45:00 -0700",
    "Mon, 06 Sep 2021 16:45:00 +1000",
    "Monday, 6 Sep 2021 16:45 PDT",
    "06 Sep 2021 16:45:00 GMT",
    "2021-09-06T16:45:00-07:00",
    "Mon, 06 Sep 2021 00:00:00 GMT",
    "not a date"
  )

  testthat::expect_identical(
    vapply(dates, parse_feed_date, character(1), USE.NAMES = FALSE),
    c(
      "2021-09-06 23:45:00 UTC",
      "2021-09-06 06:45:00 UTC",
      "2021-09-06 23:45:00 UTC",
      "2021-09-06 16:45:00 UTC",
      "2021-09-06 23:45:00 UTC",
      "2021-09-06 00:00:00 UTC",
      NA_character_
    )
  )
})

testthat::test_that("RSS 1.0 preserves channel metadata and sibling items", {
  rdf <- paste0(
    '<r:RDF xmlns:r="http://www.w3.org/1999/02/22-rdf-syntax-ns#" ',
    'xmlns="http://purl.org/rss/1.0/" ',
    'xmlns:dc="http://purl.org/dc/elements/1.1/" ',
    'xmlns:content="http://purl.org/rss/1.0/modules/content/">',
    '<channel r:about="https://example.org/feed">',
    '<title>Research</title><link>https://example.org</link>',
    '</channel><item r:about="urn:article:one"><title>First</title>',
    '<link>/one</link><dc:creator>Ada</dc:creator>',
    '<dc:date>2026-09-06T12:00:00Z</dc:date>',
    '<content:encoded><![CDATA[<p>Source text.</p>]]></content:encoded>',
    '</item><item r:about="urn:article:two"><title>Second</title>',
    '<link>/two</link></item></r:RDF>'
  )

  result <- parse_feed_document(rdf, "https://example.org/feed")

  testthat::expect_identical(result$feed$title, "Research")
  testthat::expect_identical(result$feed$site_url, "https://example.org")
  testthat::expect_identical(result$entries$title, c("First", "Second"))
  testthat::expect_identical(
    result$entries$url,
    c("https://example.org/one", "https://example.org/two")
  )
  testthat::expect_identical(
    result$entries$external_id,
    c("urn:article:one", "urn:article:two")
  )
  testthat::expect_identical(result$entries$author, c("Ada", NA_character_))
  testthat::expect_identical(
    result$entries$published_at[[1L]],
    "2026-09-06 12:00:00 UTC"
  )
  testthat::expect_identical(
    result$entries$feed_content[[1L]],
    "<p>Source text.</p>"
  )
})

testthat::test_that("empty feeds refresh metadata without losing saved entries", {
  documents <- c(
    '<rss><channel><title>Empty RSS</title><link>/</link></channel></rss>',
    '<feed xmlns="http://www.w3.org/2005/Atom"><title>Empty Atom</title><link href="/"/></feed>',
    '<rdf:RDF xmlns:rdf="http://www.w3.org/1999/02/22-rdf-syntax-ns#"><channel><title>Empty RDF</title><link>/</link></channel></rdf:RDF>',
    '<rss><channel><title>No usable links</title><link>/</link><item><title>No link</title></item></channel></rss>'
  )
  titles <- c("Empty RSS", "Empty Atom", "Empty RDF", "No usable links")
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  feed <- as.list(store$memory$feeds[1L, , drop = FALSE])
  original_entries <- store$memory$entries

  for (index in seq_along(documents)) {
    parsed <- parse_feed_document(
      documents[[index]],
      "https://example.org/redirected-feed",
      headers = list(etag = "updated")
    )
    testthat::expect_identical(parsed$entries, empty_entries())
    refreshed <- store_save_fetched_feed(store, parsed, feed)
    saved <- store_list_feeds(store, "reader")
    saved <- saved[saved$feed_id == feed$feed_id, , drop = FALSE]

    testthat::expect_identical(refreshed$added, 0L)
    testthat::expect_identical(refreshed$feed_id, feed$feed_id)
    testthat::expect_identical(saved$title, titles[[index]])
    testthat::expect_identical(saved$site_url, "https://example.org/")
    testthat::expect_identical(saved$etag, "updated")
    testthat::expect_identical(store$memory$entries, original_entries)
  }
})

testthat::test_that("unrelated XML is not accepted as an empty feed", {
  testthat::expect_error(
    parse_feed_document(
      "<error><message>Unavailable</message></error>",
      "https://example.org/feed"
    ),
    class = "rill_feed_unsupported_document"
  )
  parsed <- parse_feed_document(
    "<rss><channel/></rss>",
    "https://example.org/feed"
  )
  testthat::expect_identical(parsed$feed$title, "https://example.org/feed")
})

testthat::test_that("feed bodies are parsed as text, never opened as paths or URLs", {
  path <- withr::local_tempfile(fileext = ".xml")
  writeLines(
    paste0(
      "<rss version='2.0'><channel><title>Local file</title>",
      "<link>https://example.com</link>",
      "<item><title>Secret</title><link>https://example.com/secret</link>",
      "<description><img src='https://example.com/secret.png'/></description>",
      "</item></channel></rss>"
    ),
    path
  )

  testthat::expect_error(
    parse_feed_document(path, "https://example.com/feed.xml")
  )
  testthat::expect_error(
    discover_feed_url("https://example.com/", path),
    "does not advertise"
  )
  testthat::expect_identical(
    entry_preview_image(path, "https://example.com/post")$url,
    NA_character_
  )
})

testthat::test_that("feeds decode the encoding declared in their XML prolog", {
  rss <- paste0(
    "<?xml version='1.0' encoding='ISO-8859-1'?>",
    "<rss version='2.0'><channel><title>Café</title>",
    "<item><title>Crème brûlée</title>",
    "<link>https://example.com/1</link></item></channel></rss>"
  )
  body <- iconv(rss, from = "UTF-8", to = "latin1", toRaw = TRUE)[[1L]]
  local_web(function(req) {
    httr2::response(
      200L,
      req$url,
      headers = list(`Content-Type` = "application/rss+xml"),
      body = body
    )
  })

  result <- fetch_feed("https://example.com/feed.xml")

  testthat::expect_identical(result$feed$title, "Café")
  testthat::expect_identical(result$entries$title, "Crème brûlée")
})

testthat::test_that("UTF-16 feeds decode in full", {
  rss <- paste0(
    "<?xml version='1.0' encoding='UTF-16'?>",
    "<rss version='2.0'><channel><title>Café</title>",
    "<item><title>Crème brûlée</title>",
    "<link>https://example.com/1</link></item></channel></rss>"
  )
  little_endian <- c(
    as.raw(c(0xFF, 0xFE)),
    iconv(rss, from = "UTF-8", to = "UTF-16LE", toRaw = TRUE)[[1L]]
  )
  big_endian <- c(
    as.raw(c(0xFE, 0xFF)),
    iconv(rss, from = "UTF-8", to = "UTF-16BE", toRaw = TRUE)[[1L]]
  )
  fetch <- function(body, content_type) {
    local_web(function(req) {
      httr2::response(
        200L,
        req$url,
        headers = list(`Content-Type` = content_type),
        body = body
      )
    })
    fetch_feed("https://example.com/feed.xml")
  }

  declared <- fetch(little_endian, "application/rss+xml; charset=UTF-16")
  sniffed <- fetch(big_endian, "application/rss+xml")

  testthat::expect_identical(declared$feed$title, "Café")
  testthat::expect_identical(declared$entries$title, "Crème brûlée")
  testthat::expect_identical(sniffed$feed$title, "Café")
  testthat::expect_identical(sniffed$entries$title, "Crème brûlée")
})

testthat::test_that("re-adding a Feed restores its saved folder", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  feed <- as.list(store$memory$feeds[1L, , drop = FALSE])
  store_move_feed(store, "reader", feed$feed_id, "Research")
  store_unsubscribe_feed(store, "reader", feed$feed_id)

  testthat::local_mocked_bindings(
    fetch_feed = function(url) {
      list(
        feed = feed,
        entries = empty_entries(),
        not_modified = FALSE
      )
    }
  )

  ingest_feed_url(store, "reader", feed$feed_url)

  restored <- store_list_feeds(store, "reader")
  restored <- restored[restored$feed_id == feed$feed_id, , drop = FALSE]
  testthat::expect_identical(restored$folder, "Research")
})

testthat::test_that("refresh counts new entries without counting updates again", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader"))
  xml <- paste0(
    '<rss version="2.0"><channel><title>Example</title>',
    '<link>https://example.com</link><item><guid>one</guid>',
    '<title>First</title><link>https://example.com/one</link>',
    '</item></channel></rss>'
  )
  parsed <- parse_feed_document(xml, "https://example.com/rss")
  parsed$not_modified <- FALSE
  testthat::local_mocked_bindings(fetch_feed = function(...) parsed)

  first <- ingest_feed_url(store, "reader", "https://example.com/rss")
  testthat::expect_identical(first$added, 1L)
  parsed$entries$title <- "Updated title"
  second <- store_save_fetched_feed(store, parsed, first$feed)
  testthat::expect_identical(second$added, 0L)
  entry <- store$memory$entries[
    store$memory$entries$feed_id == first$feed$feed_id,
    ,
    drop = FALSE
  ]
  testthat::expect_identical(entry$title, "Updated title")
})

testthat::test_that("slightly broken XML still yields its stories", {
  item <- function(title) {
    paste0(
      "<item><title>",
      title,
      "</title><link>https://example.com/1</link>",
      "<description><![CDATA[<p>R&D ]] > &nbsp;</p>]]></description></item>"
    )
  }
  feed <- function(title, before = "", after = "</channel></rss>") {
    paste0(
      before,
      "<?xml version='1.0'?><rss version='2.0'><channel>",
      "<title>Broken</title>",
      item(title),
      after
    )
  }
  documents <- list(
    `R & D` = feed("R & D"),
    `Search?a=1&b=2` = feed("Search?a=1&b=2"),
    `Café – more` = feed("Caf&eacute; &ndash; more"),
    `Control` = feed("Con\x0btrol"),
    `Leading` = feed("Leading", before = "\n \n"),
    `Trailing` = feed(
      "Trailing",
      after = "</channel></rss>\n<script>track()</script>"
    )
  )

  for (title in names(documents)) {
    parsed <- parse_feed_document(
      documents[[title]],
      "https://example.com/feed.xml"
    )
    testthat::expect_identical(parsed$feed$title, "Broken")
    testthat::expect_identical(parsed$entries$title[[1L]], title)
    testthat::expect_identical(
      parsed$entries$feed_content[[1L]],
      "<p>R&D ]] > &nbsp;</p>"
    )
  }
})

testthat::test_that("damaged bytes do not cost the reader a whole feed", {
  rss <- "<rss><channel><title>Caf\u00e9 %s</title><link>/</link></channel></rss>"
  accents <- strrep("\u00e9", 5L)
  damaged <- c(
    charToRaw("<rss><channel><title>Stray "),
    as.raw(0xE9),
    charToRaw(paste0(" ", accents, "</title></channel></rss>"))
  )
  mislabeled <- iconv(
    sprintf(rss, accents),
    from = "UTF-8",
    to = "latin1",
    toRaw = TRUE
  )[[1L]]

  testthat::expect_identical(
    parse_feed_document(
      decode_markup(damaged, "text/xml; charset=utf-8"),
      "https://example.com/feed"
    )$feed$title,
    paste("Stray \ufffd", accents)
  )
  testthat::expect_identical(
    parse_feed_document(
      decode_markup(mislabeled, "text/xml; charset=utf-8"),
      "https://example.com/feed"
    )$feed$title,
    paste("Caf\u00e9", accents)
  )
})

testthat::test_that("archive feeds keep only their newest entries", {
  dates <- format(
    as.Date("2020-01-01") + 0:509,
    "%a, %d %b %Y 10:00:00 GMT"
  )
  feed <- function(order) {
    parse_feed_document(
      paste0(
        "<rss><channel><title>Archive</title>",
        paste0(
          "<item><title>Post ",
          order,
          "</title><link>https://example.com/",
          order,
          "</link><pubDate>",
          dates[order],
          "</pubDate></item>",
          collapse = ""
        ),
        "</channel></rss>"
      ),
      "https://example.com/feed"
    )$entries$title
  }

  testthat::expect_setequal(feed(510:1), paste("Post", 11:510))
  testthat::expect_setequal(feed(1:510), paste("Post", 11:510))
})

testthat::test_that("feeds are fetched together without failing together", {
  headers <- list()
  local_web(function(req) {
    headers[[req$url]] <<- req$headers
    switch(
      req$url,
      "https://unchanged.example/feed" = httr2::response(304L, req$url),
      "https://broken.example/feed" = httr2::response(
        200L,
        req$url,
        headers = list(`Content-Type` = "text/xml"),
        body = charToRaw("not a feed")
      ),
      "https://missing.example/feed" = httr2::response(404L, req$url),
      httr2::response(
        200L,
        req$url,
        headers = list(`Content-Type` = "text/xml", ETag = "new"),
        body = charToRaw("<rss><channel><title>Works</title></channel></rss>")
      )
    )
  })

  fetched <- fetch_feeds(data.frame(
    feed_url = sprintf(
      "https://%s.example/feed",
      c("unchanged", "broken", "missing", "works")
    ),
    etag = c("abc", NA, NA, ""),
    last_modified = c("Tue, 01 Sep 2026 10:00:00 GMT", NA, NA, NA)
  ))

  testthat::expect_identical(fetched[[1L]]$not_modified, TRUE)
  testthat::expect_s3_class(fetched[[2L]], "error")
  testthat::expect_s3_class(fetched[[3L]], "httr2_http_404")
  testthat::expect_identical(fetched[[4L]]$feed$title, "Works")
  testthat::expect_identical(fetched[[4L]]$feed$etag, "new")
  conditional <- headers[["https://unchanged.example/feed"]]
  testthat::expect_identical(conditional$`If-None-Match`, "abc")
  testthat::expect_identical(
    conditional$`If-Modified-Since`,
    "Tue, 01 Sep 2026 10:00:00 GMT"
  )
  testthat::expect_null(
    headers[["https://works.example/feed"]]$`If-None-Match`
  )
})
