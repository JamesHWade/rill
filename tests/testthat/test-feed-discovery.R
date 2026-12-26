testthat::test_that("Add feed accepts the addresses people type", {
  testthat::expect_identical(
    feed_addresses(" example.com/blog "),
    c("https://example.com/blog", "http://example.com/blog")
  )
  testthat::expect_identical(
    feed_addresses("feed://example.com/rss"),
    c("https://example.com/rss", "http://example.com/rss")
  )
  testthat::expect_identical(
    feed_addresses("feed:https://example.com/rss"),
    "https://example.com/rss"
  )
  testthat::expect_identical(
    feed_addresses("https://example.com/@writer"),
    "https://example.com/@writer"
  )
  for (address in c("my favorite blog", "localhost", "ada@example.com")) {
    testthat::expect_error(feed_addresses(address), class = "rill_url_invalid")
  }
})

testthat::test_that("discovery prefers a site's stories over their comments", {
  link <- function(type, title, href) {
    sprintf(
      "<link rel='alternate' type='application/%s' title='%s' href='%s'>",
      type,
      title,
      href
    )
  }
  wordpress <- paste0(
    "<head><base href='https://cdn.example/blog/'>",
    link("rss+xml", "Blog &raquo; Comments Feed", "comments/feed/"),
    link("json", "JSON", "wp-json/wp/v2/pages/2"),
    link("rss+xml", "Blog &raquo; Feed", "feed/"),
    link("atom+xml", "Blog &raquo; Atom Feed", "feed/atom/"),
    link("feed+json", "Blog &raquo; JSON Feed", "feed/json/"),
    "</head>"
  )
  testthat::expect_identical(
    discover_feed_url("https://example.com/blog/", wordpress),
    "https://cdn.example/blog/feed/"
  )
  testthat::expect_identical(
    discover_feed_url(
      "https://example.com/story",
      link("rss+xml", "Comments on Story", "/story/feed")
    ),
    "https://example.com/story/feed"
  )
  testthat::expect_identical(
    discover_feed_url(
      "https://example.com/",
      "<link rel='alternate' type='application/feed+json' href='/feed.json'>"
    ),
    "https://example.com/feed.json"
  )

  several <- paste0(
    link("rss+xml", "News", "/news.xml"),
    link("rss+xml", "Podcast {weekly}", "/podcast.xml")
  )
  error <- testthat::expect_error(
    discover_feed_url("https://example.com/", several),
    class = "rill_feed_choice"
  )
  testthat::expect_identical(error$feeds$title, c("News", "Podcast {weekly}"))
  testthat::expect_match(
    conditionMessage(error),
    "Podcast {weekly}: https://example.com/podcast.xml",
    fixed = TRUE
  )

  untitled <- paste0(
    "<link rel='alternate' type='application/rss+xml' href='",
    c("/news/feed.rss", "/news/feed.atom", "/podcast.xml", "/2/rss", "/3/rss"),
    "'>",
    collapse = ""
  )
  error <- testthat::expect_error(
    discover_feed_url("https://example.com/", untitled),
    class = "rill_feed_choice"
  )
  testthat::expect_identical(
    error$feeds$url,
    paste0(
      "https://example.com",
      c("/news/feed.rss", "/podcast.xml", "/2/rss", "/3/rss")
    )
  )
  testthat::expect_no_match(conditionMessage(error), ": https", fixed = TRUE)
})

testthat::test_that("Add feed finds feeds that a site doesn't mention", {
  requested <- character()
  local_web(function(req) {
    requested <<- c(requested, req$url)
    html <- list(`content-type` = "text/html")
    page <- switch(
      httr2::url_parse(req$url)$path,
      "/" = charToRaw("<html><body>Welcome</body></html>"),
      "/index.xml" = charToRaw(paste0(
        "<rss><channel><title>Found</title></channel></rss>"
      )),
      "/feed" = charToRaw("<html><body>Not a feed</body></html>")
    )
    httr2::response(
      if (is.null(page)) 404L else 200L,
      req$url,
      headers = html,
      body = page %||% raw()
    )
  })

  answer <- fetch_public
  testthat::local_mocked_bindings(fetch_public = function(urls, ...) {
    results <- answer(urls, ...)
    results[startsWith(urls, "https://")] <- list(rlang::error_cnd(
      "httr2_failure",
      message = "No secure connection."
    ))
    results
  })

  found <- find_feed("example.com")

  testthat::expect_identical(found$feed$title, "Found")
  testthat::expect_identical(
    found$feed$feed_url,
    "http://example.com/index.xml"
  )
  testthat::expect_identical(
    requested[1:2],
    c("https://example.com/", "http://example.com/")
  )

  # A refresh only reads the address it was given.
  requested <- character()
  refreshed <- fetch_feeds(unread_feeds("http://example.com"))[[1L]]
  testthat::expect_s3_class(refreshed, "rill_feed_not_advertised")
  testthat::expect_length(requested, 1L)
})

testthat::test_that("Add feed says when it can't reach a site", {
  testthat::local_mocked_bindings(fetch_public = function(...) {
    list(rlang::error_cnd("httr2_failure", message = "Connection refused."))
  })

  testthat::expect_snapshot(find_feed("example.com"), error = TRUE)
})

testthat::test_that("discovery resolves Unicode links and bases before deduplication", {
  ascii <- "https://xn--bcher-kva.example/feed"
  testthat::expect_identical(
    discover_feed_url(
      "https://site.example/",
      paste0(
        "<base href='https://b\u00fccher.example/'>",
        "<link type='application/rss+xml' href='/feed' title='One'>",
        "<link type='application/rss+xml' href='//b\u00fccher.example/feed' title='Two'>"
      )
    ),
    ascii
  )
})

testthat::test_that("either host spelling retains the Reader's Subscription", {
  local_web(function(req) {
    httr2::response(
      200L,
      req$url,
      body = charToRaw(
        "<rss><channel><title>Books</title><item><guid>one</guid><title>New</title></item></channel></rss>"
      )
    )
  })
  unicode <- find_feed("b\u00fccher.example/rss")
  testthat::expect_identical(
    find_feed("b\u00fccher\u3002example/rss")$feed$feed_id,
    unicode$feed$feed_id
  )
  ascii <- find_feed("xn--bcher-kva.example/rss")
  testthat::expect_identical(
    unicode$feed$feed_url,
    "https://xn--bcher-kva.example/rss"
  )
  testthat::expect_identical(unicode$feed$feed_id, ascii$feed$feed_id)
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    first <- add_found_feed(store, "reader", unicode)
    store_rename_feed(store, "reader", first$feed_id, "My books")
    second <- add_found_feed(store, "reader", ascii)
    testthat::expect_identical(first$feed_id, second$feed_id)
    saved <- store_list_feeds(store, "reader")
    testthat::expect_identical(
      saved$title[saved$feed_id == first$feed_id],
      "My books"
    )
  }
})
