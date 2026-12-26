testthat::test_that("local network feed URLs are rejected", {
  testthat::expect_snapshot(
    validate_public_http_url("http://127.0.0.1/feed"),
    error = TRUE
  )
  testthat::expect_snapshot(
    validate_public_http_url("http://192.168.1.2/rss"),
    error = TRUE
  )
  testthat::expect_equal(
    validate_public_http_url("https://example.com/feed"),
    "https://example.com/feed"
  )
})

testthat::test_that("loopback names, private ranges, and IPv6 literals are rejected", {
  for (url in c(
    "http://anything.localhost:3000/feed",
    "http://localhost./feed",
    "http://100.64.1.1/feed",
    "http://2130706433/feed",
    "http://[::1]:8080/feed",
    "http://[fd00::1]/feed"
  )) {
    testthat::expect_error(
      validate_public_http_url(url),
      class = "rill_url_invalid"
    )
  }
  testthat::expect_identical(
    validate_public_http_url("https://123.example.com/rss"),
    "https://123.example.com/rss"
  )
})

testthat::test_that("feed URLs require an HTTP scheme", {
  testthat::expect_snapshot(
    validate_public_http_url("example.com/feed"),
    error = TRUE
  )
})

testthat::test_that("redirects are checked before each request", {
  requested <- character()
  local_web(function(req) {
    requested <<- c(requested, req$url)
    switch(
      req$url,
      "https://example.com/feed" = redirect(req, "/moved.xml", 302L),
      "https://example.com/moved.xml" = redirect(
        req,
        "http://127.0.0.1/internal"
      ),
      httr2::response(200L, req$url, body = charToRaw("<rss/>"))
    )
  })

  refused <- fetch_public("https://example.com/feed")[[1L]]
  testthat::expect_s3_class(refused, "rill_url_invalid")
  testthat::expect_identical(
    requested,
    c("https://example.com/feed", "https://example.com/moved.xml")
  )

  requested <- character()
  fetched <- fetch_public("https://example.com/other")[[1L]]
  testthat::expect_identical(httr2::resp_url(fetched$response), requested)
})

testthat::test_that("names that lead to a private network are never connected to", {
  requested <- character()
  local_web(
    function(req) {
      requested <<- c(requested, req$url)
      httr2::response(200L, req$url, body = charToRaw("<rss/>"))
    },
    addresses = function(host) {
      if (identical(host, "rebound.example")) {
        c("93.184.216.34", "10.0.0.5")
      } else {
        "93.184.216.34"
      }
    }
  )

  fetched <- fetch_public(c(
    "https://rebound.example/feed",
    "https://public.example/feed"
  ))

  testthat::expect_s3_class(fetched[[1L]], "rill_url_invalid")
  testthat::expect_identical(requested, "https://public.example/feed")
})

testthat::test_that("connections are pinned to the address that was checked", {
  local_web(function(req) {
    httr2::response(200L, req$url, body = charToRaw(req$options$resolve))
  })

  fetched <- fetch_public(c(
    "https://example.com/feed",
    "http://example.org:8080/feed"
  ))

  testthat::expect_identical(
    vapply(
      fetched,
      \(result) httr2::resp_body_string(result$response),
      character(1)
    ),
    c("example.com:443:93.184.216.34", "example.org:8080:93.184.216.34")
  )
})

testthat::test_that("only moves the site calls permanent change an address", {
  local_web(function(req) {
    switch(
      req$url,
      "https://old.example/feed" = redirect(req, "https://new.example/feed"),
      "https://new.example/feed" = redirect(req, "https://cdn.example/1", 302L),
      # A later permanent hop belongs to the temporary address.
      "https://cdn.example/1" = redirect(req, "https://cdn.example/2"),
      httr2::response(200L, req$url, body = charToRaw("<rss/>"))
    )
  })

  fetched <- fetch_public("https://old.example/feed")[[1L]]

  testthat::expect_identical(fetched$url, "https://new.example/feed")
  testthat::expect_identical(fetched$moved_from, "https://old.example/feed")
  testthat::expect_identical(
    httr2::resp_url(fetched$response),
    "https://cdn.example/2"
  )
})

testthat::test_that("endless redirects and oversized responses are refused", {
  local_web(function(req) {
    if (identical(req$url, "https://example.com/big")) {
      return(httr2::response(200L, req$url, body = raw(11)))
    }
    redirect(req, "https://example.com/loop")
  })

  fetched <- fetch_public(
    c("https://example.com/loop", "https://example.com/big"),
    max_bytes = 10
  )

  testthat::expect_s3_class(fetched[[1L]], "rill_redirect_limit")
  testthat::expect_s3_class(fetched[[2L]], "rill_response_too_large")
})

testthat::test_that("a site that keeps asking for a retry is asked only twice", {
  requested <- character()
  pauses <- numeric()
  testthat::local_mocked_bindings(
    retry_pause = \(seconds) pauses <<- c(pauses, seconds)
  )
  local_web(function(req) {
    requested <<- c(requested, req$url)
    asked <- sum(requested == req$url)
    # Answering in the end keeps a missing limit from hanging the test.
    busy <- switch(
      req$url,
      "https://busy.example/feed" = asked < 10L,
      "https://brief.example/feed" = asked < 2L,
      FALSE
    )
    if (busy) {
      return(httr2::response(
        503L,
        req$url,
        headers = list(`Retry-After` = "0")
      ))
    }
    httr2::response(200L, req$url, body = charToRaw("<rss/>"))
  })

  fetched <- fetch_public(c(
    "https://busy.example/feed",
    "https://brief.example/feed",
    "https://example.com/feed"
  ))
  testthat::expect_s3_class(fetched[[1L]], "httr2_http_503")
  testthat::expect_identical(httr2::resp_status(fetched[[2L]]$response), 200L)
  testthat::expect_identical(httr2::resp_status(fetched[[3L]]$response), 200L)
  testthat::expect_identical(
    c(table(requested)),
    c(
      "https://brief.example/feed" = 2L,
      "https://busy.example/feed" = 2L,
      "https://example.com/feed" = 1L
    )
  )
  testthat::expect_identical(pauses, 1)
})

testthat::test_that("retries only honour short Retry-After waits", {
  short <- httr2::response(503L, headers = list(`Retry-After` = "5"))
  long <- httr2::response(503L, headers = list(`Retry-After` = "86400"))
  missing <- httr2::response(429L)
  testthat::expect_identical(short_retry_is_allowed(short), TRUE)
  testthat::expect_identical(short_retry_is_allowed(long), FALSE)
  testthat::expect_identical(short_retry_is_allowed(missing), TRUE)
  testthat::expect_identical(
    short_retry_is_allowed(httr2::response(404L)),
    FALSE
  )
})

testthat::test_that("internationalized hosts use the same spelling at every hop", {
  target <- "https://xn--bcher-kva.example:8080/a%2Fb?x=%26&x=2"
  unicode <- "https://B\u00dcCHER.example:8080/a%2Fb?x=%26&x=2"
  local_web(
    function(req) {
      if (identical(req$url, "https://site.example/feed")) {
        return(redirect(req, unicode))
      }
      testthat::expect_identical(req$url, target)
      testthat::expect_identical(
        req$options$resolve,
        "xn--bcher-kva.example:8080:93.184.216.34"
      )
      testthat::expect_identical(req$options$proxy, "")
      httr2::response(200L, req$url, body = charToRaw("feed"))
    },
    addresses = function(host) {
      testthat::expect_contains(
        c("site.example", "xn--bcher-kva.example"),
        host
      )
      "93.184.216.34"
    }
  )
  results <- fetch_public(c(unicode, target, "https://site.example/feed"))
  testthat::expect_identical(vapply(results, `[[`, "", "url"), rep(target, 3L))
  testthat::expect_identical(
    results[[3L]]$moved_from,
    "https://site.example/feed"
  )
})

testthat::test_that("a refused request cannot shift other Feed identities", {
  local_web(
    \(req) httr2::response(200L, req$url, body = charToRaw(req$url)),
    addresses = \(host) {
      if (host == "private.example") "10.0.0.1" else "93.184.216.34"
    }
  )
  refused <- "https://private.example/feed"
  unicode <- "https://b\u00fccher.example/feed"
  ascii <- "https://xn--bcher-kva.example/feed"
  other <- "https://site.example/feed"
  for (before in list(refused, c(refused, other))) {
    results <- fetch_public(c(before, unicode, ascii))
    testthat::expect_s3_class(results[[1L]], "rill_url_invalid")
    testthat::expect_identical(
      vapply(results[-1L], `[[`, "", "url"),
      c(before[-1L], ascii, ascii)
    )
  }
})

testthat::test_that("IDNA conversion precedes local address and DNS checks", {
  local_web(\(req) stop("No connection should be made"), addresses = \(host) {
    c("93.184.216.34", "10.0.0.1")
  })
  for (address in c(
    "https://\uff11\uff12\uff17.0.0.1/feed",
    "https://abc.\uff4c\uff4f\uff43\uff41\uff4c/feed",
    "https://b\u00fccher.localhost/feed",
    "https://xn--a.example/feed",
    "https://a\u200db.example/feed",
    "https://b\u00fccher..example/feed",
    paste0("https://", strrep("\u00fc", 70), ".example/")
  )) {
    testthat::expect_error(
      validate_public_http_url(address),
      class = "rill_url_invalid"
    )
  }
  testthat::expect_error(
    public_destination("https://b\u00fccher.example/feed"),
    class = "rill_url_invalid"
  )
})
