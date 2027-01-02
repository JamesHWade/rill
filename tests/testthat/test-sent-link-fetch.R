testthat::test_that("a link without text says why and whether to try again", {
  url <- "https://example.net/essay"
  outcome <- function(respond) {
    local_sent_link_pages(respond)
    result <- fetch_sent_link(url, list())
    paste(result$reason, if (result$again) "again" else "stop")
  }
  status <- \(code) outcome(\(url) sent_link_response(status = code))
  fails <- \(class = NULL) outcome(\(url) cli::cli_abort("No.", class = class))

  testthat::expect_identical(
    vapply(
      c(401L, 402L, 403L, 404L, 410L, 429L, 500L, 503L, 999L),
      status,
      character(1)
    ),
    c(
      "blocked stop",
      "blocked stop",
      "blocked stop",
      "missing stop",
      "missing stop",
      "busy again",
      "busy again",
      "busy again",
      "blocked stop"
    )
  )
  testthat::expect_identical(fails(), "unreachable again")
  testthat::expect_identical(fails("rill_url_invalid"), "private stop")
  testthat::expect_identical(fails("rill_redirect_limit"), "blocked stop")
  testthat::expect_identical(
    outcome(\(url) sent_link_response(type = "application/pdf")),
    "file stop"
  )
  testthat::expect_identical(
    outcome(\(url) sent_link_response(truncated = TRUE)),
    "too_long stop"
  )
})

testthat::test_that("a name that can't be looked up isn't a private address", {
  testthat::local_mocked_bindings(
    resolve_host = \(host) stop("Could not resolve host")
  )

  testthat::expect_identical(
    fetch_sent_link("https://example.net/essay", list()),
    sent_link_failure("unreachable", again = TRUE)
  )
})

testthat::test_that("a page that wants a sign-in isn't kept as the article", {
  page <- NULL
  local_sent_link_pages(\(url) page)
  read <- function(...) {
    page <<- sent_link_response(...)
    fetch_sent_link("https://example.net/essay", list())
  }

  for (title in c("Sign in to Example", "Log in", "Just a moment...")) {
    testthat::expect_identical(
      read(title = title),
      sent_link_failure("blocked")
    )
  }
  long <- read(
    title = "Sign in, drop out",
    text = strrep("Because it does. ", 80L)
  )
  testthat::expect_identical(long$copy$title, "Sign in, drop out")
})

testthat::test_that("a page without an article still gives its title", {
  page <- NULL
  local_sent_link_pages(\(url) page)
  read <- function(...) {
    page <<- sent_link_response(text = "Too short.", ...)
    fetch_sent_link("https://example.net/essay", list())
  }

  testthat::expect_identical(
    read(),
    sent_link_failure("no_article", title = "Why reading still matters")
  )
  # These say less than the address.
  for (title in c("", "Example", "example.net")) {
    testthat::expect_identical(
      read(title = title),
      sent_link_failure("no_article")
    )
  }
})

testthat::test_that("a page's own address counts, but not for another site", {
  url <- "https://www.example.net/essay?code=f4e8f43d"
  page <- NULL
  local_sent_link_pages(\(url) page)
  canonical <- function(href) {
    page <<- sent_link_response(
      url = url,
      head = paste0("<link rel='Canonical' href='", href, "'>")
    )
    fetch_sent_link(url, list())$copy$canonical_url
  }

  testthat::expect_identical(
    canonical("https://example.net/essay"),
    "https://example.net/essay"
  )
  testthat::expect_identical(
    canonical("/essay"),
    "https://www.example.net/essay"
  )
  testthat::expect_null(canonical("https://other.example/essay"))
  testthat::expect_null(canonical("https://example.net/"))
  testthat::expect_null(canonical("http://127.0.0.1/"))
  testthat::expect_null(canonical("not an address at all:"))
})

testthat::test_that("a worker reads a page with only its address and settings", {
  given <- NULL
  testthat::local_mocked_bindings(
    launch_sent_link_worker = function(url, settings, package_path) {
      given <<- list(url = url, settings = settings)
    }
  )
  start_sent_link_job(
    list(url = "https://example.net/essay", reader_id = "reader"),
    list(
      defuddle_backend = "local",
      database_url = "private",
      capture_token = "private"
    )
  )

  testthat::expect_identical(
    given,
    list(
      url = "https://example.net/essay",
      settings = list(defuddle_backend = "local")
    )
  )
})

testthat::test_that("a real worker answers for a link", {
  process <- launch_sent_link_worker(
    "http://127.0.0.1/",
    list(defuddle_backend = "local"),
    getNamespaceInfo(asNamespace("rill"), "path")
  )
  process$wait(60000)

  testthat::expect_identical(
    process$get_result(),
    sent_link_failure("private")
  )
})

testthat::test_that("a link becomes its story, or says why it can't", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    local_sent_link_pages(function(url) {
      if (grepl("gone", url)) {
        sent_link_response(status = 404L)
      } else {
        sent_link_response(url = url)
      }
    })
    links <- sent_link_fetcher(store, list())
    essay <- send_link(store, "reader", "https://example.net/essay")$entry_id
    gone <- send_link(store, "reader", "https://example.net/gone")$entry_id
    testthat::expect_identical(links$request("reader", essay), TRUE)
    testthat::expect_identical(links$request("reader", gone), TRUE)
    testthat::expect_identical(
      sent_link_state(store_get_sent_link(store, "reader", essay)),
      "fetching"
    )
    # Another page can't fetch the same link.
    testthat::expect_identical(links$request("reader", essay), FALSE)

    finish_sent_links(links)

    document <- store_get_document(store, "reader", essay)
    testthat::expect_match(document$markdown, "Because it does.", fixed = TRUE)
    testthat::expect_identical(document$acquisition_method, "link_capture")
    testthat::expect_null(store_get_sent_link(store, "reader", essay))
    left <- store_get_sent_link(store, "reader", gone)
    testthat::expect_identical(left$reason, "missing")
    testthat::expect_identical(sent_link_state(left), "stopped")
    testthat::expect_identical(
      shiny::isolate(links$changed("reader"))$entry_id,
      gone
    )
    testthat::expect_null(shiny::isolate(links$changed("other")))

    testthat::expect_identical(links$request("reader", gone), FALSE)
    testthat::expect_identical(
      links$request("reader", gone, retry = TRUE),
      TRUE
    )
  }
})

testthat::test_that("a link to a story the Reader has says where it went", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    known <- capture_document(
      store,
      capture_test_payload(),
      "reader"
    )$entry_id
    local_sent_link_pages(\(url) {
      sent_link_response(
        url = "https://example.com/notes/one?from=short",
        head = "<link rel='canonical' href='https://example.com/notes/one'>"
      )
    })
    links <- sent_link_fetcher(store, list())
    short <- send_link(store, "reader", "https://short.example/1")$entry_id
    links$request("reader", short)

    finish_sent_links(links)

    change <- shiny::isolate(links$changed("reader"))
    testthat::expect_identical(change$entry_id, short)
    testthat::expect_identical(change$now_at, known)
    testthat::expect_null(store_get_sent_link(store, "reader", short))
  }
})

testthat::test_that("a link that can't be saved is tried again later", {
  store <- sent_link_test_store("memory")
  local_sent_link_pages(\(url) sent_link_response(url = url))
  testthat::local_mocked_bindings(
    store_fill_sent_link = function(...) stop("The database is away.")
  )
  links <- sent_link_fetcher(store, list())
  essay <- send_link(store, "reader", "https://example.net/essay")$entry_id
  links$request("reader", essay)

  finish_sent_links(links)

  testthat::expect_length(store_due_sent_links(store), 0L)
  testthat::expect_length(
    store_due_sent_links(store, now = Sys.time() + sent_link_lease + 1),
    1L
  )
})

testthat::test_that("the hourly check reads links that are due", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    busy <- TRUE
    local_sent_link_pages(function(url) {
      sent_link_response(
        url = url,
        status = if (busy && grepl("busy", url)) 503L else 200L
      )
    })
    for (page in c("one", "two", "three", "busy")) {
      send_link(store, "reader", paste0("https://example.net/", page))
    }

    testthat::expect_identical(
      fetch_due_sent_links(store, list(), budget = 0),
      list(read = 0L, failed = 0L)
    )
    testthat::expect_identical(
      fetch_due_sent_links(store, list()),
      list(read = 3L, failed = 1L)
    )
    testthat::expect_identical(
      fetch_due_sent_links(store, list()),
      list(read = 0L, failed = 0L)
    )
    testthat::expect_length(
      store_due_sent_links(store, now = Sys.time() + 3600),
      1L
    )
  }
})
