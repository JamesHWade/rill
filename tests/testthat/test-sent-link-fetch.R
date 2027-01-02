testthat::test_that("a link without text says why and whether to try again", {
  url <- "https://example.net/essay"
  outcome <- function(respond) {
    local_sent_link_pages(respond)
    result <- fetch_sent_link(url)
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
    fetch_sent_link("https://example.net/essay"),
    sent_link_failure("unreachable", again = TRUE)
  )
})

testthat::test_that("a port that Rill doesn't open isn't a private address", {
  testthat::local_mocked_bindings(resolve_host = \(host) "93.184.215.14")

  testthat::expect_identical(
    fetch_sent_link("https://example.net:8443/essay"),
    sent_link_failure("port")
  )
  leads_to <- function(location) {
    testthat::local_mocked_bindings(
      link_preview_download = function(...) {
        list(status_code = 302L, headers = list(location = location))
      }
    )
    fetch_sent_link("https://example.net/essay")$reason
  }
  testthat::expect_identical(leads_to("https://example.net:8443/a"), "port")
  testthat::expect_identical(leads_to("http://127.0.0.1:8443/a"), "private")
  testthat::expect_match(
    sent_link_status(list(
      reason = "port",
      token = NA_character_,
      attempts = 1L,
      next_attempt_at = as.POSIXct(NA)
    ))$hint,
    "open it in Chrome"
  )
})

testthat::test_that("a page that wants a sign-in isn't kept as the article", {
  page <- NULL
  local_sent_link_pages(\(url) page)
  read <- function(...) {
    page <<- sent_link_response(...)
    fetch_sent_link("https://example.net/essay")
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
    fetch_sent_link("https://example.net/essay")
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
    fetch_sent_link(url)$copy$canonical_url
  }

  testthat::expect_identical(
    canonical("https://example.net/essay"),
    "https://example.net/essay"
  )
  testthat::expect_identical(
    canonical("/essay"),
    "https://www.example.net/essay"
  )
  testthat::expect_identical(
    canonical("https://example.net/essay#part-two"),
    "https://example.net/essay"
  )
  testthat::expect_null(
    canonical(paste0("https://example.net/", strrep("a", 4096L)))
  )
  testthat::expect_null(canonical("https://other.example/essay"))
  testthat::expect_null(canonical("https://example.net/"))
  testthat::expect_null(canonical("/?utm_source=x"))
  testthat::expect_null(canonical("http://127.0.0.1/"))
  testthat::expect_null(canonical("not an address at all:"))
})

testthat::test_that("a link's address isn't given to the hosted extractor", {
  withr::local_envvar(DEFUDDLE_BACKEND = "hosted")
  backend <- NULL
  testthat::local_mocked_bindings(
    link_preview_fetch_raw = function(url, mode) {
      sent_link_response(
        url = url,
        text = strrep("A page that only its address opens. ", 20L)
      )
    },
    fetch_defuddled_markdown_hosted = function(...) {
      backend <<- c(backend, "hosted")
      stop("Unreachable.")
    },
    run_bundled_defuddle = function(...) {
      backend <<- c(backend, "local")
      stop("There's no Node.js here.")
    }
  )
  result <- fetch_sent_link("https://example.net/share?key=private")

  testthat::expect_identical(backend, "local")
  testthat::expect_match(result$copy$markdown, "only its address opens")
})

testthat::test_that("a page can't make Rill open an address or a file", {
  planted <- withr::local_tempfile(
    lines = '{"headline": "Planted"}',
    fileext = ".json"
  )
  local_sent_link_pages(function(url) {
    sent_link_response(
      title = "",
      text = "Too short.",
      head = paste0(
        "<script type='application/ld+json'>",
        planted,
        "</script>"
      )
    )
  })
  testthat::expect_null(fetch_sent_link("https://example.net/essay")$title)
})

testthat::test_that("a real worker answers for a link", {
  process <- launch_sent_link_worker(
    "http://127.0.0.1/",
    getNamespaceInfo(asNamespace("rill"), "path")
  )
  process$wait(60000)

  testthat::expect_identical(
    process$get_result(),
    sent_link_failure("private")
  )
})

testthat::test_that("a check for a browser is a block, whatever its status", {
  page <- NULL
  local_sent_link_pages(\(url) page)
  read <- function(...) {
    page <<- sent_link_response(...)
    page$headers <<- list("cf-mitigated" = headed)
    fetch_sent_link("https://example.net/essay")
  }
  headed <- NULL
  for (status in c(403L, 429L, 503L)) {
    testthat::expect_identical(
      read(title = "Just a moment...", status = status),
      sent_link_failure("blocked")
    )
  }
  testthat::expect_identical(
    read(title = "Service unavailable", status = 503L),
    sent_link_failure("busy", again = TRUE)
  )
  headed <- "challenge"
  testthat::expect_identical(
    read(title = "example.net", status = 503L),
    sent_link_failure("blocked")
  )
})

testthat::test_that("a failure says where the link led", {
  led <- function(final_url, ...) {
    local_sent_link_pages(\(url) sent_link_response(url = final_url, ...))
    fetch_sent_link("https://sho.rt/a")$url
  }
  page <- "https://example.net/essay?id=7"

  testthat::expect_identical(led(page, status = 403L), page)
  testthat::expect_identical(led(page, type = "application/pdf"), page)
  testthat::expect_identical(led(page, text = "Too short."), page)
  testthat::expect_identical(
    led("https://example.net/error-bars-explained", status = 403L),
    "https://example.net/error-bars-explained"
  )
  testthat::expect_identical(
    led("https://example.net/?p=731", status = 403L),
    "https://example.net/?p=731"
  )
  # A link that led nowhere else, or to a page that other links end at too.
  for (shared in c(
    "https://sho.rt/a#top",
    "https://example.net/",
    "https://example.net/?utm_source=sho.rt",
    paste0("https://example.net/", strrep("a", 4096L)),
    "https://example.net/login?next=essay",
    "https://accounts.example.net/v3",
    "https://example.net/error.html"
  )) {
    testthat::expect_null(led(shared, status = 403L))
  }
  testthat::expect_null(led(page, status = 404L))
  testthat::expect_null(led(page, status = 503L))
  testthat::expect_null(led(page, status = 403L, title = "Log in"))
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
    links <- sent_link_fetcher(store)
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
    changes <- shiny::isolate(links$changed("reader"))
    testthat::expect_identical(
      vapply(changes, `[[`, "", "entry_id"),
      c(essay, gone, essay, essay, gone)
    )
    testthat::expect_length(
      shiny::isolate(links$changed("reader", since = changes[[4L]]$number)),
      1L
    )
    testthat::expect_length(shiny::isolate(links$changed("other")), 0L)

    testthat::expect_identical(links$request("reader", gone), FALSE)
    testthat::expect_identical(
      links$request("reader", gone, retry = TRUE),
      TRUE
    )
    links$close()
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
    links <- sent_link_fetcher(store)
    short <- send_link(store, "reader", "https://short.example/1")$entry_id
    links$request("reader", short)

    finish_sent_links(links)

    change <- utils::tail(shiny::isolate(links$changed("reader")), 1L)[[1L]]
    testthat::expect_identical(change$entry_id, short)
    testthat::expect_identical(change$now_at, known)
    testthat::expect_null(store_get_sent_link(store, "reader", short))
  }
})

testthat::test_that("a link Rill can't read still leads to a story it has", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    known <- capture_document(store, capture_test_payload(), "reader")$entry_id
    local_sent_link_pages(
      \(url) {
        sent_link_response(url = "https://example.com/notes/one", status = 403L)
      }
    )
    links <- sent_link_fetcher(store)
    short <- send_link(store, "reader", "https://short.example/1")$entry_id
    links$request("reader", short)
    finish_sent_links(links)

    change <- utils::tail(shiny::isolate(links$changed("reader")), 1L)[[1L]]
    testthat::expect_identical(change$now_at, known)
    testthat::expect_identical(stored_entry_count(store, short), 0L)
  }
})

testthat::test_that("a link deleted while it waits isn't fetched", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    fetched <- character()
    local_sent_link_pages(function(url) {
      fetched <<- c(fetched, url)
      sent_link_response(url = url)
    })
    links <- sent_link_fetcher(store)
    addresses <- paste0("https://example.net/", c("one", "two"))
    sent <- lapply(addresses, \(url) send_link(store, "reader", url)$entry_id)
    lapply(sent, \(entry_id) links$request("reader", entry_id))
    plan <- capture_deletion(store, "reader", sent[[1L]])
    store_delete_capture(store, "reader", plan)
    finish_sent_links(links)

    testthat::expect_identical(fetched, addresses[[2L]])
  }
})

testthat::test_that("a page too long to keep isn't tried again", {
  store <- sent_link_test_store("memory")
  local_sent_link_pages(\(url) sent_link_response(url = url))
  links <- sent_link_fetcher(store)
  essay <- send_link(store, "reader", "https://example.net/essay")$entry_id
  links$request("reader", essay)
  testthat::with_mocked_bindings(
    finish_sent_links(links),
    store_fill_sent_link = function(...) {
      cli::cli_abort("Too much.", class = "rill_capture_too_large")
    }
  )
  link <- store_get_sent_link(store, "reader", essay)
  testthat::expect_identical(link$reason, "too_long")
  testthat::expect_identical(sent_link_state(link), "stopped")
})

testthat::test_that("a link that waits long for its turn is still fetched", {
  store <- sent_link_test_store("memory")
  local_sent_link_pages(\(url) sent_link_response(url = url))
  links <- sent_link_fetcher(store)
  essay <- send_link(store, "reader", "https://example.net/essay")$entry_id
  links$request("reader", essay)
  key <- sent_link_key("reader", essay)
  store$memory$sent_links[[key]]$next_attempt_at <- "2027-01-01 00:00:00 UTC"
  finish_sent_links(links)
  testthat::expect_match(
    store_get_document(store, "reader", essay)$markdown,
    "Because it does."
  )
})

testthat::test_that("a worker that can't be asked ends as a failed try", {
  job <- list(
    process = list(is_alive = \() stop("The process is gone.")),
    started_at = Sys.time()
  )
  testthat::expect_identical(
    poll_sent_link_job(job),
    sent_link_failure("unreachable", again = TRUE)
  )
})

testthat::test_that("a request says when the database didn't answer", {
  store <- sent_link_test_store("memory")
  links <- sent_link_fetcher(store)
  essay <- send_link(store, "reader", "https://example.net/essay")$entry_id
  testthat::with_mocked_bindings(
    testthat::expect_identical(links$request("reader", essay), NA),
    store_claim_sent_link = function(...) stop("The database is away.")
  )
  testthat::expect_identical(links$idle(), TRUE)
})

testthat::test_that("a link that can't be saved is tried again later", {
  store <- sent_link_test_store("memory")
  local_sent_link_pages(\(url) sent_link_response(url = url))
  testthat::local_mocked_bindings(
    store_fill_sent_link = function(...) stop("The database is away.")
  )
  links <- sent_link_fetcher(store)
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
      fetch_due_sent_links(store, budget = 0),
      list(read = 0L, failed = 0L)
    )
    testthat::expect_identical(
      fetch_due_sent_links(store),
      list(read = 3L, failed = 1L)
    )
    testthat::expect_identical(
      fetch_due_sent_links(store),
      list(read = 0L, failed = 0L)
    )
    testthat::expect_length(
      store_due_sent_links(store, now = Sys.time() + 3600),
      1L
    )
  }
})
