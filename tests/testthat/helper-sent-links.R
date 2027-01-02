sent_link_test_store <- function(backend, env = parent.frame()) {
  store <- local_orientation_backend_store(backend, "reader", env = env)
  store_ensure_reader(store, "other")
  store
}

sent_link_page <- function(url, ...) {
  normalize_capture_payload(utils::modifyList(
    list(
      capture_id = paste0("page-", url),
      source_url = url,
      title = "Why reading still matters",
      markdown = "# Why reading still matters\n\nBecause it does.",
      captured_at = "2027-01-02T15:00:00Z",
      producer = "rill-test"
    ),
    list(...)
  ))
}

claim_test_link <- function(store, entry_id) {
  store_claim_sent_link(store, "reader", entry_id, now = Sys.time() + 1)
}

fill_sent_link <- function(store, entry_id, url, ...) {
  link <- claim_test_link(store, entry_id)
  store_fill_sent_link(store, link, sent_link_page(url, ...))
}

# A second connection that gives up soon when it has to wait its turn.
local_impatient_store <- function(store, env = parent.frame()) {
  connection <- pool::poolCheckout(store$pool)
  withr::defer(
    {
      DBI::dbExecute(connection, "RESET lock_timeout")
      pool::poolReturn(connection)
    },
    envir = env
  )
  DBI::dbExecute(connection, "SET lock_timeout = '100ms'")
  structure(list(mode = "postgres", pool = connection), class = "rill_store")
}

# A page as Rill downloads it, before it looks for the article.
sent_link_response <- function(
  title = "Why reading still matters",
  text = strrep("Because it does. ", 20L),
  url = "https://example.net/essay",
  status = 200L,
  type = "text/html; charset=utf-8",
  truncated = FALSE,
  head = ""
) {
  list(
    status_code = status,
    headers = list(),
    content_type = type,
    content = charToRaw(paste0(
      "<html><head><title>",
      title,
      "</title>",
      head,
      "</head><body><article><p>",
      text,
      "</p></article></body></html>"
    )),
    truncated = truncated,
    too_large = FALSE,
    url = url,
    fetched_at = "2027-01-02T15:00:00Z"
  )
}

# Downloads come from `respond`, and nothing leaves this process.
local_sent_link_pages <- function(respond, env = parent.frame()) {
  testthat::local_mocked_bindings(
    link_preview_fetch_raw = function(url, mode) respond(url),
    link_preview_defuddle_html = function(...) NULL,
    launch_sent_link_worker = function(url, settings, package_path) {
      list(
        is_alive = \() FALSE,
        wait = \(timeout) NULL,
        kill = \() NULL,
        get_result = \() fetch_sent_link(url, settings)
      )
    },
    .env = env
  )
}

# Runs a fetcher's work without waiting for its timer.
finish_sent_links <- function(links) {
  for (turn in seq_len(20L)) {
    links$poll()
    if (links$idle()) {
      return(invisible(links))
    }
  }
  stop("The links never finished.")
}
