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
