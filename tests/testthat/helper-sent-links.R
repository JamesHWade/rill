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
