# Adds one story copied from the first demo story to a store.
add_library_story <- function(store, entry_id, ...) {
  entry <- sample_rill_data()$entries[1L, ]
  entry$entry_id <- entry$external_id <- entry_id
  entry$url <- paste0("https://example.org/", entry_id)
  entry$canonical_url <- entry$url
  entry$published_at <- entry$inserted_at <- queue_read_timestamp()
  changes <- list(...)
  entry[names(changes)] <- changes
  store_upsert_entries(store, entry)
  entry_id
}

library_state <- function(store, reader_id) {
  rows <- store_list_entries(store, reader_id, view = "all", limit = 1000L)
  rows <- rows[order(rows$entry_id), ]
  stats::setNames(is.na(rows$read_at), rows$entry_id)
}
