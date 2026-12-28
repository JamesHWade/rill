# Gives each story a reading copy with a link to its own page on one site.
save_linking_documents <- function(store, entry_ids) {
  for (id in entry_ids) {
    store_save_document(
      store,
      new_rill_document(
        entry_id = id,
        source_url = "https://example.com/story",
        markdown = paste0(
          "A [first link](https://notes.example/",
          id,
          "), <https://notes.example/bare>, and ",
          "[another](https://aside.example/x \"Aside\")."
        ),
        acquisition_method = "sample",
        producer = "suggestion-fixture"
      )
    )
  }
}
