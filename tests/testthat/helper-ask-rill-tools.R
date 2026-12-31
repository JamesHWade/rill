# A Library with one story open and a few others, and what Ask Rill can look up
# for a question about it.
local_research <- function(
  backend = "memory",
  config = list(agent_web = TRUE),
  env = parent.frame()
) {
  store <- local_orientation_backend_store(backend, "reader-1", env = env)
  stories <- c(
    "The ferry takes 24 minutes. See [the plan](https://example.com/plan).",
    "High tide is at noon. The ferry waits for high tide in winter.",
    "Sourdough likes a warm kitchen."
  )
  for (index in seq_along(stories)) {
    add_newsletter_test_story(store, index)
    store_save_document(
      store,
      new_rill_document(
        entry_id = paste0("story-", index),
        source_url = paste0("https://example.com/", index),
        markdown = stories[[index]],
        title = c("The ferry", "Tides", "Bread")[[index]],
        acquisition_method = "sample",
        producer = "research-fixture"
      )
    )
  }
  document <- store_get_document(store, "reader-1", "story-1")
  evidence <- answer_evidence(document)
  list(
    store = store,
    document = document,
    evidence = evidence,
    research = ask_rill_research(store, "reader-1", config, document, evidence)
  )
}

# Give `open_link` these pages instead of the web.
local_test_pages <- function(pages, env = parent.frame()) {
  fetched <- new.env(parent = emptyenv())
  fetched$urls <- character()
  testthat::local_mocked_bindings(
    research_fetch = function(url, config) {
      fetched$urls <- c(fetched$urls, url)
      page <- pages[[url]]
      promises::promise_resolve(research_page(
        list(
          payload = list(
            title = page$title,
            url = url,
            note = "Rill couldn't reach this page."
          ),
          copy = if (!is.null(page)) list(markdown = page$markdown)
        ),
        url
      ))
    },
    .env = env
  )
  fetched
}

settled <- function(promise) {
  result <- NULL
  promises::then(promise, \(value) result <<- value)
  wait_until(\() !is.null(result))
  result
}
