# A week of stories long enough to write about, one from each of a few sites.
newsletter_test_store <- function(
  backend = "memory",
  reader_id = "reader-1",
  count = 6L,
  env = parent.frame()
) {
  store <- local_orientation_backend_store(backend, reader_id, env = env)
  for (index in seq_len(count)) {
    add_newsletter_test_story(store, index)
  }
  store
}

add_newsletter_test_story <- function(
  store,
  index,
  published_at = Sys.time() - index * 3600,
  words = 200L
) {
  sample <- sample_rill_data()
  entry <- sample$entries[1L, , drop = FALSE]
  entry$entry_id <- entry$external_id <- paste0("story-", index)
  entry$url <- entry$canonical_url <- paste0("https://example.com/", index)
  entry$title <- paste("Story", index)
  entry$published_at <- format(published_at, tz = "UTC", usetz = TRUE)
  store_upsert_entries(store, entry)
  store_save_document(
    store,
    new_rill_document(
      entry_id = entry$entry_id,
      source_url = entry$url,
      markdown = paste(
        paste0("A goat named Clerk ", index, " ate ", 40L + index, " ledgers."),
        "[The mayor](https://example.com/mayor) said \u201cit was a lean year\u201d.",
        paste(rep("filler", words), collapse = " ")
      ),
      title = entry$title,
      acquisition_method = "sample",
      producer = "newsletter-fixture"
    )
  )
  entry$entry_id
}

newsletter_test_config <- function(demo_mode = FALSE, ...) {
  orientation_destination_test_config(demo_mode = demo_mode, ...)
}

newsletter_test_issue <- function(
  reader_id = "reader-1",
  issue_id = "issue-1",
  written_at = Sys.time(),
  ...
) {
  issue <- list(
    reader_id = reader_id,
    issue_id = issue_id,
    style = "levine",
    title = "The goat had receipts",
    body = "A goat [ate 41 ledgers](S1).",
    sources = list(list(
      id = "S1",
      entry_id = "story-1",
      document_id = "document-1",
      title = "Story 1",
      site = "Rill",
      url = "https://example.com/1"
    )),
    story_count = 6L,
    model = "gpt-test",
    covers_from = written_at - 7 * 86400,
    written_at = written_at
  )
  utils::modifyList(issue, list(...))
}

newsletter_test_result <- function(reply, stop_reason = "complete") {
  list(
    response = reply,
    stop_reason = stop_reason,
    usage = deputy::AgentUsage(requests = 1L, input_tokens = 100)
  )
}

newsletter_test_draft <- paste0(
  "# The goat had receipts\n\n",
  "A goat [ate 41 ledgers](S1). The mayor called it \u201ca lean year\u201d."
)

# Agents that reply with `replies` in turn. A reply can also be a function that
# returns a promise. `log` keeps what each one was sent.
newsletter_test_agents <- function(
  replies = c("1, 2, 3", newsletter_test_draft, newsletter_test_draft)
) {
  log <- new.env(parent = emptyenv())
  log$steps <- character()
  log$prompts <- character()
  log$interrupts <- character()
  factory <- function(step, system_prompt, ...) {
    agent <- new.env(parent = emptyenv())
    agent$get_model <- \() "gpt-test"
    agent$get_turns <- \(...) list(ellmer::SystemTurn(system_prompt))
    agent$interrupt <- function(reason) {
      log$interrupts <- c(log$interrupts, reason)
      TRUE
    }
    agent$run_async <- function(prompt, run_context) {
      log$steps <- c(log$steps, step)
      log$prompts <- c(log$prompts, prompt)
      reply <- replies[[length(log$steps)]]
      if (is.function(reply)) {
        return(reply())
      }
      promises::promise_resolve(newsletter_test_result(reply))
    }
    agent
  }
  list(factory = factory, log = log)
}

write_test_newsletter <- function(
  store,
  agents = newsletter_test_agents(),
  reader_id = "reader-1",
  config = newsletter_test_config(),
  ...
) {
  if (is.null(data_destination_record(store, reader_id, "newsletter"))) {
    set_newsletter_enabled(store, reader_id, TRUE, config)
  }
  write_newsletter_async(
    store,
    reader_id,
    worker_id = "newsletter-worker-1",
    destination_check = \() {
      newsletter_destination_state(store, reader_id, config)
    },
    model = config$agent_model,
    agent_factory = agents$factory,
    ...
  )
}

newsletter_test_sources <- function() {
  text <- paste(
    "A goat named Clerk 1 ate 41 ledgers.",
    "The mayor said \u201cit was a lean year\u201d."
  )
  list(
    S1 = list(id = "S1", title = "Story 1", text = text),
    S2 = list(id = "S2", title = "Story 2", text = "A cow ate nothing.")
  )
}
