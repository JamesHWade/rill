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
  words = 200L,
  inserted_at = published_at
) {
  sample <- sample_rill_data()
  entry <- sample$entries[1L, , drop = FALSE]
  entry$entry_id <- entry$external_id <- paste0("story-", index)
  entry$url <- entry$canonical_url <- paste0("https://example.com/", index)
  entry$title <- paste("Story", index)
  entry$published_at <- format(published_at, tz = "UTC", usetz = TRUE)
  entry$inserted_at <- format(inserted_at, tz = "UTC", usetz = TRUE)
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

# Save a newer copy of a story, as a refresh does. Returns the older one.
replace_newsletter_test_copy <- function(store, index) {
  entry_id <- paste0("story-", index)
  older <- store_get_document(store, "reader-1", entry_id)
  store_save_document(
    store,
    new_rill_document(
      entry_id = entry_id,
      source_url = older$source_url,
      markdown = paste(older$markdown, "A cow ate the rest."),
      title = older$title,
      acquisition_method = "sample",
      producer = "newsletter-fixture"
    )
  )
  older
}

newsletter_test_config <- function(
  demo_mode = FALSE,
  always_on = FALSE,
  ...
) {
  config <- orientation_destination_test_config(demo_mode = demo_mode, ...)
  config$always_on <- always_on
  config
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
    covers_to = written_at - 60,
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

expect_newsletter_store_contract <- function(store) {
  now <- as.POSIXct("2026-12-27 15:00:00", tz = "UTC")
  store_save_newsletter_issue(store, newsletter_test_issue(written_at = now))
  store_save_newsletter_issue(
    store,
    newsletter_test_issue(
      issue_id = "issue-2",
      written_at = now + 60,
      title = NULL,
      body = NULL,
      sources = NULL,
      skipped = "Nothing stood out."
    )
  )

  issues <- store_list_newsletter_issues(store, "reader-1")
  testthat::expect_identical(
    vapply(issues, `[[`, "", "issue_id"),
    c("issue-2", "issue-1")
  )
  testthat::expect_identical(issues[[1L]]$skipped, "Nothing stood out.")
  testthat::expect_null(issues[[2L]]$body)
  testthat::expect_length(
    store_list_newsletter_issues(store, "reader-1", limit = 1L),
    1L
  )
  testthat::expect_length(store_list_newsletter_issues(store, "reader-2"), 0L)

  issue <- store_get_newsletter_issue(store, "reader-1", "issue-1")
  testthat::expect_identical(issue$body, "A goat [ate 41 ledgers](S1).")
  testthat::expect_identical(issue$sources[[1L]]$entry_id, "story-1")
  testthat::expect_equal(issue$written_at, now)
  testthat::expect_equal(issue$covers_to, now - 60)
  testthat::expect_null(issue$opened_at)
  testthat::expect_null(store_get_newsletter_issue(
    store,
    "reader-2",
    "issue-1"
  ))

  store_open_newsletter_issue(store, "reader-1", "issue-1", now + 5)
  store_open_newsletter_issue(store, "reader-1", "issue-1", now + 500)
  issue <- store_get_newsletter_issue(store, "reader-1", "issue-1")
  testthat::expect_equal(issue$opened_at, now + 5)
}

expect_newsletter_stories_contract <- function(store) {
  now <- Sys.time()
  add_newsletter_test_story(store, 1L, now - 3600)
  add_newsletter_test_story(store, 2L, now - 9 * 86400)
  add_newsletter_test_story(store, 3L, now - 7200, words = 20L)
  add_newsletter_test_story(store, 4L, now - 1800)
  # Rill found one a day late, and one with a new feed's old stories.
  add_newsletter_test_story(
    store,
    5L,
    now - 7.5 * 86400,
    inserted_at = now - 6.5 * 86400
  )
  add_newsletter_test_story(store, 6L, now - 90 * 86400, inserted_at = now)
  store_mark_opened(store, "reader-1", "story-1")

  stories <- newsletter_stories(store, "reader-1", now - 7 * 86400)

  testthat::expect_identical(
    vapply(stories, `[[`, "", "entry_id"),
    c("story-4", "story-1", "story-5")
  )
  testthat::expect_identical(stories[[1L]]$title, "Story 4")
  testthat::expect_identical(stories[[1L]]$url, "https://example.com/4")
  testthat::expect_gt(stories[[1L]]$words, 200L)
}

expect_newsletter_pin_contract <- function(store) {
  document <- store_get_document(store, "reader-1", "story-1")
  pins <- function(reader_id) {
    list(
      copy = store_get_document_by_id(
        store,
        reader_id,
        document$document_id
      )$document_id,
      story = store_get_entry_for_document_pin(
        store,
        reader_id,
        document$document_id
      )$entry_id
    )
  }
  feed_id <- store_get_entry(store, "reader-1", "story-1")$feed_id
  store_unsubscribe_feed(store, "reader-1", feed_id)
  testthat::expect_identical(
    pins("reader-1"),
    list(copy = NULL, story = NULL)
  )

  issue <- newsletter_test_issue()
  issue$sources[[1L]]$document_id <- document$document_id
  store_save_newsletter_issue(store, issue)
  testthat::expect_null(store_get_entry(store, "reader-1", "story-1"))
  testthat::expect_identical(
    pins("reader-1"),
    list(copy = document$document_id, story = "story-1")
  )
  testthat::expect_identical(
    pins("reader-2"),
    list(copy = NULL, story = NULL)
  )
}

expect_newsletter_rating_contract <- function(store) {
  issue <- newsletter_test_issue()
  records <- \() newsletter_ratings(store, "reader-1")
  rated <- \() newsletter_issue_rating(records(), "issue-1")
  testthat::expect_null(rated())

  newsletter_rate(store, "reader-1", issue, "helpful")
  first <- rated()
  testthat::expect_identical(first$rating, "helpful")
  testthat::expect_identical(first$snapshot$output$title, issue$title)

  newsletter_rate(store, "reader-1", issue, "not_helpful")
  testthat::expect_identical(rated()$rating, "not_helpful")
  testthat::expect_identical(rated()$target_id, first$target_id)
  testthat::expect_length(records(), 1L)

  newsletter_rate(store, "reader-1", issue, NULL)
  newsletter_rate(store, "reader-1", issue, NULL)
  testthat::expect_null(rated())
}

# A check of the feeds that ended then, or that was cut off when `ended` is
# FALSE.
add_test_feed_check <- function(
  store,
  completed_at = Sys.time(),
  due = 1L,
  succeeded = due,
  ended = TRUE
) {
  run_id <- rill_id("feed-check", completed_at, due, succeeded)
  text <- \(time) format(time, tz = "UTC", usetz = TRUE)
  store_start_feed_poll_run(store, run_id, text(completed_at - 60), due, 5L)
  if (ended) {
    store_finish_feed_poll_run(
      store,
      run_id,
      status = if (succeeded < due) "failed" else "succeeded",
      succeeded_count = succeeded,
      failed_count = due - succeeded,
      completed_at = text(completed_at)
    )
  }
}

expect_newsletter_schedule_contract <- function(store) {
  now <- as.POSIXct("2026-12-27 12:00:00", tz = "UTC")
  readers <- \() store_list_newsletter_readers(store)
  testthat::expect_length(readers(), 0L)
  config <- newsletter_test_config()
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  testthat::expect_identical(readers(), "reader-1")
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  testthat::expect_length(readers(), 0L)

  checked <- \(since) store_checked_feeds_since(store, since)
  testthat::expect_identical(checked(now), FALSE)
  # The next check finds one that was cut off, and marks it as over.
  add_test_feed_check(store, now, ended = FALSE)
  store_recover_feed_poll_runs(store, "2026-12-27 12:01:00 UTC")
  # Without a network, no feed answers.
  add_test_feed_check(store, now + 60, due = 3L, succeeded = 0L)
  testthat::expect_identical(checked(now), FALSE)

  add_test_feed_check(store, now + 60, due = 3L, succeeded = 2L)
  testthat::expect_identical(checked(now), TRUE)
  testthat::expect_identical(checked(now + 61), FALSE)
  add_test_feed_check(store, now + 120, due = 0L)
  testthat::expect_identical(checked(now + 61), TRUE)

  failed <- function(since) {
    runs <- store_list_newsletter_failures(store, "reader-1", since)
    vapply(runs, `[[`, "", "terminal_reason")
  }
  testthat::expect_length(failed(.POSIXct(0)), 0L)
  before <- Sys.time() - 60
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  for (reply in c("none of them", "0")) {
    agents <- newsletter_test_agents(reply)
    await_orientation(write_test_newsletter(store, agents, config = config))
  }
  testthat::expect_length(failed(before), 2L)
  testthat::expect_length(failed(Sys.time() + 60), 0L)
  testthat::expect_length(
    store_list_newsletter_failures(store, "reader-2", before),
    0L
  )
}

expect_newsletter_run_contract <- function(store) {
  agents <- newsletter_test_agents()
  control <- write_test_newsletter(store, agents)
  testthat::expect_identical(control$status, "running")
  testthat::expect_identical(write_test_newsletter(store)$status, "busy")
  ended <- await_orientation(control)

  testthat::expect_null(ended$error)
  testthat::expect_identical(ended$run$status, "completed")
  testthat::expect_identical(ended$run$kind, "newsletter")
  testthat::expect_identical(ended$run$usage$requests, 3L)
  testthat::expect_identical(agents$log$steps, c("pick", "write", "edit"))

  issue <- store_get_newsletter_issue(store, "reader-1", ended$run$run_id)
  testthat::expect_identical(issue$title, "The goat had receipts")
  testthat::expect_identical(
    issue$body,
    paste0(
      "A goat [ate 41 ledgers](S1). The mayor called it ",
      "\u201ca lean year\u201d."
    )
  )
  testthat::expect_identical(issue$story_count, 6L)
  testthat::expect_identical(issue$model, "gpt-test")
  source <- issue$sources[[1L]]
  testthat::expect_length(issue$sources, 1L)
  testthat::expect_identical(source$id, "S1")
  testthat::expect_identical(source$entry_id, "story-1")
  testthat::expect_identical(source$url, "https://example.com/1")
  testthat::expect_identical(source$title, "Story 1")
  testthat::expect_null(source$text)
}

# The page as HTML on one line.
render_newsletter <- function(state, ...) {
  html <- htmltools::renderTags(newsletter_ui(state, ...))$html
  gsub("\\s+", " ", as.character(html))
}

newsletter_test_state <- function(
  status = "on",
  issue = NULL,
  issues = list(),
  problem = NULL,
  missing = NULL
) {
  config <- newsletter_test_config()
  store <- newsletter_test_store(count = 0L)
  consent <- newsletter_destination_state(store, "reader-1", config)
  consent$status <- status
  consent["missing"] <- list(missing)
  list(
    destination = consent,
    issues = issues,
    issue = issue,
    problem = problem
  )
}

# Run the app for a Reader with a week of stories and a fake writer.
newsletter_server_config <- function(always_on = FALSE) {
  config <- rill_config()
  config$demo_mode <- FALSE
  config$orientation_enabled <- FALSE
  config$refresh_on_start <- FALSE
  config$agent_policy_url <- "https://provider.example/privacy"
  config$actor_id <- "reader-1"
  config$always_on <- always_on
  config
}

local_newsletter_agents <- function(agents, env = parent.frame()) {
  testthat::local_mocked_bindings(
    newsletter_agent = agents$factory,
    .env = env
  )
}

newsletter_page_html <- function(output) {
  as.character(output$reader_header$html)
}

show_newsletter <- function(session, issue_id = NULL) {
  session$setInputs(
    show_newsletter = list(
      request_id = rill_id(stats::runif(1)),
      issue_id = issue_id
    )
  )
}

# Mark a passage of a test story, with a note.
mark_newsletter_test_passage <- function(store, index, note, ...) {
  entry_id <- paste0("story-", index)
  highlight_save(
    store,
    "reader-1",
    paste0("highlight-", index),
    store_get_document(store, "reader-1", entry_id)$document_id,
    "The mayor",
    note = note,
    ...
  )
}
