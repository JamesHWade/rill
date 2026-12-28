testthat::test_that("turning it on writes the first issue and shows it", {
  config <- newsletter_server_config()
  store <- newsletter_test_store()
  agents <- newsletter_test_agents()
  local_newsletter_agents(agents)

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "America/Detroit", view = "unread")
    show_newsletter(session)
    testthat::expect_match(newsletter_page_html(output), "Turn on with")
    testthat::expect_length(agents$log$steps, 0L)

    session$setInputs(newsletter_start = 1)
    testthat::expect_match(newsletter_page_html(output), "Writing your first")
    wait_until(\() length(store$memory$newsletter_issues) > 0L, session)
    session$flushReact()

    html <- newsletter_page_html(output)
    testthat::expect_match(html, "The goat had receipts")
    testthat::expect_match(html, 'data-entry-id="story-1"', fixed = TRUE)
    # It hasn't been on screen yet.
    testthat::expect_match(
      as.character(output$newsletter_badge$html),
      "New issue"
    )
  })
})

testthat::test_that("an issue that is due is written without being asked", {
  config <- newsletter_server_config()
  store <- newsletter_test_store()
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  agents <- newsletter_test_agents()
  local_newsletter_agents(agents)

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    wait_until(\() length(store$memory$newsletter_issues) > 0L, session)
    session$flushReact()
    testthat::expect_match(
      as.character(output$newsletter_badge$html),
      "New issue"
    )
  })

  # The next one isn't due yet.
  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    session$setInputs(newsletter_write = 1)
    testthat::expect_length(agents$log$steps, 3L)
  })
})

testthat::test_that("a failed issue says why and can be tried again", {
  config <- newsletter_server_config()
  store <- newsletter_test_store()
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  agents <- newsletter_test_agents(c(
    "none of them",
    "1",
    newsletter_test_draft,
    newsletter_test_draft
  ))
  local_newsletter_agents(agents)

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    wait_until(
      \() is.null(live_agent_run(store, "reader-1", "newsletter")),
      session
    )
    session$flushReact()
    testthat::expect_match(newsletter_page_html(output), "Try again")
    testthat::expect_length(store$memory$newsletter_issues, 0L)

    session$setInputs(newsletter_write = 1)
    wait_until(\() length(store$memory$newsletter_issues) > 0L, session)
    session$flushReact()
    testthat::expect_match(
      newsletter_page_html(output),
      "The goat had receipts"
    )
  })
})

testthat::test_that("turning it off stops the issue in progress", {
  config <- newsletter_server_config()
  store <- newsletter_test_store()
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  finish <- NULL
  agents <- newsletter_test_agents(list(
    \() promises::promise(\(resolve, reject) finish <<- resolve)
  ))
  local_newsletter_agents(agents)

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    wait_until(\() length(agents$log$steps) == 1L, session)
    session$setInputs(newsletter_disable = 1)
    testthat::expect_identical(agents$log$interrupts, "newsletter_disabled")
    finish(newsletter_test_result("", "interrupted"))
    testthat::expect_match(
      as.character(output$newsletter_destination_settings$html),
      "Newsletter off"
    )
  })
})

testthat::test_that("a session joins an issue that began without it", {
  config <- newsletter_server_config(always_on = TRUE)
  start <- function(agents, env = parent.frame()) {
    store <- newsletter_test_store(env = env)
    set_newsletter_enabled(store, "reader-1", TRUE, config)
    add_test_feed_check(store)
    local_newsletter_agents(agents, env)
    start_due_newsletters(store, config, "schedule")
    store
  }

  agents <- newsletter_test_agents()
  store <- start(agents)
  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    wait_until(
      \() is.null(live_agent_run(store, "reader-1", "newsletter")),
      session
    )
    testthat::expect_match(
      newsletter_page_html(output),
      "The goat had receipts"
    )
    testthat::expect_identical(agents$log$steps, c("pick", "write", "edit"))
  })

  finish <- NULL
  agents <- newsletter_test_agents(list(
    \() promises::promise(\(resolve, reject) finish <<- resolve)
  ))
  store <- start(agents)
  wait_until(\() length(agents$log$steps) == 1L)
  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    session$setInputs(newsletter_disable = 1)
    testthat::expect_identical(agents$log$interrupts, "newsletter_disabled")
    finish(newsletter_test_result("", "interrupted"))
  })
  wait_until(\() is.null(live_agent_run(store, "reader-1", "newsletter")))
  run <- store_get_latest_agent_run(store, "reader-1", "newsletter")
  testthat::expect_identical(run$status, "cancelled")
})

testthat::test_that("coming back brings the issue that Rill held back", {
  config <- newsletter_server_config(always_on = TRUE)
  store <- newsletter_test_store()
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  for (weeks in 3:4) {
    store_save_newsletter_issue(
      store,
      newsletter_test_issue(
        issue_id = paste(weeks),
        written_at = Sys.time() - weeks * 7 * 86400
      )
    )
  }
  add_test_feed_check(store)
  agents <- newsletter_test_agents()
  local_newsletter_agents(agents)
  start_due_newsletters(store, config, "schedule")
  testthat::expect_length(agents$log$steps, 0L)

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    wait_until(
      \() length(store_list_newsletter_issues(store, "reader-1")) == 3L,
      session
    )
    testthat::expect_identical(agents$log$steps, c("pick", "write", "edit"))
  })
})

testthat::test_that("a story opened from an issue leads back to it", {
  config <- newsletter_server_config()
  store <- newsletter_test_store()
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  now <- Sys.time()
  store_save_newsletter_issue(store, newsletter_test_issue(written_at = now))
  store_save_newsletter_issue(
    store,
    newsletter_test_issue(
      issue_id = "older",
      title = "An older issue",
      written_at = now - 7 * 86400
    )
  )

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    testthat::expect_match(newsletter_page_html(output), "had receipts</h1>")
    show_newsletter(session, "older")
    testthat::expect_match(newsletter_page_html(output), "older issue</h1>")

    session$setInputs(
      select_entry = list(id = "story-1", surface = "newsletter")
    )
    testthat::expect_match(
      as.character(output$reader_body$html),
      'data-selection-surface="newsletter"',
      fixed = TRUE
    )
    testthat::expect_match(
      as.character(output$reader_toolbar$html),
      "rillShowNewsletter()",
      fixed = TRUE
    )
    session$setInputs(close_reader = list(nonce = 1))
    testthat::expect_match(newsletter_page_html(output), "older issue</h1>")

    # A story from the queue closes to Orientation, not to the newsletter.
    session$setInputs(
      select_entry = list(id = "story-2", surface = "story_list")
    )
    session$setInputs(close_reader = list(nonce = 2))
    testthat::expect_no_match(newsletter_page_html(output), "rill-newsletter")
    show_newsletter(session)
    testthat::expect_match(newsletter_page_html(output), "had receipts</h1>")
  })
})

testthat::test_that("a link opens the copy the newsletter was written from", {
  config <- newsletter_server_config()
  store <- newsletter_test_store(count = 1L)
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  older <- replace_newsletter_test_copy(store, 1L)
  newer <- store_get_document(store, "reader-1", "story-1")
  issue <- newsletter_test_issue()
  issue$sources[[1L]]$document_id <- older$document_id
  store_save_newsletter_issue(store, issue)
  shown <- function(output) {
    html <- as.character(output$reader_body$html)
    sub('.*?data-document-id="([^"]+)".*', "\\1", html)
  }

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    testthat::expect_match(newsletter_page_html(output), older$document_id)

    session$setInputs(
      select_entry = list(
        id = "story-1",
        surface = "newsletter",
        document_id = older$document_id
      )
    )
    testthat::expect_identical(shown(output), older$document_id)
    testthat::expect_match(
      newsletter_page_html(output),
      "The copy the newsletter used"
    )

    session$setInputs(read_current_copy = 1)
    testthat::expect_identical(shown(output), newer$document_id)
    testthat::expect_no_match(
      newsletter_page_html(output),
      "the newsletter used"
    )
  })
})

testthat::test_that("a link pins a copy only when it has to", {
  for (backend in c("memory", "postgres")) {
    store <- newsletter_test_store(backend, count = 2L)
    older <- replace_newsletter_test_copy(store, 1L)
    newer <- store_get_document(store, "reader-1", "story-1")
    opens <- function(document_id, entry_id = "story-1") {
      selection <- newsletter_selection(
        store,
        "reader-1",
        entry_id,
        document_id
      )
      c(selection$entry_id, selection$pinned)
    }

    testthat::expect_identical(
      opens(older$document_id),
      c("story-1", older$document_id)
    )
    testthat::expect_identical(opens(newer$document_id), "story-1")
    testthat::expect_identical(opens("document-1"), "story-1")
    testthat::expect_identical(opens(NULL), "story-1")
    # The feed's stories got new IDs when it was merged with another.
    testthat::expect_identical(opens(newer$document_id, "old-1"), "story-1")
  }
})

testthat::test_that("a kept story in an archived feed opens as usual", {
  for (backend in c("memory", "postgres")) {
    store <- newsletter_test_store(backend, count = 2L)
    store_set_entry_flag(store, "reader-1", "story-1", "starred", TRUE)
    ids <- c(kept = "story-1", dropped = "story-2")
    copies <- lapply(ids, \(id) store_get_document(store, "reader-1", id))
    issue <- newsletter_test_issue()
    issue$sources <- unname(Map(
      \(id, copy) list(id = id, entry_id = id, document_id = copy$document_id),
      ids,
      copies
    ))
    store_save_newsletter_issue(store, issue)
    feed_id <- store_get_entry(store, "reader-1", "story-1")$feed_id
    store_unsubscribe_feed(store, "reader-1", feed_id)
    opens <- function(which) {
      newsletter_selection(
        store,
        "reader-1",
        ids[[which]],
        copies[[which]]$document_id
      )
    }

    testthat::expect_null(opens("kept")$pinned)
    testthat::expect_identical(opens("kept")$outside_library, FALSE)
    testthat::expect_identical(
      opens("dropped")$pinned,
      copies$dropped$document_id
    )
    testthat::expect_identical(opens("dropped")$outside_library, TRUE)
  }
})

testthat::test_that("a link still opens after the Reader archives the feed", {
  config <- newsletter_server_config()
  store <- newsletter_test_store(count = 1L)
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  document <- store_get_document(store, "reader-1", "story-1")
  issue <- newsletter_test_issue()
  issue$sources[[1L]]$document_id <- document$document_id
  store_save_newsletter_issue(store, issue)
  feed_id <- store_get_entry(store, "reader-1", "story-1")$feed_id
  store_unsubscribe_feed(store, "reader-1", feed_id)

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    session$setInputs(
      select_entry = list(
        id = "story-1",
        surface = "newsletter",
        document_id = document$document_id
      )
    )
    testthat::expect_match(
      as.character(output$reader_body$html),
      "A goat named Clerk 1"
    )
    header <- newsletter_page_html(output)
    testthat::expect_match(header, "The copy the newsletter used")
    testthat::expect_no_match(header, "read_current_copy")
  })
})

testthat::test_that("a failure in another session reaches this one", {
  config <- newsletter_server_config()
  store <- newsletter_test_store(count = 0L)
  set_newsletter_enabled(store, "reader-1", TRUE, config)
  store_save_newsletter_issue(store, newsletter_test_issue())

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    testthat::expect_no_match(newsletter_page_html(output), "Try again")

    run <- store_begin_agent_run(
      store,
      reader_id = "reader-1",
      kind = "newsletter",
      request_key = "another-session",
      pinned_inputs = list(style = "levine"),
      worker_id = "another-session",
      wall_time_seconds = 60
    )
    store_finish_agent_run(
      store,
      reader_id = "reader-1",
      run_id = run$run_id,
      worker_id = "another-session",
      status = "failed",
      terminal_reason = "checks_failed"
    )
    session$elapse(61 * 1000)
    testthat::expect_match(newsletter_page_html(output), "Try again")
  })
})

testthat::test_that("an issue counts as opened once it is on screen", {
  config <- newsletter_server_config()
  store <- newsletter_test_store(count = 0L)
  set_newsletter_enabled(store, "reader-1", FALSE, config)
  store_save_newsletter_issue(store, newsletter_test_issue())
  open_issue <- store_open_newsletter_issue
  failing <- TRUE
  tries <- 0L
  testthat::local_mocked_bindings(
    store_open_newsletter_issue = function(...) {
      tries <<- tries + 1L
      if (failing) {
        stop("The database is read-only.")
      }
      open_issue(...)
    }
  )
  shown <- function(session, issue_id) {
    session$setInputs(newsletter_issue_shown = NULL)
    session$setInputs(newsletter_issue_shown = issue_id)
  }

  shiny::testServer(rill_server(config, store), {
    badge <- \() as.character(output$newsletter_badge$html %||% "")
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    testthat::expect_match(newsletter_page_html(output), "had receipts</h1>")
    shown(session, "another-issue")
    testthat::expect_identical(tries, 0L)
    testthat::expect_match(badge(), "New issue")

    shown(session, "issue-1")
    testthat::expect_identical(tries, 1L)
    testthat::expect_match(badge(), "New issue")

    failing <<- FALSE
    shown(session, "issue-1")
    testthat::expect_identical(tries, 2L)
    testthat::expect_no_match(badge(), "New issue")

    shown(session, "issue-1")
    testthat::expect_identical(tries, 2L)
  })
})

testthat::test_that("the demo shows its sample and never writes", {
  config <- rill_config()
  store <- rill_store(config)
  local_newsletter_agents(list(factory = \(...) stop("Never in the demo.")))

  shiny::testServer(rill_server(config, store), {
    session$setInputs(reader_timezone = "UTC", view = "unread")
    show_newsletter(session)
    testthat::expect_match(newsletter_page_html(output), "This is a sample")
    session$setInputs(newsletter_write = 1, newsletter_start = 1)
    testthat::expect_null(
      live_agent_run(store, config$actor_id, "newsletter")
    )
  })
})
