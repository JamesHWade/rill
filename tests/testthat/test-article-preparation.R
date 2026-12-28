testthat::test_that("stories that only the feed can tell are not extracted", {
  rss <- paste0(
    "<rss><channel><title>Show</title><link>https://show.example/</link>",
    "<item><title>Article</title><link>https://show.example/1</link></item>",
    "<item><title>Episode</title><link>https://show.example/2</link>",
    "<enclosure url='https://cdn.example/2.mp3' type='audio/mpeg'/></item>",
    "<item><title>Video</title><link>https://youtu.be/abcdefghijk</link></item>",
    "<item><title>Note</title><description>No link</description></item>",
    "</channel></rss>"
  )
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    feed <- parse_feed_document(rss, "https://show.example/feed")
    saved <- store_save_fetched_feed(store, feed)
    store_subscribe_feed(store, "reader", saved$feed_id)

    extracted <- Filter(
      \(entry_id) !is.null(preparation_entry(store, entry_id)),
      feed$entries$entry_id
    )
    testthat::expect_identical(extracted, feed$entries$entry_id[[1L]])
    testthat::expect_identical(
      intersect(preparation_candidates(store), feed$entries$entry_id),
      extracted
    )
  }
})

testthat::test_that("reading a cache miss never calls the extractor", {
  store <- preparation_test_store()
  entry <- store_get_entry(store, "reader", store$memory$entries$entry_id[[1]])
  testthat::local_mocked_bindings(
    document_from_defuddle = function(...) stop("Reading must not extract")
  )
  document <- reading_document(store, "reader", entry)
  testthat::expect_identical(document$acquisition_method, "feed_fallback")
  testthat::expect_match(document$markdown, "[[:alnum:]]")
  testthat::expect_identical(reading_document(store, "reader", entry), document)
})

testthat::test_that("feed copies without readable content use a placeholder", {
  store <- preparation_test_store()
  entry <- store_get_entry(store, "reader", store$memory$entries$entry_id[[1]])
  entry$feed_content <- paste0(
    "<p></p>",
    "<iframe src='https://open.spotify.com/embed/episode/1'></iframe>"
  )

  document <- reading_document(store, "reader", entry)

  testthat::expect_identical(document$acquisition_method, "feed_fallback")
  testthat::expect_identical(
    document$markdown,
    "No readable content was supplied by this feed."
  )
})

testthat::test_that("reading repairs flattened public copies without changing pins", {
  store <- preparation_test_store()
  id <- store$memory$entries$entry_id[[1]]
  store$memory$entries$feed_content[[1]] <- paste0(
    "<h2>Projects</h2><p>First paragraph.</p><p>Second paragraph.</p>",
    "<ul><li><a href='/project'>A project</a></li></ul>",
    "<img src='/photo.jpg' alt='Project photo'>"
  )
  entry <- store_get_entry(store, "reader", id)
  old <- new_rill_document(
    entry_id = id,
    source_url = entry$url,
    markdown = plain_summary(entry$feed_content, max_chars = 20000L),
    acquisition_method = "feed_fallback",
    producer = "orientation-feed-copy"
  )
  store_save_document(store, old)
  store_select_document(store, "reader", old$document_id)
  testthat::expect_identical(reading_document(store, "reader", entry), old)
  repaired <- public_reading_document(store, id)
  testthat::expect_identical(repaired$producer, "orientation-feed-copy")
  testthat::expect_identical(repaired$producer_version, "2")
  html <- xml2::read_html(as.character(render_document(repaired)))
  testthat::expect_length(xml2::xml_find_all(html, ".//h2"), 1L)
  testthat::expect_length(xml2::xml_find_all(html, ".//p"), 2L)
  testthat::expect_length(xml2::xml_find_all(html, ".//li/a"), 1L)
  testthat::expect_length(xml2::xml_find_all(html, ".//img"), 1L)
  testthat::expect_identical(
    store_get_document_record(store, old$document_id),
    old
  )
  store$memory$document_selections <- store$memory$document_selections[0, ]
  testthat::expect_identical(reading_document(store, "reader", entry), repaired)
})

testthat::test_that("preparation leases prevent duplicate work and stale completion", {
  store <- preparation_test_store()
  id <- store$memory$entries$entry_id[[1]]
  now <- as.POSIXct("2026-09-05 12:00:00", tz = "UTC")
  first <- claim_preparation(store, id, now = now)
  testthat::expect_type(first, "character")
  testthat::expect_null(claim_preparation(store, id, now = now + 1))
  second <- claim_preparation(store, id, now = now + 301)
  testthat::expect_type(second, "character")
  testthat::expect_identical(
    finish_preparation(store, id, first, now = now + 302),
    FALSE
  )
  testthat::expect_identical(preparation_attempt(store, id)$token, second)
})

testthat::test_that("failed acquisition backs off and bounds automatic attempts", {
  store <- preparation_test_store()
  id <- store$memory$entries$entry_id[[1]]
  now <- as.POSIXct("2026-09-05 12:00:00", tz = "UTC")
  for (attempt in seq_len(5L)) {
    token <- claim_preparation(store, id, now = now)
    testthat::expect_type(token, "character")
    finish_preparation(
      store,
      id,
      token,
      failure = list(code = "http_failed"),
      now = now
    )
    testthat::expect_null(claim_preparation(
      store,
      id,
      retry = TRUE,
      now = now + 1
    ))
    now <- preparation_attempt(store, id)$next_attempt_at + 1
  }
  testthat::expect_null(claim_preparation(store, id, now = now))
  testthat::expect_type(
    claim_preparation(store, id, retry = TRUE, now = now),
    "character"
  )
  testthat::expect_identical(preparation_attempt(store, id)$attempts, 1L)
})

testthat::test_that("background completion preserves explicitly selected copies", {
  store <- preparation_test_store()
  id <- store$memory$entries$entry_id[[1]]
  entry <- store_get_entry(store, "reader", id)
  fallback <- reading_document(store, "reader", entry)
  store_select_document(store, "reader", fallback$document_id)
  testthat::local_mocked_bindings(
    fetch_defuddled_markdown = function(...) {
      "# Full article\n\nThe complete source text."
    }
  )
  document <- document_from_defuddle(entry, list(defuddle_backend = "hosted"))
  token <- claim_preparation(store, id)
  testthat::expect_identical(
    finish_preparation(store, id, token, document),
    TRUE
  )
  testthat::expect_identical(
    public_reading_document(store, id)$document_id,
    document$document_id
  )
  testthat::expect_identical(
    store_get_document(store, "reader", id)$document_id,
    fallback$document_id
  )
  testthat::expect_identical(
    store_get_document_record(store, fallback$document_id),
    fallback
  )
})

testthat::test_that("automatic candidates exclude disabled Readers and old entries", {
  store <- preparation_test_store()
  now <- as.POSIXct("2026-08-19 12:00:00", tz = "UTC")
  testthat::expect_identical(
    preparation_candidates(store, "reader", now = now),
    store$memory$entries$entry_id[[1]]
  )
  store$memory$readers$status <- "disabled"
  testthat::expect_identical(
    preparation_candidates(store, "reader", now = now),
    character()
  )
  testthat::expect_null(preparation_entry(
    store,
    store$memory$entries$entry_id[[1]],
    "reader"
  ))
})

testthat::test_that("workers receive only public entry and extraction settings", {
  store <- preparation_test_store()
  id <- store$memory$entries$entry_id[[1]]
  request <- NULL
  testthat::local_mocked_bindings(launch_article_preparation = function(
    entry,
    config,
    ...
  ) {
    request <<- list(entry = entry, config = config)
    list(is_alive = \() FALSE)
  })
  config <- list(
    defuddle_backend = "local",
    defuddle_base_url = "https://defuddle.md",
    database_url = "private-db",
    auth0_client_secret = "private-auth",
    agent_api_key = "private-model"
  )
  job <- start_article_preparation(store, config, "reader", id)
  withr::defer(close_article_preparation(job))
  testthat::expect_named(
    request$config,
    c("defuddle_backend", "defuddle_base_url")
  )
  testthat::expect_identical(request$entry$entry_id, id)
  testthat::expect_no_match(
    jsonlite::toJSON(request),
    "private-db|private-auth|private-model|reader_id"
  )
})

testthat::test_that("the real article worker reports failure without discarding its feed copy", {
  store <- preparation_test_store()
  store$memory$entries$url[[1L]] <- "http://localhost/article"
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  fallback <- reading_document(store, "reader", entry)
  config <- list(defuddle_backend = "local")
  job <- start_article_preparation(store, config, "reader", entry$entry_id)
  withr::defer(close_article_preparation(job))
  testthat::expect_type(job, "list")
  job$process$wait(timeout = 30000)
  messages <- testthat::capture_messages({
    result <- poll_article_preparation(job, store, config)
  })
  testthat::expect_identical(result$failure$code, "extraction_failed")
  testthat::expect_match(messages, result$failure$reference, fixed = TRUE)
  testthat::expect_identical(
    store_get_document(store, "reader", entry$entry_id)$document_id,
    fallback$document_id
  )
  testthat::expect_identical(file.exists(job$directory), FALSE)
})

testthat::test_that("scheduled preparation counts worker launch failures", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  store$memory$entries$published_at[[1]] <- utc_now()
  fallback <- reading_document(store, "reader", entry)
  launch_directory <- NULL
  testthat::local_mocked_bindings(launch_article_preparation = function(
    entry,
    config,
    directory,
    package_path
  ) {
    launch_directory <<- directory
    stop("private-launch-token")
  })
  testthat::capture_messages({
    result <- prepare_recent_articles(store, list(defuddle_backend = "hosted"))
  })
  testthat::expect_identical(result, list(prepared = 0L, failed = 1L))
  testthat::expect_type(launch_directory, "character")
  testthat::expect_identical(file.exists(launch_directory), FALSE)
  testthat::expect_identical(
    preparation_attempt(store, entry$entry_id)$status,
    "failed"
  )
  testthat::expect_identical(
    store_get_document(store, "reader", entry$entry_id)$document_id,
    fallback$document_id
  )
})

testthat::test_that("scheduled preparation is bounded and isolates failed articles", {
  local_article_preparation_worker()
  store <- preparation_test_store()
  store$memory$entries$published_at <- utc_now()
  called <- character()
  testthat::local_mocked_bindings(fetch_defuddled_markdown = function(
    source_url,
    config
  ) {
    called <<- c(called, source_url)
    if (length(called) == 1L) {
      stop("unavailable")
    }
    "Complete public article."
  })
  config <- list(defuddle_backend = "hosted")
  testthat::capture_messages({
    result <- prepare_recent_articles(store, config, limit = 2L)
  })
  testthat::expect_identical(result, list(prepared = 1L, failed = 1L))
  testthat::expect_length(called, 2L)
  testthat::expect_length(store$memory$documents, 1L)
  testthat::expect_identical(
    prepare_recent_articles(store, config, budget = 0),
    list(prepared = 0L, failed = 0L)
  )
})

testthat::test_that("a slow local article doesn't hold up the next ones", {
  store <- preparation_test_store()
  store$memory$entries$published_at <- utc_now()
  ids <- preparation_candidates(store)
  log <- new.env(parent = emptyenv())
  log$started <- log$finished <- character()
  log$peak <- 0L
  testthat::local_mocked_bindings(
    fetch_defuddled_markdown = \(...) "Full reading copy.",
    launch_article_preparation = function(entry, config, ...) {
      id <- entry$entry_id
      log$started <- c(log$started, id)
      log$peak <- max(log$peak, length(log$started) - length(log$finished))
      list(
        is_alive = \() {
          id == ids[[1L]] && length(log$finished) < length(ids) - 1L
        },
        wait = \(timeout) NULL,
        kill = \() NULL,
        get_result = function() {
          log$finished <- c(log$finished, id)
          extract_preparation(entry, config)
        }
      )
    }
  )
  result <- prepare_recent_articles(
    store,
    list(defuddle_backend = "local"),
    budget = 5
  )

  testthat::expect_identical(log$peak, 4L)
  testthat::expect_identical(log$started, ids)
  testthat::expect_identical(log$finished, c(ids[-1L], ids[[1L]]))
  testthat::expect_identical(result, list(prepared = length(ids), failed = 0L))
})

testthat::test_that("the reader refills free slots and waits for every article", {
  store <- preparation_test_store()
  ids <- store$memory$entries$entry_id
  log <- new.env(parent = emptyenv())
  log$ready <- log$finished <- character()
  log$idle <- 0L
  testthat::local_mocked_bindings(
    fetch_defuddled_markdown = \(...) "Full reading copy.",
    launch_article_preparation = function(entry, config, ...) {
      list(
        is_alive = \() !entry$entry_id %in% log$ready,
        get_result = \() extract_preparation(entry, config),
        kill = \() NULL
      )
    }
  )
  later::with_temp_loop({
    controller <- article_preparation_controller(
      store,
      list(defuddle_backend = "local"),
      "reader",
      updated = function(id, result) {
        if (!is.null(result)) log$finished <- c(log$finished, id)
      },
      idle = function() {
        log$idle <- log$idle + 1L
      }
    )
    withr::defer(controller$close())
    controller$request(ids)
    controller$poll()
    testthat::expect_identical(names(controller$active()), ids[1:4])

    controller$request(ids[c(1, 6)], retry = TRUE)
    testthat::expect_identical(controller$state$queue, ids[c(6, 5)])
    log$ready <- ids[[2L]]
    controller$poll()
    testthat::expect_identical(log$finished, ids[[2L]])
    testthat::expect_identical(names(controller$active()), ids[c(1, 3, 4, 6)])
    testthat::expect_identical(
      controller$busy(ids),
      c(TRUE, FALSE, rep(TRUE, 4))
    )

    log$ready <- ids[-1L]
    controller$poll()
    controller$poll()
    testthat::expect_length(controller$state$queue, 0L)
    testthat::expect_identical(log$idle, 0L)
    log$ready <- ids
    controller$poll()
    testthat::expect_identical(log$finished, ids[c(2, 3, 4, 6, 5, 1)])
    testthat::expect_identical(log$idle, 1L)
  })
})

testthat::test_that("closing a reader stops all workers and discards queued work", {
  testthat::local_mocked_bindings(
    launch_article_preparation = function(...) {
      process <- new.env(parent = emptyenv())
      process$alive <- TRUE
      process$is_alive <- \() process$alive
      process$kill <- function() {
        process$alive <- FALSE
      }
      process
    }
  )
  for (backend in c("local", "hosted")) {
    store <- preparation_test_store()
    controller <- article_preparation_controller(
      store,
      list(defuddle_backend = backend),
      "reader",
      updated = \(...) NULL
    )
    later::with_temp_loop({
      controller$request(store$memory$entries$entry_id)
      controller$poll()
      jobs <- controller$active()
      controller$close()
      controller$poll()
    })
    testthat::expect_length(jobs, if (backend == "local") 4L else 1L)
    for (job in jobs) {
      testthat::expect_identical(job$process$is_alive(), FALSE)
      testthat::expect_identical(dir.exists(job$directory), FALSE)
    }
    testthat::expect_length(controller$active(), 0L)
    testthat::expect_length(controller$state$queue, 0L)
  }
})

testthat::test_that("a timed-out worker is stopped and leaves its copy retryable", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  fallback <- reading_document(store, "reader", entry)
  killed <- FALSE
  directory <- withr::local_tempdir()
  job <- list(
    entry_id = entry$entry_id,
    token = claim_preparation(store, entry$entry_id),
    directory = directory,
    started_at = Sys.time(),
    process = list(
      is_alive = \() TRUE,
      get_result = \() stop("not ready: private-token"),
      kill = function() {
        killed <<- TRUE
      }
    )
  )
  config <- list(defuddle_backend = "hosted")
  testthat::expect_null(poll_article_preparation(job, store, config))
  logs <- testthat::capture_messages({
    result <- poll_article_preparation(job, store, config, timeout = 0)
  })
  testthat::expect_identical(killed, TRUE)
  testthat::expect_identical(file.exists(directory), FALSE)
  testthat::expect_identical(
    preparation_attempt(store, entry$entry_id)$status,
    "failed"
  )
  testthat::expect_identical(
    store_get_document(store, "reader", entry$entry_id)$document_id,
    fallback$document_id
  )
  testthat::expect_no_match(
    paste(logs, jsonlite::toJSON(result)),
    "private-token"
  )
})

testthat::test_that("a real running worker returns promptly at its deadline", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  fallback <- reading_document(store, "reader", entry)
  directory <- withr::local_tempdir()
  process <- callr::r_bg(
    \() Sys.sleep(30),
    supervise = TRUE,
    user_profile = FALSE,
    stdout = file.path(directory, "stdout"),
    stderr = file.path(directory, "stderr")
  )
  job <- list(
    entry_id = entry$entry_id,
    token = claim_preparation(store, entry$entry_id),
    directory = directory,
    started_at = Sys.time(),
    process = process
  )
  withr::defer(close_article_preparation(job))
  testthat::expect_identical(process$is_alive(), TRUE)
  started <- Sys.time()
  testthat::capture_messages({
    result <- poll_article_preparation(
      job,
      store,
      list(defuddle_backend = "hosted"),
      timeout = 0
    )
  })
  elapsed <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  testthat::expect_lt(elapsed, 5)
  testthat::expect_type(result$failure, "list")
  testthat::expect_identical(process$is_alive(), FALSE)
  testthat::expect_identical(file.exists(directory), FALSE)
  testthat::expect_identical(
    preparation_attempt(store, entry$entry_id)$status,
    "failed"
  )
  testthat::expect_identical(
    store_get_document(store, "reader", entry$entry_id)$document_id,
    fallback$document_id
  )
})

testthat::test_that("completion can restore a previously stored full copy as the head", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  testthat::local_mocked_bindings(fetch_defuddled_markdown = function(...) {
    "Full copy."
  })
  full <- document_from_defuddle(entry, list(defuddle_backend = "hosted"))
  store_save_document(store, full)
  store_save_document(store, document_fallback(entry))
  token <- claim_preparation(store, entry$entry_id)
  finish_preparation(store, entry$entry_id, token, full)
  testthat::expect_identical(
    public_reading_document(store, entry$entry_id)$document_id,
    full$document_id
  )
  testthat::expect_length(store$memory$documents, 2L)
})

testthat::test_that("completion cannot overwrite a private copy or a newer public head", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  private <- capture_document(
    store,
    capture_test_payload(source_url = entry$url, canonical_url = entry$url),
    "reader"
  )
  token <- claim_preparation(store, entry$entry_id)
  testthat::local_mocked_bindings(fetch_defuddled_markdown = function(...) {
    "Full public copy."
  })
  full <- document_from_defuddle(entry, list(defuddle_backend = "hosted"))
  store_save_document(store, full)
  testthat::expect_identical(
    finish_preparation(store, entry$entry_id, token, document_fallback(entry)),
    TRUE
  )
  testthat::expect_identical(
    public_reading_document(store, entry$entry_id)$document_id,
    full$document_id
  )
  testthat::expect_identical(
    store_get_document(store, "reader", entry$entry_id)$document_id,
    private$document_id
  )
})


testthat::test_that("failed legacy repairs leave the cached copy readable", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  entry$feed_content <- "<script>unreadable()</script>"
  old <- new_rill_document(
    entry_id = entry$entry_id,
    source_url = entry$url,
    markdown = "unreadable()",
    acquisition_method = "feed_fallback",
    producer = "orientation-feed-copy"
  )
  store_save_document(store, old)
  testthat::expect_identical(reading_document(store, "reader", entry), old)
  entry$feed_content <- "<p>Readable content.</p>"
  testthat::local_mocked_bindings(
    store_replace_public_document = function(...) {
      rlang::abort("Storage unavailable", class = "test_storage_error")
    }
  )
  testthat::expect_identical(reading_document(store, "reader", entry), old)
  testthat::expect_identical(
    public_reading_document(store, entry$entry_id),
    old
  )
})

testthat::test_that("a publisher's correction replaces the shared feed copy", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "other")
    store_subscribe_feed(
      store,
      "other",
      sample_rill_data()$entries$feed_id[[1L]]
    )
    open_story <- function(reader_id) {
      entry <- store_get_entry(store, reader_id, "corrected")
      reading_document(store, reader_id, entry)
    }
    published <- queue_read_timestamp()
    publish <- function(content, hash) {
      add_library_story(
        store,
        "corrected",
        feed_content = content,
        content_hash = hash,
        published_at = published
      )
    }
    publish("<p>First draft.</p>", "one")
    first <- open_story("reader")
    store_select_document(store, "other", first$document_id)
    testthat::expect_identical(
      open_story("reader")$document_id,
      first$document_id
    )

    publish("<p>First draft.</p>", "same text")
    testthat::expect_identical(
      open_story("reader")$document_id,
      first$document_id
    )

    publish("<p>Corrected text.</p>", "two")
    corrected <- open_story("reader")
    testthat::expect_match(corrected$markdown, "Corrected text.")
    testthat::expect_identical(
      public_reading_document(store, "corrected")$document_id,
      corrected$document_id
    )
    testthat::expect_identical(
      open_story("other")$document_id,
      first$document_id
    )
    testthat::expect_match(
      store_get_document_by_id(store, "reader", first$document_id)$markdown,
      "First draft."
    )
  }
})

testthat::test_that("pinned legacy copies do not repeat a completed repair", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  old <- new_rill_document(
    entry_id = entry$entry_id,
    source_url = entry$url,
    markdown = "Old copy.",
    acquisition_method = "feed_fallback",
    producer = "orientation-feed-copy"
  )
  store_save_document(store, old)
  store_select_document(store, "reader", old$document_id)
  reading_document(store, "reader", entry)
  repairs <- 0L
  testthat::local_mocked_bindings(document_fallback = function(...) {
    repairs <<- repairs + 1L
    old
  })
  testthat::expect_identical(reading_document(store, "reader", entry), old)
  testthat::expect_identical(repairs, 0L)
})

testthat::test_that("a changed extractor renews failed attempts without taking an active lease", {
  for (mode in c("memory", "postgres")) {
    store <- local_orientation_backend_store(mode, "reader")
    entry <- as.list(sample_rill_data()$entries[1, , drop = FALSE])
    entry$entry_id <- entry$external_id <- "changed-extractor"
    entry$url <- "https://example.org/changed-extractor"
    entry$published_at <- utc_now()
    store_upsert_entries(store, as.data.frame(entry))
    now <- Sys.time()
    for (attempt in seq_len(5L)) {
      at <- now - (5L - attempt) * 2 * 86400
      token <- claim_preparation(
        store,
        entry$entry_id,
        now = at,
        backend = "hosted"
      )
      finish_preparation(
        store,
        entry$entry_id,
        token,
        failure = list(backend = "hosted", http_status = 403L),
        now = at
      )
    }
    testthat::expect_identical(
      preparation_attempt(store, entry$entry_id)$attempts,
      5L
    )
    testthat::expect_identical(
      preparation_candidates(store, "reader", now = now, backend = "hosted"),
      character()
    )
    testthat::expect_identical(
      preparation_candidates(store, "reader", now = now, backend = "local"),
      entry$entry_id
    )
    testthat::expect_identical(
      article_preparation_status(store, entry$entry_id, backend = "local"),
      "missing"
    )
    testthat::expect_null(claim_preparation(
      store,
      entry$entry_id,
      now = now,
      backend = "hosted"
    ))
    renewed <- claim_preparation(
      store,
      entry$entry_id,
      now = now,
      backend = "local"
    )
    testthat::expect_type(renewed, "character")
    testthat::expect_identical(
      preparation_attempt(store, entry$entry_id)$attempts,
      1L
    )
    testthat::expect_null(claim_preparation(
      store,
      entry$entry_id,
      now = now + 1,
      backend = "hosted"
    ))
    testthat::expect_identical(
      preparation_attempt(store, entry$entry_id)$token,
      renewed
    )
    finish_preparation(
      store,
      entry$entry_id,
      renewed,
      failure = list(backend = "local"),
      now = now
    )
    testthat::expect_null(claim_preparation(
      store,
      entry$entry_id,
      now = now + 1,
      backend = "local"
    ))
  }
})
