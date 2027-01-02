testthat::test_that("browser capture reaches the normal document boundary", {
  local_three_feed_demo()
  store <- rill_store(list(demo_mode = TRUE))
  result <- capture_document(
    store,
    capture_test_payload(),
    "reader",
    received_at = "2026-08-30 22:16:00 UTC"
  )

  entry <- store_get_entry(store, "reader", result$entry_id)
  document <- store_get_document(store, "reader", result$entry_id)
  documents <- store_list_documents(store, "reader", result$entry_id)
  capture_sources <- store_list_feeds(store, "reader", source_kind = "capture")
  subscriptions <- store_list_feeds(
    store,
    "reader",
    source_kind = "subscription"
  )

  testthat::expect_identical(result$created, TRUE)
  testthat::expect_identical(entry$title, "A locally captured document")
  testthat::expect_identical(
    entry$summary,
    "A local document Source-grounded text."
  )
  testthat::expect_s3_class(document, "rill_document")
  testthat::expect_identical(document$document_id, result$document_id)
  testthat::expect_identical(document$acquisition_method, "browser_capture")
  testthat::expect_identical(document$producer, "rill-test-clipper")
  testthat::expect_identical(document$producer_record_id, "browser-capture-001")
  testthat::expect_identical(document$provenance$captured_by, "reader")
  testthat::expect_identical(
    document$provenance$producer_metadata$selection,
    "article"
  )
  testthat::expect_named(documents, result$entry_id)
  testthat::expect_identical(capture_sources$title, "Local captures")
  testthat::expect_equal(nrow(subscriptions), 3L)
  testthat::expect_match(subscriptions$feed_url, "^https?://", all = TRUE)
  testthat::expect_in(
    result$entry_id,
    store_list_entries(
      store,
      "reader",
      "unread"
    )$entry_id
  )
})

testthat::test_that("capture sources are not polled as subscriptions", {
  local_three_feed_demo()
  store <- rill_store(list(demo_mode = TRUE))
  capture_document(store, capture_test_payload(), "reader")
  store_ensure_reader(store, "other-reader")
  store_subscribe_feed(
    store,
    "other-reader",
    store$memory$feeds$feed_id[[1L]]
  )
  polled <- character()

  result <- run_due_feed_polling(
    store,
    interval_minutes = 60L,
    failure_threshold = 1L,
    fetch = fetch_each(function(feed) {
      polled <<- c(polled, feed$source_kind)
      unchanged_feed(feed)
    }),
    now = "2099-09-03 12:00:00 UTC"
  )

  testthat::expect_identical(result$succeeded_count, 3L)
  testthat::expect_identical(polled, rep("subscription", 3L))
})

testthat::test_that("capture sources cannot be unsubscribed as Feeds", {
  store <- rill_store(list(demo_mode = TRUE))
  result <- capture_document(store, capture_test_payload(), "reader")
  capture_feed_id <- store$memory$entries$feed_id[
    store$memory$entries$entry_id == result$entry_id
  ][[1L]]

  testthat::expect_error(
    store_unsubscribe_feed(store, "reader", capture_feed_id),
    class = "rill_subscription_source_invalid"
  )
  testthat::expect_in(
    result$entry_id,
    store_list_entries(store, "reader", view = "all")$entry_id
  )
})

testthat::test_that("capture uses an existing feed entry for the same URL", {
  store <- rill_store(list(demo_mode = TRUE))
  entry <- store$memory$entries[1, , drop = FALSE]
  payload <- capture_test_payload(
    capture_id = "existing-entry-capture",
    source_url = entry$url[[1]],
    canonical_url = entry$url[[1]],
    title = entry$title[[1]]
  )

  result <- capture_document(store, payload, "reader")
  current <- store_get_document(store, "reader", entry$entry_id[[1]])

  testthat::expect_identical(result$entry_id, entry$entry_id[[1]])
  testthat::expect_equal(nrow(store$memory$entries), 6L)
  testthat::expect_identical(current$document_id, result$document_id)
  testthat::expect_identical(current$markdown, payload$markdown)

  store_unsubscribe_feed(store, "reader", entry$feed_id[[1L]])
  captured_entry <- store_get_entry_for_document_pin(
    store,
    "reader",
    result$document_id
  )
  testthat::expect_identical(captured_entry$entry_id, result$entry_id)
  testthat::expect_null(store_get_entry_for_document_pin(
    store,
    "other-reader",
    result$document_id
  ))
})

testthat::test_that("a page saved again stays one story, as it reads now", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    save <- function(url, title) {
      payload <- capture_test_payload(
        capture_id = paste(url, title),
        source_url = url,
        canonical_url = url,
        title = title
      )
      capture_document(store, payload, "reader")$entry_id
    }
    title <- \(id) store_get_entry(store, "reader", id)$title

    page <- save("https://example.net/a?utm_source=x", "Old")
    for (url in c(
      "https://example.net/a?utm_source=y",
      "https://example.net/a/",
      "https://example.net/a"
    )) {
      testthat::expect_identical(save(url, url), page)
      testthat::expect_identical(title(page), url)
    }

    sent <- send_link(store, "reader", "https://sho.rt/b")$entry_id
    fill_sent_link(store, sent, "https://example.net/b")
    testthat::expect_identical(save("https://example.net/b", "New"), sent)
    testthat::expect_identical(title(sent), "New")
    # The address that was sent still finds it.
    testthat::expect_identical(
      send_link(store, "reader", "https://sho.rt/b")$entry_id,
      sent
    )

    story <- store_list_entries(store, "reader", view = "all")
    story <- story[story$feed_title != "Local captures", ][1L, ]
    testthat::expect_identical(save(story$url, "New"), story$entry_id)
    testthat::expect_identical(title(story$entry_id), story$title)
  }
})

testthat::test_that("capture retries are idempotent", {
  store <- rill_store(list(demo_mode = TRUE))
  payload <- capture_test_payload()

  first <- capture_document(store, payload, "reader")
  second <- capture_document(store, payload, "reader")

  testthat::expect_identical(first$created, TRUE)
  testthat::expect_identical(second$created, FALSE)
  testthat::expect_identical(second$document_id, first$document_id)
  testthat::expect_equal(
    sum(store$memory$events$event_type == "document_captured"),
    1L
  )
})

testthat::test_that("capture IDs cannot be reused for different evidence", {
  store <- rill_store(list(demo_mode = TRUE))
  capture_document(store, capture_test_payload(), "reader")

  testthat::expect_snapshot(
    capture_document(
      store,
      capture_test_payload(markdown = "Different evidence."),
      "reader"
    ),
    error = TRUE
  )
})

testthat::test_that("legacy captured Document hashes remain replayable", {
  store <- rill_store(list(demo_mode = TRUE))
  payload <- capture_test_payload()
  captured <- capture_document(store, payload, "reader")
  legacy <- store_get_document_record(store, captured$document_id)
  legacy$record_hash <- document_record_hash(
    legacy,
    include_reader = FALSE
  )
  store$memory$documents[[captured$document_id]] <- legacy

  replayed <- capture_document(store, payload, "reader")

  testthat::expect_identical(replayed$created, FALSE)
  testthat::expect_error(
    capture_document(
      store,
      capture_test_payload(markdown = "Different evidence."),
      "reader"
    ),
    class = "rill_document_conflict"
  )
})

testthat::test_that("private captures and reading copies stay with their Reader", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader-one"))
  store_ensure_reader(store, "reader-two")
  entry <- store$memory$entries[1L, , drop = FALSE]
  store_subscribe_feed(store, "reader-two", entry$feed_id[[1L]])
  public_document <- store_get_document(
    store,
    "reader-two",
    entry$entry_id[[1L]]
  )
  payload <- capture_test_payload(
    source_url = entry$url[[1L]],
    canonical_url = entry$url[[1L]],
    title = entry$title[[1L]]
  )

  captured <- capture_document(store, payload, "reader-one")

  testthat::expect_identical(
    store_get_document(store, "reader-one", captured$entry_id)$document_id,
    captured$document_id
  )
  testthat::expect_identical(
    store_get_document(store, "reader-two", captured$entry_id)$document_id,
    public_document$document_id
  )
  testthat::expect_null(
    store_get_document_by_id(store, "reader-two", captured$document_id)
  )
  testthat::expect_error(
    store_select_document(store, "reader-two", captured$document_id),
    class = "rill_document_forbidden"
  )
})

testthat::test_that("standalone capture entries cannot be discovered by another Reader", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader-one"))
  store_ensure_reader(store, "reader-two")
  payload <- capture_test_payload(
    source_url = "https://example.com/private-note",
    canonical_url = "https://example.com/private-note"
  )

  first <- capture_document(store, payload, "reader-one")
  second <- capture_document(
    store,
    capture_test_payload(
      capture_id = "reader-two-capture",
      source_url = payload$source_url,
      canonical_url = payload$canonical_url,
      markdown = "Reader two's private copy."
    ),
    "reader-two"
  )

  testthat::expect_length(unique(c(first$entry_id, second$entry_id)), 2L)
  testthat::expect_in(
    first$entry_id,
    store_list_entries(store, "reader-one", view = "all")$entry_id
  )
  testthat::expect_disjoint(
    store_list_entries(store, "reader-two", view = "all")$entry_id,
    first$entry_id
  )
  testthat::expect_in(
    second$entry_id,
    store_list_entries(store, "reader-two", view = "all")$entry_id
  )
  testthat::expect_null(store_get_entry(store, "reader-one", second$entry_id))
  testthat::expect_error(
    store_mark_opened(store, "reader-two", first$entry_id),
    class = "rill_entry_forbidden"
  )
})

testthat::test_that("capture credentials resolve the owning Reader", {
  store <- rill_store(list(demo_mode = TRUE, actor_id = "reader-one"))
  store_ensure_reader(store, "reader-two")
  store_set_capture_credential(store, "reader-two", "reader-two-secret")
  handler <- capture_http_handler(
    \(request) NULL,
    store,
    list(actor_id = "reader-one", capture_token = "reader-one-secret")
  )

  response <- handler(capture_test_request(
    capture_test_payload(capture_id = "reader-two-http-capture"),
    token = "reader-two-secret"
  ))
  body <- jsonlite::fromJSON(response$body)
  document <- store_get_document_record(store, body$document_id)

  testthat::expect_identical(response$status, 201L)
  testthat::expect_identical(document$reader_id, "reader-two")
  testthat::expect_null(
    store_get_document_by_id(store, "reader-one", body$document_id)
  )
  testthat::expect_error(
    store_set_capture_credential(
      store,
      "reader-one",
      "reader-two-secret"
    ),
    class = "rill_capture_credential_conflict"
  )
})

testthat::test_that("the HTTP endpoint authenticates and reports replays", {
  store <- rill_store(list(demo_mode = TRUE))
  store_ensure_reader(store, "reader")
  base_calls <- 0L
  base_handler <- function(request) {
    base_calls <<- base_calls + 1L
    list(status = 299L, headers = list(), body = "base")
  }
  handler <- capture_http_handler(
    base_handler,
    store,
    list(actor_id = "reader", capture_token = "test-secret")
  )

  unauthorized <- handler(capture_test_request(
    capture_test_payload(),
    token = "wrong-secret"
  ))
  created <- handler(capture_test_request(capture_test_payload()))
  replayed <- handler(capture_test_request(capture_test_payload()))
  conflict <- handler(capture_test_request(capture_test_payload(
    markdown = "Different evidence."
  )))
  preflight <- handler(capture_test_request(
    capture_test_payload(),
    method = "OPTIONS"
  ))
  passthrough <- handler(capture_test_request(
    capture_test_payload(),
    path = "/"
  ))

  created_body <- jsonlite::fromJSON(created$body)
  replayed_body <- jsonlite::fromJSON(replayed$body)
  testthat::expect_identical(unauthorized$status, 401L)
  testthat::expect_identical(created$status, 201L)
  testthat::expect_identical(created_body$status, "created")
  testthat::expect_identical(replayed$status, 200L)
  testthat::expect_identical(replayed_body$status, "replayed")
  testthat::expect_identical(
    replayed_body$document_id,
    created_body$document_id
  )
  testthat::expect_identical(conflict$status, 409L)
  testthat::expect_identical(preflight$status, 204L)
  testthat::expect_identical(preflight$body, raw())
  testthat::expect_identical(passthrough$status, 299L)
  testthat::expect_identical(base_calls, 1L)
})

testthat::test_that("invalid capture input returns a client error", {
  store <- rill_store(list(demo_mode = TRUE))
  store_ensure_reader(store, "reader")
  handler <- capture_http_handler(
    \(request) NULL,
    store,
    list(actor_id = "reader", capture_token = "test-secret")
  )
  payload <- capture_test_payload(source_url = "http://127.0.0.1/private")

  response <- handler(capture_test_request(payload))

  testthat::expect_identical(response$status, 422L)
  testthat::expect_match(
    jsonlite::fromJSON(response$body)$error,
    "public HTTP or HTTPS URL"
  )
})

testthat::test_that("a request can't make Rill open an address or a file", {
  planted <- withr::local_tempfile(
    lines = jsonlite::toJSON(capture_test_payload(), auto_unbox = TRUE),
    fileext = ".json"
  )
  testthat::expect_error(
    capture_request_body(capture_test_request(planted)),
    class = "rill_capture_invalid"
  )
})

testthat::test_that("the HTTP endpoint denies a disabled Reader", {
  store <- rill_store(list(demo_mode = TRUE))
  store_ensure_reader(store, "reader")
  store_disable_reader(
    store,
    "reader",
    responsible_id = "operator:james",
    reason = "access revoked"
  )
  handler <- capture_http_handler(
    \(request) NULL,
    store,
    list(actor_id = "reader", capture_token = "test-secret")
  )
  response <- handler(capture_test_request(capture_test_payload()))

  testthat::expect_identical(response$status, 403L)
  testthat::expect_identical(
    jsonlite::fromJSON(response$body)$error,
    "Capture is disabled for this Reader."
  )
})

testthat::test_that("removing the configured token disables capture", {
  store <- rill_store(list(demo_mode = TRUE))
  store_ensure_reader(store, "reader")
  store_set_capture_credential(store, "reader", "persisted-secret")
  handler <- capture_http_handler(
    \(request) NULL,
    store,
    list(actor_id = "reader", capture_token = "")
  )

  response <- handler(capture_test_request(
    capture_test_payload(),
    token = "persisted-secret"
  ))

  testthat::expect_identical(response$status, 404L)
})
