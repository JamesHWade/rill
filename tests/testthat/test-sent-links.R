testthat::test_that("a link waits in Unread without a Document", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    unread <- store_count_unread(store, "reader")
    sent <- send_link(
      store,
      "reader",
      "https://example.net/essay?id=7&utm_source=phone#top"
    )

    entry <- store_get_entry(store, "reader", sent$entry_id)
    testthat::expect_identical(sent$created, TRUE)
    testthat::expect_identical(
      entry$url,
      "https://example.net/essay?id=7&utm_source=phone"
    )
    testthat::expect_identical(
      entry$canonical_url,
      "https://example.net/essay?id=7"
    )
    testthat::expect_identical(entry$title, "example.net/essay")
    testthat::expect_identical(entry$feed_title, "Local captures")
    testthat::expect_equal(store_count_unread(store, "reader"), unread + 1L)
    feeds <- store_list_feeds(store, "reader")
    captures <- feeds[feeds$source_kind == "capture", ]
    testthat::expect_equal(captures$entry_count, 1L)
    testthat::expect_equal(captures$unread_count, 1L)
    testthat::expect_equal(sum(feeds$unread_count), unread + 1L)
    testthat::expect_null(store_get_document(store, "reader", sent$entry_id))
    testthat::expect_null(store_get_entry(store, "other", sent$entry_id))
    testthat::expect_null(store_get_sent_link(store, "other", sent$entry_id))
  }
})

testthat::test_that("a page that's in the Library already isn't added again", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    story <- store_list_entries(store, "reader", view = "all")[1L, ]
    known <- send_link(store, "reader", paste0(story$url, "?utm_medium=mail"))
    testthat::expect_identical(known$created, FALSE)
    testthat::expect_identical(known$entry_id, story$entry_id)

    first <- send_link(store, "reader", "https://example.net/essay")
    again <- send_link(store, "reader", "https://example.net/essay/?fbclid=x")
    testthat::expect_identical(again$created, FALSE)
    testthat::expect_identical(again$entry_id, first$entry_id)

    theirs <- send_link(store, "other", "https://example.net/essay")
    testthat::expect_identical(theirs$created, TRUE)
    testthat::expect_disjoint(theirs$entry_id, first$entry_id)
  }
})

testthat::test_that("a link finds a story whose address has tracking", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    feed_story <- function(id, url) {
      story <- store_list_entries(store, "reader", view = "all")[1L, ]
      story[c("entry_id", "external_id", "url")] <- list(id, id, url)
      story$canonical_url <- NA_character_
      store_upsert_entries(store, story[names(empty_entries())])
    }
    feed_story("rss", "https://example.net/post/?id=7&utm_source=rss")
    feed_story("part", "https://example.net/changes?utm_source=rss#v2")
    sent <- \(url) send_link(store, "reader", url)$entry_id

    testthat::expect_identical(sent("https://example.net/post?id=7"), "rss")
    testthat::expect_disjoint(sent("https://example.net/post?id=8"), "rss")
    testthat::expect_disjoint(sent("https://example.net/changes"), "part")
  }
})

testthat::test_that("only public web addresses can be sent", {
  store <- sent_link_test_store("memory")
  for (url in c(
    "http://192.168.1.4/",
    "http://localhost:7455/",
    "ftp://a.b/",
    "https://reader:secret@example.net/",
    paste0("https://example.net/", strrep("a", 4096L))
  )) {
    testthat::expect_error(
      send_link(store, "reader", url),
      class = "rill_capture_invalid"
    )
  }
})

testthat::test_that("addresses lose only tracking", {
  testthat::expect_identical(
    without_tracking(
      "https://a.example/p?id=1&utm_source=x&UTM_Medium=y&b=%2F"
    ),
    "https://a.example/p?id=1&b=%2F"
  )
  testthat::expect_identical(
    without_tracking("https://a.example/p?gclid=1"),
    "https://a.example/p"
  )
  testthat::expect_identical(
    without_tracking("https://a.example/p?utmost=1&v"),
    "https://a.example/p?utmost=1&v"
  )
  testthat::expect_identical(
    without_tracking("https://a.example/p?gclid=1#part?gclid=1"),
    "https://a.example/p#part?gclid=1"
  )
})

testthat::test_that("one process at a time fetches a link, up to five times", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://example.net/essay")
    now <- Sys.time() + 1
    claim <- function(...) {
      store_claim_sent_link(store, "reader", sent$entry_id, ...)
    }
    due <- function(now) {
      vapply(store_due_sent_links(store, now = now), `[[`, "", "entry_id")
    }

    link <- claim(now = now)
    testthat::expect_identical(link$url, "https://example.net/essay")
    testthat::expect_identical(sent_link_state(link, now), "fetching")
    testthat::expect_null(claim(now = now))
    testthat::expect_null(claim(retry = TRUE, now = now))
    # A process that died gives the link up in the end.
    testthat::expect_identical(due(now + sent_link_lease + 1), sent$entry_id)

    for (attempt in 2:sent_link_attempts) {
      testthat::expect_identical(
        store_fail_sent_link(
          store,
          link,
          "unreachable",
          again = TRUE,
          now = now
        )$merged,
        FALSE
      )
      waiting <- store_get_sent_link(store, "reader", sent$entry_id)
      testthat::expect_identical(sent_link_state(waiting, now), "waiting")
      testthat::expect_length(due(now), 0L)
      now <- now + sent_link_pause + 1
      link <- claim(now = now)
      testthat::expect_equal(link$attempts, attempt)
    }
    store_fail_sent_link(store, link, "unreachable", again = TRUE, now = now)
    stopped <- store_get_sent_link(store, "reader", sent$entry_id)
    testthat::expect_identical(sent_link_state(stopped, now), "stopped")
    testthat::expect_length(due(now + 1e6), 0L)

    retried <- claim(retry = TRUE, now = now)
    testthat::expect_equal(retried$attempts, 1L)
  }
})

testthat::test_that("a failure that won't pass waits for the Reader", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://example.net/paper.pdf")
    link <- claim_test_link(store, sent$entry_id)
    store_fail_sent_link(store, link, "file", title = "paper.pdf")

    failed <- store_get_sent_link(store, "reader", sent$entry_id)
    testthat::expect_identical(sent_link_state(failed), "stopped")
    testthat::expect_identical(failed$reason, "file")
    testthat::expect_identical(
      store_get_entry(store, "reader", sent$entry_id)$title,
      "paper.pdf"
    )
    # An attempt that lost its claim changes nothing.
    testthat::expect_null(store_fail_sent_link(store, link, "unreachable"))
  }
})

testthat::test_that("a link becomes a Capture when its text arrives", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://sho.rt/a")
    link <- claim_test_link(store, sent$entry_id)
    filled <- store_fill_sent_link(
      store,
      link,
      sent_link_page("https://example.net/essay")
    )

    entry <- store_get_entry(store, "reader", sent$entry_id)
    document <- store_get_document(store, "reader", sent$entry_id)
    testthat::expect_identical(filled$entry_id, sent$entry_id)
    testthat::expect_identical(entry$title, "Why reading still matters")
    testthat::expect_identical(entry$url, "https://sho.rt/a")
    testthat::expect_identical(document$acquisition_method, "link_capture")
    testthat::expect_identical(document$source_url, "https://example.net/essay")
    testthat::expect_null(store_get_sent_link(store, "reader", sent$entry_id))
    for (url in c("https://sho.rt/a", "https://example.net/essay")) {
      testthat::expect_identical(
        send_link(store, "reader", url)[c("created", "entry_id")],
        list(created = FALSE, entry_id = sent$entry_id)
      )
    }
    # A second fetch of the same link has nothing left to fill.
    testthat::expect_null(store_fill_sent_link(
      store,
      link,
      sent_link_page("https://example.net/essay")
    ))
  }
})

testthat::test_that("sending a saved link again leaves its Capture alone", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    for (canonical in c(
      "https://example.net/essay",
      "https://example.net/b/1"
    )) {
      address <- sub("net/", "net/long/", canonical)
      sent <- send_link(store, "reader", paste0(address, "?utm_source=phone"))
      fill_sent_link(
        store,
        sent$entry_id,
        paste0(address, "?utm_source=phone"),
        canonical_url = if (endsWith(canonical, "essay")) canonical
      )
      saved <- store_get_entry(store, "reader", sent$entry_id)
      testthat::expect_no_match(saved$canonical_url, "utm_source")

      again <- send_link(store, "reader", address)
      testthat::expect_identical(again$created, FALSE)
      testthat::expect_identical(again$entry_id, sent$entry_id)
      testthat::expect_identical(
        store_get_entry(store, "reader", sent$entry_id),
        saved
      )
      testthat::expect_null(store_get_sent_link(store, "reader", sent$entry_id))
    }
  }
})

testthat::test_that("a link deleted during its fetch stays deleted", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://example.net/essay")
    link <- claim_test_link(store, sent$entry_id)
    testthat::expect_identical(
      store_delete_sent_link(store, "reader", sent$entry_id),
      TRUE
    )
    testthat::expect_null(store_fill_sent_link(
      store,
      link,
      sent_link_page("https://example.net/essay")
    ))
    testthat::expect_identical(stored_entry_count(store, sent$entry_id), 0L)
  }
})

testthat::test_that("deleting a link leaves a story whose text arrived first", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://example.net/essay")
    store_set_entry_flag(store, "reader", sent$entry_id, "starred", TRUE)
    fill_sent_link(store, sent$entry_id, "https://example.net/essay")
    testthat::expect_identical(
      store_delete_sent_link(store, "reader", sent$entry_id),
      FALSE
    )
    testthat::expect_identical(
      store_get_entry(store, "reader", sent$entry_id)$starred,
      TRUE
    )
  }
})

testthat::test_that("a link can't be deleted while its page is being saved", {
  store <- sent_link_test_store("postgres")
  sent <- send_link(store, "reader", "https://example.net/essay")
  another_tab <- local_impatient_store(store)
  deleted <- NULL
  save <- save_capture
  testthat::local_mocked_bindings(save_capture = function(...) {
    deleted <<- tryCatch(
      store_delete_sent_link(another_tab, "reader", sent$entry_id),
      error = conditionMessage
    )
    save(...)
  })
  fill_sent_link(store, sent$entry_id, "https://example.net/essay")

  testthat::expect_match(deleted, "lock timeout")
  testthat::expect_identical(
    store_get_document(store, "reader", sent$entry_id)$title,
    "Why reading still matters"
  )
})

testthat::test_that("a link that waited its turn gets the whole lease", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://example.net/essay")
    now <- Sys.time() + 1
    link <- store_claim_sent_link(store, "reader", sent$entry_id, now = now)
    later <- now + sent_link_lease + 1
    testthat::expect_identical(
      store_renew_sent_link(store, link, now = later),
      TRUE
    )
    testthat::expect_length(store_due_sent_links(store, now = later), 0L)

    # Once another process has the link, this one leaves it alone.
    after <- later + sent_link_lease + 1
    store_claim_sent_link(store, "reader", sent$entry_id, now = after)
    testthat::expect_identical(
      store_renew_sent_link(store, link, now = after),
      FALSE
    )
  }
})

testthat::test_that("a page saved from the browser fills in the link", {
  # What was sent, and where the browser was when it saved the page.
  addresses <- list(
    c("https://example.net/a?utm_source=x", "https://example.net/a"),
    c(
      "https://example.net/b?utm_source=x",
      "https://example.net/b?utm_source=y"
    ),
    c("https://example.net/c/", "https://example.net/c"),
    c("https://example.net/d", "https://example.net/d/?fbclid=y"),
    c("https://example.net/e/?p=731", "https://example.net/e?p=731")
  )
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    for (address in addresses) {
      sent <- send_link(store, "reader", address[[1L]])
      saved <- capture_document(
        store,
        capture_test_payload(
          capture_id = address[[2L]],
          source_url = address[[2L]],
          canonical_url = address[[2L]]
        ),
        "reader"
      )
      testthat::expect_identical(saved$entry_id, sent$entry_id)
      testthat::expect_null(store_get_sent_link(store, "reader", sent$entry_id))
      testthat::expect_identical(
        store_get_entry(store, "reader", sent$entry_id)$title,
        "A locally captured document"
      )
    }
  }
})

testthat::test_that("saving a link's page from the browser can end in a known story", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    story <- store_list_entries(store, "reader", view = "all")[1L, ]
    address <- sub("://", "://www.", story$url, fixed = TRUE)
    sent <- send_link(store, "reader", address)
    testthat::expect_identical(sent$created, TRUE)
    store_set_entry_flag(store, "reader", sent$entry_id, "starred", TRUE)
    saved <- capture_document(
      store,
      capture_test_payload(source_url = address, canonical_url = story$url),
      "reader"
    )

    testthat::expect_identical(saved$entry_id, story$entry_id)
    testthat::expect_identical(stored_entry_count(store, sent$entry_id), 0L)
    testthat::expect_identical(
      store_get_document(store, "reader", story$entry_id)$document_id,
      saved$document_id
    )
    testthat::expect_identical(
      store_get_entry(store, "reader", story$entry_id)$starred,
      TRUE
    )
  }
})

testthat::test_that("a link that leads to a known story gives way to it", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    story <- store_list_entries(store, "reader", view = "all")[1L, ]
    sent <- send_link(store, "reader", "https://sho.rt/b")
    store_set_entry_flag(store, "reader", sent$entry_id, "starred", TRUE)
    link <- claim_test_link(store, sent$entry_id)
    filled <- store_fill_sent_link(store, link, sent_link_page(story$url))

    testthat::expect_identical(filled$merged, TRUE)
    testthat::expect_identical(filled$entry_id, story$entry_id)
    testthat::expect_identical(stored_entry_count(store, sent$entry_id), 0L)
    testthat::expect_identical(
      store_get_entry(store, "reader", story$entry_id)$starred,
      TRUE
    )
  }
})

testthat::test_that("a link that leads to another link brings it the text", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    page <- "https://example.net/essay"
    waiting <- send_link(store, "reader", page)
    link <- claim_test_link(store, waiting$entry_id)
    store_fail_sent_link(store, link, "unreachable")
    short <- send_link(store, "reader", "https://sho.rt/c")
    filled <- fill_sent_link(store, short$entry_id, page)

    testthat::expect_identical(filled$merged, TRUE)
    testthat::expect_identical(filled$entry_id, waiting$entry_id)
    testthat::expect_identical(stored_entry_count(store, short$entry_id), 0L)
    testthat::expect_identical(
      store_get_document(store, "reader", waiting$entry_id)$source_url,
      page
    )
    testthat::expect_null(
      store_get_sent_link(store, "reader", waiting$entry_id)
    )
  }
})

testthat::test_that("a link that failed still brings its text to another", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    page <- "https://example.net/essay"
    short <- send_link(store, "reader", "https://sho.rt/g")
    link <- claim_test_link(store, short$entry_id)
    other <- send_link(store, "reader", page)
    store_fail_sent_link(store, link, "blocked", url = page)

    link <- store_claim_sent_link(
      store,
      "reader",
      short$entry_id,
      retry = TRUE
    )
    filled <- store_fill_sent_link(store, link, sent_link_page(page))
    testthat::expect_identical(filled$entry_id, other$entry_id)
    testthat::expect_identical(filled$merged, TRUE)
    testthat::expect_identical(stored_entry_count(store, short$entry_id), 0L)
  }
})

testthat::test_that("a link stays when its page can't be saved", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    page <- "https://example.net/essay"
    other <- send_link(store, "reader", page)
    short <- send_link(store, "reader", "https://sho.rt/h")
    link <- claim_test_link(store, short$entry_id)
    testthat::with_mocked_bindings(
      testthat::expect_error(
        store_fill_sent_link(store, link, sent_link_page(page)),
        class = "rill_test_full"
      ),
      store_save_document = function(...) {
        cli::cli_abort("No room.", class = "rill_test_full")
      }
    )
    testthat::expect_identical(stored_entry_count(store, short$entry_id), 1L)
    testthat::expect_identical(
      store_get_sent_link(store, "reader", short$entry_id)$token,
      link$token
    )
  }
})

testthat::test_that("nobody claims a link while its failure is recorded", {
  store <- sent_link_test_store("postgres")
  sent <- send_link(store, "reader", "https://example.net/essay")
  link <- claim_test_link(store, sent$entry_id)
  another_process <- local_impatient_store(store)
  claimed <- NULL
  describe <- store_describe_sent_link
  testthat::local_mocked_bindings(store_describe_sent_link = function(...) {
    claimed <<- tryCatch(
      store_claim_sent_link(
        another_process,
        "reader",
        sent$entry_id,
        now = Sys.time() + 2 * sent_link_lease
      ),
      error = conditionMessage
    )
    describe(...)
  })
  store_fail_sent_link(store, link, "busy", again = TRUE)
  testthat::expect_match(claimed, "lock timeout")
})

testthat::test_that("a link without text remembers where it led", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    page <- "https://example.net/essay"
    sent <- send_link(store, "reader", "https://sho.rt/d")
    fail <- function(entry_id, url) {
      link <- claim_test_link(store, entry_id)
      store_fail_sent_link(store, link, "blocked", url = url)
    }
    failed <- fail(sent$entry_id, paste0(page, "?utm_source=sho.rt"))
    testthat::expect_identical(
      failed,
      list(entry_id = sent$entry_id, merged = FALSE)
    )
    entry <- store_get_entry(store, "reader", sent$entry_id)
    testthat::expect_identical(entry$url, "https://sho.rt/d")
    testthat::expect_identical(entry$canonical_url, page)

    # Another link that ends there might be a different story.
    other <- send_link(store, "reader", "https://sho.rt/e")
    testthat::expect_identical(fail(other$entry_id, page)$merged, FALSE)
    store_delete_sent_link(store, "reader", other$entry_id)

    saved <- capture_document(
      store,
      capture_test_payload(source_url = page, canonical_url = page),
      "reader"
    )
    testthat::expect_identical(saved$entry_id, sent$entry_id)

    # Now the page has its text, so a link to it has nothing to add.
    late <- send_link(store, "reader", "https://sho.rt/f")
    testthat::expect_identical(
      fail(late$entry_id, page),
      list(entry_id = sent$entry_id, merged = TRUE)
    )
    testthat::expect_identical(stored_entry_count(store, late$entry_id), 0L)
  }
})

testthat::test_that("a link without text never gets a shared copy", {
  read <- character()
  testthat::local_mocked_bindings(
    document_from_defuddle = function(entry, config) {
      read <<- c(read, entry$url)
      stop("Not in this test.")
    }
  )
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    sent <- send_link(store, "reader", "https://example.net/essay")
    entry <- store_get_entry(store, "reader", sent$entry_id)
    testthat::expect_null(reading_document(store, "reader", entry))
    prepare_orientation_documents(store, "reader")
    prepare_today_documents(store, list(actor_id = "reader"))
    testthat::expect_null(public_reading_document(store, sent$entry_id))

    store_delete_sent_link(store, "reader", sent$entry_id)
    testthat::expect_identical(stored_entry_count(store, sent$entry_id), 0L)
  }
  testthat::expect_disjoint(read, "https://example.net/essay")
})

testthat::test_that("Readers who capture pages can't read each other's copies", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    send_link(store, "other", "https://example.net/theirs")
    sent <- send_link(store, "reader", "https://example.net/essay")
    entry <- store_get_entry(store, "reader", sent$entry_id)
    shared <- document_fallback(entry, reason = "a-mistake")
    store_save_document(store, shared)

    testthat::expect_null(
      store_get_document_by_id(store, "other", shared$document_id)
    )
    testthat::expect_error(
      store_select_document(store, "other", shared$document_id),
      class = "rill_document_forbidden"
    )
  }
})

testthat::test_that("Ask Rill says when a saved link has no text", {
  test <- local_research()
  sent <- send_link(
    test$store,
    "reader-1",
    "https://example.net/tides",
    title = "Tide tables for sailors"
  )
  testthat::expect_match(
    test$research$search("tables for sailors"),
    "Tide tables for sailors"
  )
  testthat::expect_match(test$research$read(2L), "doesn't have its text")
})

testthat::test_that("adding a previewed page fills in its link", {
  store <- sent_link_test_store("memory")
  url <- "https://example.net/essay"
  sent <- send_link(store, "reader", url)
  copy <- link_preview_copy(
    list(url = url, title = "Why reading still matters"),
    "Because it does.",
    captured_at = "2027-01-02T15:00:00Z"
  )
  added <- link_preview_add(store, "reader", url, copy, "from")
  testthat::expect_identical(added$entry_id, sent$entry_id)
  testthat::expect_identical(
    store_get_document(store, "reader", sent$entry_id)$markdown,
    "Because it does."
  )
  testthat::expect_null(store_get_sent_link(store, "reader", sent$entry_id))
})

testthat::test_that("a link gives way when its preview ends in a known story", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    story <- store_list_entries(store, "reader", view = "all")[1L, ]
    url <- "https://sho.rt/b"
    sent <- send_link(store, "reader", url)
    store_set_entry_flag(store, "reader", sent$entry_id, "saved", TRUE)
    copy <- link_preview_copy(
      list(url = story$url, title = story$title),
      "Because it does."
    )
    added <- link_preview_add(store, "reader", url, copy, "from")

    testthat::expect_identical(
      added,
      list(entry_id = story$entry_id, created = FALSE)
    )
    testthat::expect_identical(stored_entry_count(store, sent$entry_id), 0L)
    testthat::expect_identical(
      store_get_entry(store, "reader", story$entry_id)$saved,
      TRUE
    )
  }
})

testthat::test_that("Add to Library leaves a copy that Chrome saves first", {
  store <- sent_link_test_store("postgres")
  url <- "https://example.net/essay"
  send_link(store, "reader", url)
  chrome <- local_impatient_store(store)
  copy <- link_preview_copy(
    list(url = url, title = "Why reading still matters"),
    "Because it does.",
    captured_at = "2027-01-02T15:00:00Z"
  )
  saved <- NULL
  save <- save_capture
  testthat::local_mocked_bindings(save_capture = function(...) {
    saved <<- tryCatch(
      lock_captures(chrome, "reader"),
      error = conditionMessage
    )
    save(...)
  })
  link_preview_add(store, "reader", url, copy, "from")
  testthat::expect_match(saved, "lock timeout")
})

testthat::test_that("a device that sends a link gets an answer it can show", {
  for (backend in c("memory", "postgres")) {
    store <- sent_link_test_store(backend)
    asked <- character()
    links <- list(request = function(reader_id, entry_id) {
      asked <<- c(asked, reader_id, entry_id)
    })
    handler <- capture_http_handler(
      \(request) "the app",
      store,
      list(actor_id = "reader", capture_token = "test-secret"),
      links
    )
    send <- function(payload, ...) {
      answer <- handler(capture_test_request(
        payload,
        path = link_endpoint_path,
        ...
      ))
      list(
        status = answer$status,
        body = jsonlite::fromJSON(answer$body)
      )
    }

    first <- send(list(url = "https://example.net/essay", title = "An essay"))
    testthat::expect_identical(first$status, 201L)
    testthat::expect_identical(first$body$message, "Saved to Rill")
    # Whoever holds the token can't read the Library, titles included.
    testthat::expect_named(first$body, c("status", "message", "entry_id"))
    testthat::expect_identical(
      store_get_entry(store, "reader", first$body$entry_id)$title,
      "An essay"
    )
    testthat::expect_identical(asked, c("reader", first$body$entry_id))

    again <- send(list(url = "https://example.net/essay"))
    testthat::expect_identical(again$status, 200L)
    testthat::expect_identical(again$body$message, "Already in your Library")
    testthat::expect_identical(again$body$entry_id, first$body$entry_id)
    testthat::expect_length(asked, 2L)

    refused <- \(payload, ...) {
      answer <- send(payload, ...)
      paste(answer$status, answer$body$error)
    }
    testthat::expect_identical(
      c(
        refused(list(url = "http://192.168.1.1/admin")),
        refused(list(url = "", title = "Only text")),
        refused(list(title = "No address"))
      ),
      c(
        "422 Rill can save only public web addresses.",
        "422 There's no link to save.",
        "422 There's no link to save."
      )
    )
    testthat::expect_identical(
      c(
        send("[1]")$status,
        send(list(url = "https://example.net/2"), token = "wrong")$status,
        send("url=https://example.net/2", content_type = "text/plain")$status
      ),
      c(422L, 401L, 415L)
    )
    testthat::expect_length(asked, 2L)

    untitled <- "https://example.net/untitled"
    sent <- send(list(url = untitled, title = untitled))
    testthat::expect_identical(
      store_get_entry(store, "reader", sent$body$entry_id)$title,
      "example.net/untitled"
    )
  }
})
