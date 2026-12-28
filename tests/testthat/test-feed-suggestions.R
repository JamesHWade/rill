testthat::test_that("a link's site is its host without the parts that vary", {
  testthat::expect_identical(
    site_host(c(
      "https://www.Example.com/a?b=https://other.com",
      "http://user@notes.example.com:8080/",
      "https://example.com.#top",
      "mailto:reader@example.com",
      "https://localhost/",
      NA
    )),
    c("example.com", "notes.example.com", "example.com", NA, NA, NA)
  )
  testthat::expect_identical(
    same_site(
      c("example.com", "blog.example.com", "badexample.com", "a.org"),
      c("example.com", "news.a.org", NA)
    ),
    c(TRUE, TRUE, FALSE, TRUE)
  )
})

testthat::test_that("a page is known by its path and what names it", {
  pages <- \(...) link_pages(c(...))$page
  testthat::expect_length(
    unique(pages(
      "https://press.example/?p=123",
      "https://press.example?utm_source=a&p=123#comments",
      "HTTPS://press.example/?p=123&amp;from=b",
      "https://press.example/?ref=c&#038;p=123"
    )),
    1L
  )
  testthat::expect_length(
    unique(pages(
      "https://press.example/",
      "https://press.example/?p=123",
      "https://press.example/?p=456",
      "https://press.example/story.php?ID=456",
      "https://press.example/story.php"
    )),
    5L
  )
  testthat::expect_identical(
    link_pages("https://press.example/a.png?id=1")$path,
    "/a.png"
  )
  testthat::expect_identical(nrow(link_pages(character())), 0L)
})

testthat::test_that("suggested sites are ones a Reader's stories keep linking to", {
  link <- function(story, ..., feed = "one") {
    data.frame(
      entry_id = story,
      feed_id = feed,
      title = paste("Story", story),
      story_url = paste0("https://mine.example/", story),
      url = c(...)
    )
  }
  links <- rbind(
    link(
      "a",
      "https://often.example/first?utm_source=a",
      "https://often.example/about",
      "https://sponsor.example/offer?from=a",
      "https://once.example/1",
      "https://once.example/2",
      "https://pictures.example/a.png?id=1",
      "https://queried.example/?p=123&utm_source=a",
      "https://followed.example/a",
      "https://one.substack.com/p/a",
      "https://substack.com/a",
      "https://en.wikipedia.org/wiki/A",
      "https://www.mine.example/a"
    ),
    link(
      "b",
      "https://www.often.example/second/",
      "https://widely.example/1",
      "https://sponsor.example/offer/?from=b",
      "https://pictures.example/b.png?id=2",
      "https://queried.example/?p=456&utm_source=b",
      "https://blog.followed.example/b",
      "https://one.substack.com/p/b",
      "https://substack.com/b",
      "https://en.wikipedia.org/wiki/B",
      "https://mine.example/b"
    ),
    link("c", "https://widely.example/2", feed = "two")
  )

  sites <- sites_to_follow(links, c("followed.example", "substack.com", NA))
  testthat::expect_identical(
    sites$host,
    c(
      "widely.example",
      "often.example",
      "one.substack.com",
      "queried.example"
    )
  )
  testthat::expect_identical(sites$titles[[2L]], c("Story a", "Story b"))
  testthat::expect_identical(nrow(sites_to_follow(links, limit = 1L)), 1L)
  testthat::expect_identical(nrow(sites_to_follow(links[0L, ])), 0L)
})

testthat::test_that("the reason names the stories", {
  testthat::expect_snapshot(writeLines(c(
    suggested_site_reason(c("One", NA)),
    suggested_site_reason(c("One", "Two", "Three", "Four"))
  )))
})

testthat::test_that("links count in copies that keep their Feed's HTML", {
  local_three_feed_demo()
  entries <- sample_rill_data()$entries[1:2, ]
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    for (index in 1:2) {
      entry <- as.list(entries[index, ])
      entry$feed_content <- paste0(
        "<p>See <a class=\"out\" title=\"Go\" href=\"https://notes.example/",
        index,
        "?a=1&amp;b=2\">this <em>note</em></a>.</p>",
        "<p><img src=\"https://pictures.example/a.png\"></p>"
      )
      document <- document_fallback(entry)
      testthat::expect_match(document$markdown, "<a [^>]*href=")
      store_save_document(store, document)
      store_mark_opened(store, "reader", entry$entry_id)
    }
    testthat::expect_setequal(
      sub("[?].*", "", store_opened_links(store, "reader")$url),
      paste0("https://notes.example/", 1:2)
    )
    testthat::expect_identical(
      suggested_sites(store, "reader")$host,
      "notes.example"
    )
  }
})

testthat::test_that("suggestions come from what this Reader opened", {
  local_three_feed_demo()
  entries <- sample_rill_data()$entries
  ids <- entries$entry_id[1:4]
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "other")
    save_linking_documents(store, ids)
    hosts <- \(reader = "reader") suggested_sites(store, reader)$host
    testthat::expect_length(hosts(), 0L)

    store_mark_opened(store, "reader", ids[[1L]])
    testthat::expect_length(hosts(), 0L)
    store_set_entry_flag(store, "reader", ids[[2L]], "starred", TRUE)
    testthat::expect_identical(hosts(), "notes.example")
    testthat::expect_length(hosts("other"), 0L)

    links <- store_opened_links(store, "reader")
    testthat::expect_setequal(links$entry_id, ids[1:2])
    testthat::expect_setequal(
      links$url,
      c(
        paste0("https://notes.example/", ids[1:2]),
        "https://aside.example/x"
      )
    )
    later <- store_opened_links(store, "reader", Sys.time() + 200 * 86400)
    testthat::expect_setequal(later$entry_id, ids[[2L]])

    store_settle_site(store, "reader", "notes.example")
    store_settle_site(store, "reader", "notes.example")
    testthat::expect_identical(
      store_list_settled_sites(store, "reader"),
      "notes.example"
    )
    testthat::expect_length(store_list_settled_sites(store, "other"), 0L)
    testthat::expect_length(hosts(), 0L)
    store_settle_site(store, "reader", "notes.example", FALSE)
    testthat::expect_identical(hosts(), "notes.example")
  }
})

testthat::test_that("the Reader adds or turns down a site in place", {
  local_three_feed_demo()
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  ids <- store$memory$entries$entry_id[1:2]
  save_linking_documents(store, ids)
  lapply(ids, \(id) store_mark_opened(store, config$actor_id, id))
  workers <- local_feed_search_workers()
  site <- "notes.example"

  # Reading an output waits for a running search, so nothing here does.
  later::with_temp_loop(shiny::testServer(rill_server(config, store), {
    session$setInputs(manage_feeds = 0L)
    session$setInputs(manage_feeds = 1L)
    shown <- \() as.character(output$feed_suggestions$html)
    choose <- function(action, ids = site) {
      session$setInputs(suggested_sites = NULL)
      session$setInputs(suggested_sites = list(action = action, ids = ids))
    }
    testthat::expect_match(shown(), "Linked from 2 stories", fixed = TRUE)

    choose("dismiss")
    testthat::expect_match(shown(), "won't suggest this site", fixed = TRUE)
    testthat::expect_identical(
      suggested_sites(store, actor_id)$host,
      character()
    )
    choose("undo")
    testthat::expect_match(shown(), "Linked from 2 stories", fixed = TRUE)

    # Rill contacts a site only when the Reader asks, and only one on the list.
    testthat::expect_length(workers(), 0L)
    choose("add", "elsewhere.example")
    testthat::expect_length(workers(), 0L)
    choose("add")
    testthat::expect_identical(workers()[[1L]]$address, site)
    testthat::expect_identical(feed_search$typed(), site)
    choose("add")
    testthat::expect_length(workers(), 1L)
    testthat::expect_match(status_text(), "still looking")

    # The Feed can be on another host than the site that offered it.
    workers()[[1L]]$answer(
      published_feed("1", feed_url = "https://feeds.example/notes.xml")
    )
    wait_until(\() identical(status_kind(), "success"), session)
    testthat::expect_match(shown(), "Added to your Library", fixed = TRUE)

    session$setInputs(manage_feeds = 2L)
    testthat::expect_null(output$feed_suggestions)
  }))
})
