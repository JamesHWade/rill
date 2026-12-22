testthat::test_that("a search query is words, phrases, and exclusions", {
  parsed <- function(query) {
    terms <- parse_search_query(query)
    vapply(
      terms,
      function(term) {
        paste0(
          if (term$exclude) "not ",
          paste(term$words, collapse = "+"),
          if (term$prefix) "*"
        )
      },
      character(1)
    )
  }

  testthat::expect_identical(parsed("Shiny modules"), c("shiny*", "modules*"))
  testthat::expect_identical(
    parsed('"open source" -Java'),
    c("open+source", "not java*")
  )
  testthat::expect_identical(parsed('"open sou'), "open+sou*")
  testthat::expect_identical(
    parsed("node.js C++ \u201cCaf\u00e9\u201d"),
    c("node+js", "c", "cafe")
  )
  testthat::expect_identical(parsed("-java"), character())
  testthat::expect_identical(parsed(" ... "), character())
  testthat::expect_identical(parsed(NULL), character())
  testthat::expect_identical(parsed(strrep("a ", 500L)), rep("a", 100L))
})

testthat::test_that("both stores find the same stories", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    add <- function(id, title, content = NA_character_) {
      add_library_story(
        store,
        id,
        title = title,
        summary = NA_character_,
        feed_content = content
      )
    }
    add("modules", "Shiny modules at scale")
    add("node", "A tour of Node.js", "<p>For R&nbsp;users who like C++.</p>")
    add("cafe", "Caf\u00c9s of \u201cLisbon\u201d\u2014a guide")
    add("markup", "Plain", '<p class="shinyapp">Open <b>source</b> code</p>')
    found <- function(query, ...) {
      ids <- store_list_entries(
        store,
        "reader",
        view = "all",
        search = query,
        ...
      )$entry_id
      sort(intersect(ids, c("modules", "node", "cafe", "markup")))
    }

    testthat::expect_identical(found("shin"), "modules")
    testthat::expect_identical(found("SHINY scale"), "modules")
    testthat::expect_identical(found("odules"), character())
    testthat::expect_identical(found("node.js"), "node")
    testthat::expect_identical(found("js.node"), character())
    testthat::expect_identical(found("c++"), "node")
    testthat::expect_identical(found("nbsp"), character())
    testthat::expect_identical(found("cafes lisbon guide"), "cafe")
    testthat::expect_identical(found('"open source"'), "markup")
    testthat::expect_identical(found('"source open"'), character())
    testthat::expect_identical(found("a -node"), "cafe")
    testthat::expect_identical(found("shiny' | node & !("), character())
    testthat::expect_identical(
      found("shiny", feed_id = "elsewhere"),
      character()
    )
    testthat::expect_length(found(""), 4L)

    store_queue_mark_read(store, "reader", "modules")
    testthat::expect_identical(
      store_list_entries(
        store,
        "reader",
        view = "unread",
        search = "shiny"
      )$entry_id,
      character()
    )
  }
})

testthat::test_that("search reads the copy a Reader sees and no one else's", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    store_ensure_reader(store, "other")
    story <- add_library_story(store, "paywalled", title = "A paywalled story")
    entry <- store_get_entry(store, "reader", story)
    store_subscribe_feed(store, "other", entry$feed_id)
    capture_document(
      store,
      capture_test_payload(
        source_url = entry$url,
        canonical_url = entry$url,
        markdown = "Only the subscriber's copy mentions *marmalade*."
      ),
      "other"
    )
    found <- function(reader, query) {
      store_list_entries(store, reader, view = "all", search = query)$entry_id
    }

    testthat::expect_identical(found("other", "marmalade"), story)
    testthat::expect_identical(found("reader", "marmalade"), character())
    testthat::expect_identical(
      found("other", "paywalled -marmalade"),
      character()
    )
    testthat::expect_identical(found("reader", "paywalled -marmalade"), story)

    terms <- parse_search_query("marmalade")
    testthat::expect_identical(
      store_search_snippets(store, "other", story, terms)[[1L]],
      c("Only the subscriber's copy mentions ", "marmalade", " .")
    )
    testthat::expect_length(
      store_search_snippets(store, "reader", story, terms),
      0L
    )
  }
})

testthat::test_that("search skips copies that a later Capture replaced", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    add_copy <- function(url, markdown) {
      capture_document(
        store,
        capture_test_payload(
          source_url = url,
          canonical_url = url,
          capture_id = rill_id("capture", url, markdown),
          markdown = markdown
        ),
        "reader"
      )$entry_id
    }
    story <- add_library_story(store, "corrected", title = "A corrected story")
    followed <- store_get_entry(store, "reader", story)$url
    for (url in c(followed, "https://elsewhere.example/essay")) {
      add_copy(url, "It first said *marmalade*.")
      entry_id <- add_copy(url, "It now says *quince*.")
      found <- function(query) {
        ids <- store_list_entries(
          store,
          "reader",
          view = "all",
          search = query
        )$entry_id
        intersect(ids, entry_id)
      }
      testthat::expect_identical(found("quince"), entry_id)
      testthat::expect_identical(found("marmalade"), character())
      testthat::expect_identical(found("quince -marmalade"), entry_id)
    }
  }
})

testthat::test_that("a snippet shows the words around the first match", {
  text <- paste(
    strrep("Before it. ", 30L),
    "## Heading\n\nSee [the caf\u00e9 guide](https://example.org/hidden)",
    "and <em>other</em> cafeterias.",
    strrep("After it. ", 30L)
  )
  snippet <- search_snippet(text, parse_search_query("cafe -hidden"))

  testthat::expect_identical(snippet[c(2L, 4L)], c("caf\u00e9", "cafeterias"))
  testthat::expect_match(snippet[[1L]], "^\u2026.*Heading See the $")
  testthat::expect_match(snippet[[3L]], "^ guide and other $")
  testthat::expect_match(snippet[[5L]], "it.\u2026$")
  testthat::expect_lt(nchar(paste(snippet, collapse = "")), 170L)
  testthat::expect_null(search_snippet(text, parse_search_query("absent")))
  testthat::expect_null(search_snippet(NA, parse_search_query("cafe")))
  testthat::expect_identical(
    search_snippet(
      "| Key | Action |\n|:---|---:|\n| J | Next |\n",
      parse_search_query("key")
    ),
    c("", "Key", " Action J Next")
  )
  testthat::expect_identical(
    as.character(search_marks_ui(c("a ", "<b>", " c"))),
    "a <mark>&lt;b&gt;</mark> c"
  )
})

testthat::test_that("each search looks for a story's snippet once", {
  store <- local_orientation_backend_store("memory", "reader")
  ids <- c(
    add_library_story(store, "a", title = "Otters", summary = "River life"),
    add_library_story(store, "b", title = "Rivers", summary = "Otters swim")
  )
  rows <- store_list_entries(store, "reader", view = "all", search = "otter")
  rows <- rows[match(ids, rows$entry_id), ]
  looked_for <- list()
  read_snippets <- store_search_snippets
  testthat::local_mocked_bindings(
    store_search_snippets = function(store, reader_id, entry_ids, terms) {
      looked_for[[length(looked_for) + 1L]] <<- entry_ids
      read_snippets(store, reader_id, entry_ids, terms)
    }
  )
  find_matches <- search_match_finder(store, "reader")

  match <- find_matches(rows[1L, ], "otter")
  testthat::expect_identical(match(rows[1L, ])$title, c("", "Otters", ""))
  testthat::expect_null(match(rows[1L, ])$snippet)
  match <- find_matches(rows, "otter")
  testthat::expect_identical(match(rows[2L, ])$title, "Rivers")
  testthat::expect_identical(
    match(rows[2L, ])$snippet,
    c("", "Otters", " swim")
  )
  testthat::expect_identical(looked_for, list("a", "b"))

  match <- find_matches(rows, "river")
  testthat::expect_identical(match(rows[2L, ])$title, c("", "Rivers", ""))
  testthat::expect_null(match(rows[2L, ])$snippet)
  testthat::expect_identical(looked_for[[3L]], ids)
  testthat::expect_null(find_matches(rows, NULL)(rows[1L, ]))
})

testthat::test_that("the search status says how many stories match and where", {
  status <- function(...) {
    ui <- search_status_ui("otter", ...)
    testthat::expect_identical(ui$attribs[["data-search"]], "otter")
    ui$children[[1L]]
  }

  testthat::expect_identical(
    status(0L, FALSE, "all"),
    "No matches in all stories"
  )
  testthat::expect_identical(
    status(1L, FALSE, "unread"),
    "1 match in all stories"
  )
  testthat::expect_identical(
    status(150L, TRUE, "week", "R Weekly"),
    "More than 150 matches in This week \u00b7 R Weekly"
  )
})
