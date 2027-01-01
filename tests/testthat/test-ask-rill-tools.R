testthat::test_that("Ask Rill finds, reads and cites other stories", {
  for (backend in c("memory", "postgres")) {
    test <- local_research(backend)
    found <- test$research$search("high tide")
    testthat::expect_match(found, "[2] \"Story 2\"", fixed = TRUE)
    testthat::expect_match(found, "unread", fixed = TRUE)
    testthat::expect_match(found, "High tide is at noon", fixed = TRUE)
    testthat::expect_no_match(found, "Story 3")

    # A snippet isn't enough to cite.
    testthat::expect_match(
      test$evidence$cite("High tide is at noon."),
      "Not in anything you have read"
    )
    testthat::expect_match(test$research$read(2L), "waits for high tide")
    testthat::expect_identical(
      test$evidence$cite("High tide is at noon."),
      "Quotation 1: [^1]"
    )
    testthat::expect_identical(
      test$evidence$passages()[[1L]]$source$entry_id,
      "story-2"
    )

    # Looking doesn't count as reading.
    rows <- store_list_entries(test$store, "reader-1", view = "unread")
    testthat::expect_contains(rows$entry_id, "story-2")
  }
})

testthat::test_that("an answer keeps the stories it quotes within reach", {
  config <- ask_rill_test_config()
  config$actor_id <- "reader-1"
  fakes <- local_fake_reader_agents()
  for (backend in c("memory", "postgres")) {
    store <- local_research(backend)$store
    allow_test_questions(store, config)
    story <- \(id) store_get_document(store, "reader-1", id)
    quoted <- story("story-2")
    other <- story("story-3")
    asked <- ask_rill(
      store,
      config,
      "reader-1",
      "session",
      story("story-1"),
      "When is high tide?",
      "key"
    )
    fakes$latest()$evidence$open(quoted, quoted$markdown)
    fakes$latest()$cite("High tide is at noon.")
    fakes$latest()$say("At noon. [^1]")
    fakes$latest()$end()
    wait_until(asked$live$ended)
    for (feed in store_list_feeds(store, "reader-1")$feed_id) {
      store_unsubscribe_feed(store, "reader-1", feed)
    }

    readable <- function(document, reader_id = "reader-1") {
      id <- document$document_id
      c(
        store_get_document_by_id(store, reader_id, id)$entry_id,
        store_get_entry_for_document_pin(store, reader_id, id)$entry_id
      )
    }
    testthat::expect_null(store_get_entry(store, "reader-1", "story-2"))
    testthat::expect_identical(readable(quoted), c("story-2", "story-2"))
    testthat::expect_null(readable(other))
    store_ensure_reader(store, "reader-2")
    testthat::expect_null(readable(quoted, "reader-2"))
  }
})

testthat::test_that("a search falls back to stories with some of the words", {
  for (backend in c("memory", "postgres")) {
    research <- local_research(backend)$research
    found <- research$search("sourdough and tide timetables")
    testthat::expect_match(found, "No story has every word")
    testthat::expect_match(found, "Story 2.*Story 3|Story 3.*Story 2")
    testthat::expect_match(research$search("zeppelin"), "No stories found")
    testthat::expect_match(research$search("", "starred"), "No stories found")
    testthat::expect_match(research$search("", "unread"), "Story 3")
  }
})

testthat::test_that("the fallback ranks only stories in the view", {
  for (backend in c("memory", "postgres")) {
    store <- local_research(backend)$store
    found <- function(view) {
      query <- "sourdough and tide timetables"
      library_matches(store, "reader-1", query, view, limit = 1L)$rows$entry_id
    }
    first <- found("all")
    other <- setdiff(c("story-2", "story-3"), first)
    store_set_entry_flag(store, "reader-1", other, "starred", TRUE)
    testthat::expect_identical(found("all"), first)
    testthat::expect_identical(found("starred"), other)
    testthat::expect_length(found("saved"), 0L)
  }
})

testthat::test_that("today is the Reader's today", {
  asked <- character()
  testthat::local_mocked_bindings(
    entry_view_window = function(view, now = NULL, timezone = Sys.timezone()) {
      if (identical(view, "today")) {
        asked <<- c(asked, timezone)
      }
      list(since = NULL, before = NULL)
    }
  )
  test <- local_research()
  research <- ask_rill_research(
    test$store,
    "reader-1",
    list(agent_web = TRUE),
    test$document,
    test$evidence,
    timezone = "Pacific/Auckland"
  )
  research$search("sourdough and tide timetables", "today")
  testthat::expect_identical(unique(asked), "Pacific/Auckland")
  testthat::expect_gt(length(asked), 1L)
})

testthat::test_that("Rill's own numbers don't back up a claim", {
  test <- local_research()
  test$research$search("tide")
  testthat::local_mocked_bindings(
    research_parts = \(...) c("High tide is at noon.", paste("Part", 2:7))
  )
  page <- test$research$read(2L)
  testthat::expect_match(page, "Part 1 of 7")
  learn_from_chunk(
    test$evidence,
    ellmer::ContentToolResult(
      page,
      request = ellmer::ContentToolRequest("1", "read_story")
    )
  )
  test$evidence$cite("High tide is at noon.")
  checked <- function(claim) {
    answer_checked_text(
      claim,
      test$evidence$passages(),
      test$evidence$basis()
    )
  }
  testthat::expect_match(
    checked("It carries 7 passengers. [^1]"),
    "Number not in the source"
  )
  testthat::expect_no_match(checked("I found 2 stories."), "not in the source")
})

testthat::test_that("a story without a canonical address still shows its own", {
  test <- local_research()
  test$research$search("tide")
  testthat::expect_identical(
    store_get_document(test$store, "reader-1", "story-2")$canonical_url,
    NA_character_
  )
  testthat::expect_match(
    test$research$read(2L),
    "URL: https://example.com/2",
    fixed = TRUE
  )
})

testthat::test_that("the model can only open what Rill showed it", {
  test <- local_research()
  for (number in list(2L, 0L, "story-2", NA, NULL)) {
    testthat::expect_match(test$research$read(number), "no story with that")
  }
  testthat::expect_match(test$research$read(1L), "takes 24 minutes")
  testthat::expect_match(test$research$read(1L, 2L), "only 1 parts")
})

testthat::test_that("a long story comes in parts that lose nothing", {
  text <- paste(
    c(
      vapply(1:200, \(n) paste("Paragraph", n, strrep("word ", 20)), ""),
      "```r\nif (x) {\n\n\n  y\n}\n```",
      strrep("\u00e9", 5000)
    ),
    collapse = "\n\n"
  )
  parts <- research_parts(text, 4000L)
  testthat::expect_all_true(nchar(parts, type = "bytes") <= 4000L)
  testthat::expect_identical(paste(parts, collapse = ""), text)
  testthat::expect_identical(research_parts("Short.", 4000L), "Short.")

  test <- local_research()
  testthat::local_mocked_bindings(
    research_parts = \(...) c("The ferry takes 24 minutes.", "The rest.")
  )
  testthat::expect_match(
    test$research$read(1L),
    "Part 1 of 2. Call read_story with number 1 and part 2",
    fixed = TRUE
  )
})

testthat::test_that("highlights come with their notes, and can be cited", {
  test <- local_research()
  tides <- store_get_document(test$store, "reader-1", "story-2")
  highlight_save(
    test$store,
    "reader-1",
    "mark",
    tides$document_id,
    "High tide is at noon.",
    note = "Check in summer, 40 minutes early: https://tides.example/now"
  )
  found <- test$research$highlights("summer")
  testthat::expect_match(found, "Passage: High tide is at noon.", fixed = TRUE)
  testthat::expect_match(found, "The Reader's note: Check in summer")
  testthat::expect_identical(
    test$evidence$cite("High tide is at noon."),
    "Quotation 1: [^1]"
  )
  testthat::expect_identical(
    test$evidence$knows("https://tides.example/now"),
    TRUE
  )
  testthat::expect_match(
    answer_checked_text(
      "High tide lasts 40 minutes. [^1]",
      test$evidence$passages(),
      test$evidence$basis()
    ),
    "Number not in the source"
  )
  testthat::expect_match(test$research$highlights("zeppelin"), "No highlights")

  # Each copy is read once, however many passages it has.
  highlight_save(
    test$store,
    "reader-1",
    "another-mark",
    tides$document_id,
    "The ferry waits for high tide in winter."
  )
  read <- character()
  copy <- store_get_document_by_id
  testthat::local_mocked_bindings(
    store_get_document_by_id = function(store, reader_id, document_id) {
      read <<- c(read, document_id)
      copy(store, reader_id, document_id)
    }
  )
  found <- test$research$highlights("")
  testthat::expect_match(found, "waits for high tide")
  testthat::expect_identical(read, tides$document_id)
})

testthat::test_that("only a link that Rill has seen can be opened", {
  test <- local_research()
  pages <- local_test_pages(list(
    "https://example.com/plan" = list(
      title = "The plan",
      markdown = "The quay needs a battery. See [more](https://example.com/more)."
    )
  ))
  testthat::expect_match(
    test$research$open("https://evil.example/?q=a+private+note"),
    "only a link from a story"
  )
  testthat::expect_match(
    test$research$open("https://example.com/more"),
    "only a link from a story"
  )
  testthat::expect_identical(pages$urls, character())

  page <- settled(test$research$open("https://example.com/plan"))
  testthat::expect_match(page, "The quay needs a battery")
  test$evidence$cite("The quay needs a battery.")
  testthat::expect_identical(
    test$evidence$passages()[[1L]]$source,
    list(title = "The plan", url = "https://example.com/plan")
  )
  testthat::expect_match(
    settled(test$research$open("https://example.com/more")),
    "couldn't reach this page"
  )
})

testthat::test_that("a link to a saved story opens Rill's copy", {
  test <- local_research()
  pages <- local_test_pages(list())
  test$evidence$learn("https://example.com/2")
  testthat::expect_match(
    test$research$open("https://example.com/2"),
    "High tide is at noon"
  )
  testthat::expect_identical(pages$urls, character())
})

testthat::test_that("one answer can open only a few links", {
  test <- local_research()
  pages <- local_test_pages(list())
  urls <- paste0("https://example.org/", seq_len(research_link_limit() + 1L))
  test$evidence$learn(urls)
  for (url in urls) {
    last <- test$research$open(url)
  }
  testthat::expect_match(last, "enough links")
  testthat::expect_length(pages$urls, research_link_limit())
})

testthat::test_that("the tools only read, and the web can be turned off", {
  chat <- \() {
    ellmer::chat_openai(credentials = \() "test-key", model = "gpt-5.4")
  }
  agent <- function(config, chat) {
    test <- local_research(config = config)
    rill_reader_agent(
      document = test$document,
      reader_id = "reader-1",
      session_id = "session-1",
      chat = chat,
      evidence = test$evidence,
      research = test$research
    )
  }
  names_of <- \(agent) names(rill_agent_chat_call(agent, "get_tools"))
  library_tools <- c(
    "cite_passages",
    "search_library",
    "read_story",
    "search_highlights"
  )

  on <- agent(list(), chat())
  testthat::expect_setequal(
    names_of(on),
    c(library_tools, "open_link", "web_search")
  )
  for (tool in rill_agent_chat_call(on, "get_tools")) {
    testthat::expect_identical(tool@annotations$read_only_hint, TRUE)
    testthat::expect_identical(
      check_agent_tool(
        on$permissions,
        tool@name,
        context = list(tool_annotations = tool@annotations)
      ),
      "allow"
    )
  }

  off <- agent(list(agent_web = FALSE), chat())
  testthat::expect_setequal(names_of(off), library_tools)
  testthat::expect_no_match(
    rill_agent_chat_call(off, "get_system_prompt"),
    "web_search|open_link"
  )

  # A service that imitates OpenAI may have no web search.
  local <- agent(
    list(),
    ellmer::chat_openai_compatible(
      base_url = "http://127.0.0.1:9/v1",
      name = "Local",
      credentials = \() "test-key",
      model = "home-model"
    )
  )
  testthat::expect_setequal(names_of(local), c(library_tools, "open_link"))
})

testthat::test_that("OpenAI's web search makes no live requests", {
  tool <- research_web_search(
    ellmer::chat_openai(credentials = \() "test-key", model = "gpt-5.4")
  )
  testthat::expect_identical(tool@json$external_web_access, FALSE)
})

testthat::test_that("the Reader hears what Rill is doing", {
  research <- local_research()$research
  doing <- function(name, ...) {
    research_activity(
      ellmer::ContentToolRequest("1", name, list(...)),
      research
    )
  }
  testthat::expect_identical(
    c(
      doing("search_library", query = "high tide"),
      doing("search_library", view = "unread"),
      doing("read_story", number = 1L),
      doing("open_link", url = "https://www.example.com/plan"),
      research_activity(ellmer::ContentText("The"))
    ),
    c(
      "Searching your Library for \u201chigh tide\u201d\u2026",
      "Looking through your Library\u2026",
      "Reading \u201cThe ferry\u201d\u2026",
      "Opening example.com\u2026",
      ""
    )
  )
  testthat::expect_null(research_activity(ellmer::ContentText(" ")))
  testthat::expect_null(doing("something_new"))
})
