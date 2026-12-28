testthat::test_that("a quotation is found as the story shows it", {
  story <- evidence_text(paste(
    "# Big news",
    "The **quick** brown [fox](https://example.com/a_b) said \u201cit\u2019s",
    "snake_case \u2014 really\u2026\u201d and\nleft.",
    "- One\n- Two `x[1] <- 2`",
    sep = "\n\n"
  ))
  found <- list(
    # Copied from the Markdown.
    "The **quick** brown [fox](https://example.com/a_b) said" = "The quick brown fox said",
    # Copied from the page, across a line break.
    "and\n\nleft." = "and left.",
    # Retyped with plain punctuation.
    "\"it's snake_case - really...\"" = "\u201cit\u2019s snake_case \u2014 really\u2026\u201d",
    "Two x[1] <- 2" = "Two x[1] <- 2"
  )
  testthat::expect_identical(
    lapply(rlang::set_names(names(found)), evidence_passage, story),
    found
  )
  for (missing in c("The quick ... left", "the quick brown fox", "slow", " ")) {
    testthat::expect_null(evidence_passage(missing, story))
  }
})

testthat::test_that("a passage keeps words apart as the page does", {
  story <- evidence_text(
    "<p>They are not<br>able to <b>pro</b>ceed.</p><ul><li>One</li><li>Two</li></ul>"
  )
  testthat::expect_identical(story, "They are not able to proceed. One Two")
})

testthat::test_that("the agent gets a marker for each quotation in the story", {
  evidence <- answer_evidence(list(markdown = "Water is wet. Fire is hot."))
  tool <- cite_passages_tool(evidence)

  testthat::expect_snapshot(
    cat(tool(c(
      "Fire is hot.",
      "Fire is cold.",
      "Water is wet.",
      strrep("Fire is hot. ", 60L)
    )))
  )
  new_quote <- tool("Fire is hot")
  repeated <- tool("Water is wet.")
  testthat::expect_match(new_quote, "[^3]", fixed = TRUE)
  testthat::expect_match(repeated, "[^2]", fixed = TRUE)
  testthat::expect_identical(
    evidence$lookups(),
    c(requested = 6L, matched = 4L)
  )
  testthat::expect_identical(
    cited_evidence("Hot [^1], or \"hot\" [^3].", evidence$passages()),
    list(
      list(id = 1L, quote = "Fire is hot.", start = 15L, end = 26L),
      list(id = 3L, quote = "Fire is hot", start = 15L, end = 25L)
    )
  )
})

testthat::test_that("markers open their passage in the chat", {
  passages <- list(list(id = 1L, quote = "It's \"<b>\" & *new*."))
  testthat::expect_snapshot(
    cat(answer_markdown("Old. **Rill** is new. [^1] Ask [^2].", passages))
  )
  # Code keeps its brackets, and a footnote list repeats nothing.
  testthat::expect_identical(
    answer_markdown("`x[1]` works.\n\n[^1]: A passage.\n", list()),
    "`x[1]` works.\n\n"
  )
})

testthat::test_that("ellmer hands passages to the model just as Rill wrote them", {
  withr::local_options(lifecycle_verbosity = "error")
  document <- sample_rill_data()$documents[[1L]]
  story <- evidence_text(document$markdown)
  quote <- substr(story, 1L, 80L)
  evidence <- answer_evidence(document)
  chat <- ellmer::chat_openai_compatible(
    base_url = "https://provider.example/v1",
    name = "Example",
    model = "gpt-test",
    credentials = \() "test-key"
  )
  agent <- rill_reader_agent(
    document = document,
    reader_id = "reader-1",
    session_id = "session-1",
    chat = chat$clone(deep = TRUE)
  )
  identity <- rill_agent_runtime_identity(agent, "openai_compatible/other")
  testthat::expect_identical(identity$model, "gpt-test")
  testthat::expect_identical(identity$data_destination, "Example")

  chat$register_tool(cite_passages_tool(evidence))
  reply <- function(message) {
    httr2::response_json(
      body = list(
        choices = list(list(index = 0L, message = message)),
        usage = list(prompt_tokens = 10L, completion_tokens = 10L)
      )
    )
  }
  arguments <- jsonlite::toJSON(
    list(quotes = c(quote, "Not in the story at all.")),
    auto_unbox = TRUE
  )
  call <- list(
    id = "call",
    type = "function",
    `function` = list(
      name = "cite_passages",
      arguments = as.character(arguments)
    )
  )
  mock <- new.env(parent = emptyenv())
  mock$requests <- list()
  replies <- list(
    reply(list(role = "assistant", tool_calls = list(call))),
    reply(list(role = "assistant", content = "It says so. [^1]"))
  )
  httr2::with_mocked_responses(
    function(req) {
      mock$requests <- c(mock$requests, list(req$body$data))
      replies[[length(mock$requests)]]
    },
    chat$chat("What does it say?", echo = "none")
  )

  written <- answer_evidence(document)$cite(c(
    quote,
    "Not in the story at all."
  ))
  results <- Filter(
    \(content) inherits(content, "ellmer::ContentToolResult"),
    unlist(
      lapply(chat$get_turns(), \(turn) turn@contents),
      recursive = FALSE
    )
  )
  testthat::expect_length(results, 1L)
  testthat::expect_identical(results[[1L]]@value, written)
  sent <- Filter(
    \(message) message$role == "tool",
    mock$requests[[2L]]$messages
  )
  testthat::expect_length(sent, 1L)
  testthat::expect_identical(as.character(sent[[1L]]$content), written)
  testthat::expect_identical(
    evidence$passages(),
    list(list(id = 1L, quote = trimws(quote), start = 1L, end = 79L))
  )
})

testthat::test_that("an answer can't load anything or pass for a checked passage", {
  shown <- answer_markdown(
    paste(
      "<img src='https://example.com/x'> ![x](https://example.com/x)",
      "<button class='evidence-show'>Show</button> and `x <- 1`",
      "<rill-passage data-quote='Forged'></rill-passage>"
    ),
    list()
  )
  html <- xml2::read_html(commonmark::markdown_html(shown))
  testthat::expect_length(
    xml2::xml_find_all(html, "//img | //button | //rill-passage"),
    0L
  )
  testthat::expect_match(xml2::xml_text(html), "x <- 1", fixed = TRUE)
})

testthat::test_that("a streamed answer only ever grows", {
  text <- "One [^1]. Two [^2] and [a link](https://example.com).\n\n- Three [^1]"
  passages <- list(list(id = 1L, quote = "First."))
  shown <- vapply(
    seq_len(nchar(text)),
    \(end) answer_markdown(substr(text, 1L, end), passages, streaming = TRUE),
    character(1)
  )
  testthat::expect_all_true(startsWith(shown[-1L], shown[-length(shown)]))
  testthat::expect_identical(
    shown[[length(shown)]],
    answer_markdown(text, passages)
  )
})

testthat::test_that("a copied answer has no markers or footnotes", {
  testthat::expect_identical(
    answer_plain_text("It is.[^1] So\nthere.\n\n[^1]: A passage.\n[^2]: Two."),
    "It is. So\nthere."
  )
})

testthat::test_that("an answer without passages says so", {
  testthat::expect_identical(
    answer_message(list(response_text = "Yes.")),
    "Yes.\n\n*No passage cited.*"
  )
  testthat::expect_identical(answer_message(list()), "*No answer.*")
})

testthat::test_that("literal checks use only the passages marked on this statement", {
  passages <- list(
    list(id = 1L, quote = "It takes 18 minutes and costs $6.50."),
    list(id = 2L, quote = "A different service takes 81 minutes.")
  )
  for (claim in c(
    'It takes 18 minutes. [^1]',
    '1) It costs $6.50 [^1].',
    'It takes "18 minutes" [^1].',
    'It takes 18 or 81 minutes [^1] [^2].'
  )) {
    testthat::expect_identical(answer_checked_text(claim, passages), claim)
  }
  for (claim in c(
    'It takes 81 minutes. [^1]',
    'It takes 8 minutes [^1].',
    'It costs $6 [^1].',
    '“It takes 81 minutes” [^1].',
    '“81 minutes and costs $6.50” [^1] [^2].',
    'It takes 18 minutes [^1] [^9].',
    'My reading is that demand rose 18% [^1].'
  )) {
    testthat::expect_identical(
      answer_checked_text(claim, passages),
      answer_unavailable()
    )
  }
})

testthat::test_that("a value and its unit must occur together in a cited passage", {
  passages <- list(
    list(id = 1L, quote = "It carries 120 people and crosses in 18 minutes."),
    list(id = 2L, quote = "It runs 12 hours and travels 8 km.")
  )
  for (claim in c(
    "It takes 120 minutes. [^1]",
    "It takes **120** minutes. [^1]",
    "It carries 18 people. [^1]",
    "It has an 18-hour crossing. [^1] [^2]",
    "It travels 8 miles. [^2]",
    "It travels 18 km. [^1] [^2]"
  )) {
    testthat::expect_identical(
      answer_checked_text(claim, passages),
      answer_unavailable()
    )
  }
  for (claim in c(
    "It carries 120 people. [^1]",
    "An 18-minute crossing. [^1]",
    "It takes 18 min. [^1]",
    "It takes **18** minutes. [^1]",
    "It travels 8 kilometers in 18 minutes. [^1] [^2]"
  )) {
    testthat::expect_identical(answer_checked_text(claim, passages), claim)
  }
})

testthat::test_that("one citation covers a complete multi-sentence quotation", {
  passages <- list(list(
    id = 1L,
    quote = "It takes 18 minutes. Tickets cost $6.50."
  ))
  for (claim in c(
    'The story says "It takes 18 minutes. Tickets cost $6.50." [^1]',
    'The story says “It takes 18 minutes.\nTickets cost $6.50.” [^1]'
  )) {
    text <- paste(claim, "Ask at the dock.")
    testthat::expect_identical(answer_checked_text(text, passages), text)
    testthat::expect_identical(
      answer_claim(answer_plain_text(claim)),
      answer_unwrap(answer_plain_text(claim))
    )
    testthat::expect_identical(
      answer_checked_text(sub("18", "81", text), passages),
      paste(answer_unavailable(), "Ask at the dock.")
    )
  }
})

testthat::test_that("in a mixed answer, each statement stands on its own", {
  text <- paste(
    "The story says it opened. [^1] [^2] Tickets cost $6.50.",
    "My reading is that this helps [^2].",
    "This copy doesn't give a closing date.",
    "You marked one passage. Your note says \u201cgo early\u201d.",
    "It closes in May. [^9]\n\n- Kids pay half.\n- Doors open at 8 [^1]."
  )
  passages <- list(list(id = 1L, quote = "One"), list(id = 2L, quote = "Two"))
  shown <- answer_markdown(text, passages, show_gaps = TRUE)
  testthat::expect_match(
    shown,
    "Tickets cost $6.50. *[No passage cited]*",
    fixed = TRUE
  )
  testthat::expect_match(
    shown,
    "Kids pay half. *[No passage cited]*\n- Doors",
    fixed = TRUE
  )
  testthat::expect_match(shown, 'label="Passage for this interpretation"')
  testthat::expect_match(shown, 'grounded-span="My reading is that this helps"')
  testthat::expect_match(
    shown,
    "It closes in May. **[Passage unavailable]**",
    fixed = TRUE
  )
  testthat::expect_length(gregexpr("No passage cited", shown)[[1L]], 2L)
  testthat::expect_length(gregexpr("<shiny-aside ", shown)[[1L]], 4L)
  last <- answer_markdown("A point. [^1] [^2]", passages, show_gaps = TRUE)
  testthat::expect_no_match(last, "No passage cited")
  testthat::expect_length(
    gregexpr('grounded-span="A point&#46;"', last)[[1L]],
    2L
  )
  testthat::expect_no_match(
    answer_markdown(text, NULL, streaming = TRUE),
    "No passage cited|shiny-aside"
  )
})

testthat::test_that("closing emphasis cannot hide the next uncited claim", {
  passages <- list(list(id = 1L, quote = "May"))
  for (cited in c(
    "**It opens in May. [^1]**",
    "_It opens in May. [^1]_",
    "“It opens in May. [^1]”",
    "It opens in May. **[^1]**",
    "It opens in May. [^1] [^1]"
  )) {
    shown <- answer_markdown(
      paste(cited, "Tickets cost $6."),
      passages,
      show_gaps = TRUE
    )
    testthat::expect_match(
      shown,
      "Tickets cost $6. *[No passage cited]*",
      fixed = TRUE
    )
    gaps <- regmatches(shown, gregexpr("No passage cited", shown))
    testthat::expect_length(gaps[[1L]], 1L)
  }
})

testthat::test_that("a soft wrap keeps the whole cited sentence together", {
  text <- paste(
    "The story says it opens\r\nin May. [^1]",
    "My reading is that\nit opens early.\n[^1]",
    "Uncited paragraph\n\nNext paragraph [^1]",
    "- Uncited item\n- Cited item [^1]",
    "Another claim.\nA different one [^1]",
    sep = "\n\n"
  )
  passages <- list(list(id = 1L, quote = "May"))
  shown <- answer_markdown(text, passages, show_gaps = TRUE)
  testthat::expect_match(
    shown,
    'grounded-span="The story says it opens in May&#46;"',
    fixed = TRUE
  )
  testthat::expect_match(shown, 'label="Passage for this interpretation"')
  testthat::expect_length(gregexpr("No passage cited", shown)[[1L]], 3L)
  for (gap in c("Uncited paragraph", "Uncited item", "Another claim.")) {
    testthat::expect_match(
      shown,
      paste(gap, "*[No passage cited]*"),
      fixed = TRUE
    )
  }
})

testthat::test_that("citations require one visible location in the supplied copy", {
  evidence <- answer_evidence(list(
    markdown = "Café 🌍 **water**. More water. Banana."
  ))
  testthat::expect_no_match(
    evidence$cite(c("water", "ana")),
    "[^",
    fixed = TRUE
  )
  testthat::expect_match(evidence$cite("More water."), "[^1]", fixed = TRUE)
  testthat::expect_identical(
    evidence$passages(),
    list(
      list(id = 1L, quote = "More water.", start = 15L, end = 25L)
    )
  )

  testthat::local_mocked_bindings(rill_agent_document_max_bytes = \() 20L)
  evidence <- answer_evidence(list(
    markdown = "Visible. Again. Some more. Again. Outside."
  ))
  testthat::expect_no_match(
    evidence$cite(c("Outside.", "Again.")),
    "[^",
    fixed = TRUE
  )
  testthat::expect_match(evidence$cite("Visible."), "[^1]", fixed = TRUE)
})

testthat::test_that("replay checks the pinned copy, offsets and terminal result", {
  doc <- sample_rill_data()$documents[[1L]]
  tool <- answer_evidence(doc)
  tool$cite("Rill is a feed reader.")
  run <- list(
    pinned_inputs = list(
      document_id = doc$document_id,
      document_content_hash = doc$content_hash,
      document_record_hash = doc$record_hash,
      policy_version = question_policy_version()
    ),
    status = "completed",
    terminal_reason = "complete",
    response_text = "A reader [^1]. Invented [^20].",
    evidence = tool$passages()
  )
  shown <- answer_message(run, doc)
  testthat::expect_match(shown, "data-document-id=", fixed = TRUE)
  testthat::expect_match(shown, "[Passage unavailable]", fixed = TRUE)
  testthat::expect_match(shown, "demo story", fixed = TRUE)
  old <- run
  old$response_text <- "It costs $81. [^1]"
  replay <- verified_answer(old, doc)
  testthat::expect_identical(replay$response_text, answer_unavailable())
  testthat::expect_null(replay$evidence)
  testthat::expect_no_match(as.character(copy_answer_ui(replay)), "81")
  testthat::expect_no_match(answer_message(old, doc), "costs|rill-passage")
  testthat::expect_identical(old$response_text, "It costs $81. [^1]")
  for (name in c("document_id", "content_hash", "record_hash", "markdown")) {
    other <- doc
    other[[name]] <- "replacement"
    testthat::expect_length(verified_passages(run, other), 0L)
  }
  testthat::expect_length(verified_passages(run, NULL), 0L)
  for (reason in c("max_tokens", "cancelled", "request_limit")) {
    partial <- run
    partial$terminal_reason <- reason
    testthat::expect_length(verified_passages(partial, doc), 0L)
  }
  run$evidence[[1L]]$end <- 9999999L
  testthat::expect_no_match(answer_message(run, doc), "rill-passage")
})

testthat::test_that("a citation survives a fresh PostgreSQL connection for its Reader", {
  open_store <- local_reader_recovery_database()
  store <- open_store()
  store_apply_schema(store, "reader-one")
  store_ensure_reader(store, "reader-one")
  store_ensure_reader(store, "reader-two")
  sample <- sample_rill_data()
  document <- sample$documents[[1L]]
  entry <- sample$entries[sample$entries$entry_id == document$entry_id, ]
  store_upsert_feed(
    store,
    as.list(sample$feeds[sample$feeds$feed_id == entry$feed_id, ])
  )
  store_upsert_entries(store, entry)
  store_save_document(store, document)
  tool <- answer_evidence(document)
  tool$cite("Rill is a feed reader.")
  run <- store_begin_agent_run(
    store,
    "reader-one",
    "question",
    "citation",
    list(
      document_id = document$document_id,
      document_record_hash = document$record_hash,
      document_content_hash = document$content_hash,
      policy_version = question_policy_version()
    ),
    "test",
    60
  )
  store_finish_agent_run(
    store,
    "reader-one",
    run$run_id,
    "test",
    "completed",
    terminal_reason = "complete",
    response_text = "A reader [^1].",
    evidence = tool$passages()
  )
  rill_store_close(store)
  fresh <- open_store()
  saved <- store_get_agent_run(fresh, "reader-one", run$run_id)
  original <- store_get_document_by_id(
    fresh,
    "reader-one",
    document$document_id
  )
  testthat::expect_match(answer_message(saved, original), "data-document-id=")
  testthat::expect_null(store_get_agent_run(fresh, "reader-two", run$run_id))
  testthat::expect_null(store_get_document_by_id(
    fresh,
    "reader-two",
    document$document_id
  ))
})

testthat::test_that("plain text keeps gaps beside uncited statements in a mixed answer", {
  text <- paste(
    "The story says it opens in May. [^1]",
    "It costs $15.",
    "My reading is that it opens early.",
    "This story does not mention a discount."
  )
  run <- list(
    response_text = text,
    evidence = list(list(id = 1L, quote = "May"))
  )
  expected <- paste(
    "The story says it opens in May.",
    "It costs $15. [No passage cited]",
    "My reading is that it opens early.",
    "This story does not mention a discount."
  )
  testthat::expect_identical(answer_reuse_text(run), expected)
  testthat::expect_identical(
    copy_answer_ui(run)$attribs[["data-answer"]],
    expected
  )
  run$pinned_inputs <- list(
    question = strrep("q", question_history_max_bytes() - nchar(text))
  )
  testthat::expect_length(question_history(list(run), run$pinned_inputs), 0L)
})

testthat::test_that("a citation cannot reverse the meaning of its passage", {
  cited <- function(text, quote) {
    answer_checked_text(text, list(list(id = 1L, quote = quote)))
  }
  positive <- "The ferry carries bicycles."
  negative <- "The ferry does not carry bicycles."
  for (claim in c(
    "The ferry does not carry bicycles. [^1]",
    "The ferry does **not** carry bicycles [^1].",
    "The story says it doesn\u2019t carry bicycles. [^1]",
    "The ferry never carries bicycles. [^1]",
    "No bicycles are carried. [^1]",
    "The ferry carries no bicycles. [^1]"
  )) {
    testthat::expect_identical(cited(claim, positive), answer_unavailable())
  }
  for (quote in c(
    negative,
    "The ferry doesn't carry bicycles.",
    "No bicycles are allowed.",
    "The ferry cannot carry bicycles. It carries cars."
  )) {
    testthat::expect_identical(
      cited(paste(positive, "[^1]"), quote),
      answer_unavailable()
    )
  }
  testthat::expect_identical(
    cited(paste(negative, "[^1]"), paste(positive, "It does not carry cars.")),
    answer_unavailable()
  )
  testthat::expect_identical(
    cited(paste(negative, "[^1]"), paste(negative, "It carries cars.")),
    paste(negative, "[^1]")
  )
  testthat::expect_identical(
    answer_checked_text(
      paste(negative, "[^1] [^2]"),
      list(list(id = 1L, quote = positive), list(id = 2L, quote = "No cars."))
    ),
    answer_unavailable()
  )
  text <- "The story says it doesn't carry bicycles. [^1]"
  testthat::expect_identical(cited(text, negative), text)
  text <- "The story says no new date is set. [^1]"
  testthat::expect_identical(
    cited(text, "The council has not set a new date."),
    text
  )
  text <- "The ferry carries bicycles. [^1]"
  testthat::expect_identical(
    cited(text, paste(positive, "It does not carry cars.")),
    text
  )
  testthat::expect_identical(
    cited(text, "Bicycles ride on the ferry. There is no parking."),
    text
  )
  testthat::expect_identical(
    cited(text, "Cars ride on the ferry. No bicycles are allowed."),
    answer_unavailable()
  )
  testthat::expect_identical(
    cited(paste(positive, "[^1]", negative, "[^1]"), positive),
    paste(positive, "[^1]", answer_unavailable())
  )
})

testthat::test_that("introduced quotations keep their exact clause in a mixed passage", {
  passages <- list(list(
    id = 1L,
    quote = "The ferry does not carry bicycles. It carries cars."
  ))
  for (answer in c(
    'The story says "The ferry does not carry bicycles." [^1]',
    "This excerpt says that \u201cThe ferry does not carry bicycles.\u201d [^1]",
    'The story says "It carries cars." [^1]'
  )) {
    testthat::expect_identical(answer_checked_text(answer, passages), answer)
  }
  testthat::expect_identical(
    answer_checked_text(
      'The story says "The ferry carries bicycles." [^1]',
      passages
    ),
    answer_unavailable()
  )
})

testthat::test_that("negation in a coordinated clause stays with that clause", {
  for (quote in c(
    "The ferry carries bicycles and does not carry cars.",
    "The ferry carries bicycles, and it doesn't carry cars.",
    "The ferry carries bicycles but no cars."
  )) {
    cited <- function(text) {
      answer_checked_text(text, list(list(id = 1L, quote = quote)))
    }
    text <- 'The story says "The ferry carries bicycles" [^1]'
    testthat::expect_identical(cited(text), text)
    testthat::expect_identical(
      cited("The ferry does not carry bicycles. [^1]"),
      answer_unavailable()
    )
    testthat::expect_identical(
      cited("The ferry carries cars. [^1]"),
      answer_unavailable()
    )
  }
  text <- "The ferry does not carry bicycles and cars. [^1]"
  testthat::expect_identical(
    answer_checked_text(
      text,
      list(list(id = 1L, quote = "The ferry does not carry bicycles and cars."))
    ),
    text
  )
})

testthat::test_that("a shorter quotation must come from a clause with the same meaning", {
  passages <- list(list(
    id = 1L,
    quote = "The ferry carries bicycles every day. The ferry does not carry cars today."
  ))
  for (text in c(
    'The story says "The ferry carries bicycles" [^1]',
    'The story says "The ferry does not carry cars" [^1]',
    'The story says "ferry carries bicycles" [^1]',
    'The ferry carries bicycles. [^1]'
  )) {
    testthat::expect_identical(answer_checked_text(text, passages), text)
  }
  for (text in c(
    'The story says "carry cars" [^1]',
    'The ferry does not carry bicycles. [^1]',
    'The story says "The ferry carries bicycles" but it carries cars. [^1]',
    'The story says "The ferry carries bicycles on Sundays" [^1]'
  )) {
    testthat::expect_identical(
      answer_checked_text(text, passages),
      answer_unavailable()
    )
  }
})
