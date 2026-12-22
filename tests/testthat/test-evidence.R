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
  testthat::expect_match(tool("Fire is hot"), "[^3]", fixed = TRUE)
  testthat::expect_match(tool("Water is wet."), "[^2]", fixed = TRUE)
  testthat::expect_identical(
    cited_evidence("Hot [^1], or \"hot\" [^3].", evidence$passages()),
    list(
      list(id = 1L, quote = "Fire is hot."),
      list(id = 3L, quote = "Fire is hot")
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
  requests <- list()
  replies <- list(
    reply(list(role = "assistant", tool_calls = list(call))),
    reply(list(role = "assistant", content = "It says so. [^1]"))
  )
  httr2::with_mocked_responses(
    function(req) {
      requests <<- c(requests, list(req$body$data))
      replies[[length(requests)]]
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
  sent <- Filter(\(message) message$role == "tool", requests[[2L]]$messages)
  testthat::expect_length(sent, 1L)
  testthat::expect_identical(as.character(sent[[1L]]$content), written)
  testthat::expect_identical(
    evidence$passages(),
    list(list(id = 1L, quote = trimws(quote)))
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
