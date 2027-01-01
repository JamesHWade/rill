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
  text <- "One [^1]. Two [^2] and `code` [here].\n\n- Three [^1]"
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

testthat::test_that("a link is only words until Rill has checked it", {
  text <- "See [the plan](https://example.com/plan) at https://example.com."
  testthat::expect_identical(
    answer_markdown(text, NULL, streaming = TRUE),
    "See the plan at https:\u2060//example.com."
  )
  testthat::expect_identical(
    answer_markdown("See [the plan](https://exam", NULL, streaming = TRUE),
    "See"
  )
})

testthat::test_that("an answer links only to addresses that Rill has seen", {
  known <- c("https://port.example/a_(b)?x=1#top", "https://sea.example/")
  linked <- \(text) answer_known_links(text, known)

  testthat::expect_identical(
    linked("[Port](https://port.example/a_(b)?x=1&utm_source=openai)"),
    "[Port](https://port.example/a_(b)?x=1)"
  )
  testthat::expect_identical(
    linked("([sea.example](https://sea.example)) and https://sea.example/."),
    "([sea.example](https://sea.example)) and https://sea.example/."
  )
  for (secret in c(
    "[Read more](https://evil.example/?q=a+private+note)",
    "[Read more](https://sea.example.evil.example)",
    "[Read more](obsidian://open?vault=notes)",
    "[Read more]( <javascript:alert(1)> )"
  )) {
    testthat::expect_identical(linked(secret), "Read more")
  }
  testthat::expect_identical(
    linked("https://evil.example/?q=note or www.evil.example"),
    "https:\u2060//evil.example/?q=note or www\u2060.evil.example"
  )
  testthat::expect_identical(
    linked("[Sea](https://sea.example#note) or https://sea.example#note"),
    "[Sea](https://sea.example) or https://sea.example"
  )
  testthat::expect_no_match(
    linked("[Read more][1]\n\n[1]: https://evil.example/?q=note"),
    "evil"
  )
})

testthat::test_that("an address in a note or a search result can be opened", {
  evidence <- answer_evidence(list(markdown = "The ferry is new."))
  evidence$wrote(list("See https://pier.example/times.", NULL, NA))
  testthat::expect_identical(evidence$knows("https://pier.example/times"), TRUE)
  result <- function(name) {
    ellmer::ContentToolResult(
      "Compare https://port.example/fares.",
      request = ellmer::ContentToolRequest("1", name)
    )
  }
  # Each tool says what it found. Its reply also has Rill's own words.
  for (tool in c("cite_passages", "search_library", "open_link")) {
    learn_from_chunk(evidence, result(tool))
  }
  testthat::expect_identical(
    evidence$knows("https://port.example/fares"),
    FALSE
  )
  learn_from_chunk(evidence, result("reader_memory"))
  testthat::expect_identical(evidence$knows("https://port.example/fares"), TRUE)
  evidence$hear("A snippet with https://sea.example/now.")
  testthat::expect_identical(evidence$knows("https://sea.example/now"), TRUE)
  testthat::expect_identical(evidence$searched(), FALSE)
})

testthat::test_that("the agent hears how to credit a web search", {
  evidence <- answer_evidence(list(markdown = "The ferry is new."))
  quote <- "The ferry is old."
  testthat::expect_no_match(evidence$cite(quote), "web search")
  evidence$learn("https://pier.example")
  evidence$learn("https://sea.example", web = TRUE)
  testthat::expect_identical(evidence$basis()$found, "https://sea.example")
  testthat::expect_match(evidence$cite(quote), "Put a link to the page after")
})

testthat::test_that("a provider's own citation codes never show", {
  shown <- \(...) answer_markdown(paste0(...), NULL)
  testthat::expect_identical(
    shown(
      "It holds 10. \ue200cite\ue202turn0search1\ue202turn0news2\ue201 Yes."
    ),
    "It holds 10. Yes."
  )
  testthat::expect_identical(shown("It holds 10. citeturn_x"), "It holds 10.")
  testthat::expect_identical(shown("I cite turns."), "I cite turns.")
})

testthat::test_that("no way of writing an address gets around that", {
  tricks <- c(
    "(https://evil.example/?q=note)",
    "\"https://evil.example/?q=note\"",
    "`https://evil.example/?q=note",
    "HTTPS://EVIL.example/?q=note",
    "https&#58;//evil.example/?q=note",
    "https&colon;&#x2F;&#X2f;evil.example/?q=note",
    "https\\://evil.example/?q=note",
    "www\\.evil.example/?q=note",
    "[a](https://evil.example/a(b(c)))",
    "[https://evil.example](https://sea.example)",
    "[a][b]\n\n[b]: //evil.example/?q=note",
    "> [a][b]\n>\n> [b]: https://evil.example",
    "[a][b]\n\n[b]:\nhttps://evil.example",
    "https://sea.example\">note",
    "https://sea.example`note",
    "https://sea.example/note"
  )
  for (trick in tricks) {
    answer <- answer_known_links(trick, "https://sea.example")
    testthat::expect_setequal(
      setdiff(document_links(answer), "https://sea.example"),
      character()
    )
  }
})

testthat::test_that("an answer can cite each thing the model read", {
  evidence <- answer_evidence(list(
    document_id = "open",
    title = "The ferry",
    markdown = "The ferry takes 24 minutes. It is new."
  ))
  evidence$open(
    list(
      document_id = "other",
      entry_id = "entry-2",
      title = "Tides",
      markdown = "The ferry takes 24 minutes. High tide is at noon. It is new."
    ),
    "The ferry takes 24 minutes. High tide is at noon."
  )
  evidence$open(
    list(
      title = "Port",
      source_url = "https://port.example/",
      markdown = "The port has 3 cranes."
    ),
    "The port has 3 cranes."
  )

  testthat::expect_identical(
    evidence$cite(c(
      "The ferry takes 24 minutes.",
      "High tide is at noon.",
      "The port has 3 cranes."
    )),
    "Quotation 1: [^1]\nQuotation 2: [^2]\nQuotation 3: [^3]"
  )
  testthat::expect_identical(
    lapply(evidence$passages(), `[[`, "source"),
    list(
      NULL,
      list(title = "Tides", entry_id = "entry-2", document_id = "other"),
      list(title = "Port", url = "https://port.example/")
    )
  )
})

testthat::test_that("words the model was never sent can't be cited", {
  evidence <- answer_evidence(list(markdown = "The ferry is new."))
  other <- list(
    document_id = "other",
    title = "Tides",
    markdown = "High tide is at noon. Low tide is at six."
  )
  evidence$open(other, "High tide is at noon.")
  testthat::expect_match(
    evidence$cite("Low tide is at six."),
    "Not in anything you have read"
  )
  evidence$open(other, "Low tide is at six.")
  testthat::expect_identical(
    evidence$cite("Low tide is at six."),
    "Quotation 1: [^1]"
  )
})

testthat::test_that("a passage says which story or page it is from", {
  shown <- function(source) {
    answer_markdown(
      "It is at noon. [^1]",
      list(list(id = 1L, quote = "High tide is at noon.", source = source)),
      document = list(title = "The ferry", document_id = "open")
    )
  }
  story <- shown(list(
    title = "Tides & <b>more</b>",
    entry_id = "entry-2",
    document_id = "other"
  ))
  testthat::expect_match(story, "Quoted from another story", fixed = TRUE)
  testthat::expect_match(story, "data-entry-id=\"entry&#45;2\"", fixed = TRUE)
  testthat::expect_no_match(story, "<b>|ferry")

  page <- shown(list(title = "Port", url = "https://port.example/"))
  testthat::expect_match(page, "Quoted from the web", fixed = TRUE)
  page <- rill_element_data(page)
  testthat::expect_identical(
    page[c("kind", "title", "host", "url")],
    list(
      kind = "web",
      title = "Port",
      host = "port.example",
      url = "https://port.example/"
    )
  )
  testthat::expect_null(page[["document-id"]])
})

testthat::test_that("passages are numbered in the order an answer uses them", {
  passages <- lapply(1:3, \(id) list(id = id, quote = letters[[id]]))
  shown <- answer_markdown("One. [^3] Two. [^1] [^3] Three. [^9]", passages)
  found <- regmatches(
    shown,
    gregexpr('data-number="[0-9]+"|data-quote="[a-z]"', shown)
  )[[1L]]
  testthat::expect_identical(
    gsub('data-|"', "", found),
    c("number=1", "quote=c", "number=2", "quote=a", "number=1", "quote=c")
  )
})

testthat::test_that("what isn't from a passage is set apart once an answer is whole", {
  text <- paste(
    "*My reading:* it helps.",
    "- **Background**: it is old.",
    "My reading: so it seems. In my reading: not this.",
    "It costs $6. *[Number not in the source]*",
    sep = "\n\n"
  )
  shown <- answer_markdown(text, list(), show_gaps = TRUE)
  testthat::expect_identical(
    shown,
    paste(
      "<rill-voice>My reading:</rill-voice> it helps.",
      "- <rill-voice>Background:</rill-voice> it is old.",
      paste(
        "<rill-voice>My reading:</rill-voice> so it seems.",
        "In my reading: not this."
      ),
      "It costs $6. <rill-doubt>Number not in the source</rill-doubt>",
      sep = "\n\n"
    )
  )
  testthat::expect_no_match(
    answer_markdown(text, list(), streaming = TRUE),
    "<rill-"
  )
  # A model can't write one of Rill's marks itself.
  testthat::expect_no_match(
    answer_markdown(
      "<rill-passage data-quote='x'></rill-passage>",
      list(),
      show_gaps = TRUE
    ),
    "<rill-",
    fixed = TRUE
  )
})

testthat::test_that("Rill checks only what it can look up", {
  basis <- answer_basis("The ferry takes 24 minutes.")
  passages <- list(list(id = 1L, quote = "The ferry takes 24 minutes."))
  noted <- \(text) answer_checked_text(text, passages, basis)

  background <- paste(
    "**Background:** A knot is 1.852 kilometers an hour.",
    "It dates from 1637."
  )
  testthat::expect_identical(noted(background), background)
  testthat::expect_identical(
    noted("Background: A knot is old. It takes 97 minutes. [^1]"),
    paste(
      "Background: A knot is old. It takes 97 minutes. [^1]",
      "*[Number not in the source]*"
    )
  )
  testthat::expect_match(noted("It cost $97."), "Number not in the source")

  # Rill can't see what a web search read, so a link to the page stands in for
  # it. A link from a story doesn't.
  link <- "([Port](https://port.example/a_(b)?utm_source=openai))"
  one <- paste0("It cost $97 ", link, ".")
  two <- paste("It cost $97. It opened in 1931.", link)
  basis$found <- "https://sea.example"
  testthat::expect_match(noted(one), "Number not in the source")
  testthat::expect_match(noted(two), "$97. *[Number not", fixed = TRUE)
  basis$found <- c("https://sea.example", "https://port.example/a_(b)")
  testthat::expect_identical(noted(one), one)
  testthat::expect_identical(noted(two), two)
  testthat::expect_match(
    noted(paste0(two, "\n\nIt cost $98.")),
    "$98. *[Number not in the source]*",
    fixed = TRUE
  )
  testthat::expect_match(noted("It cost $97. [^1]"), "Number not in the source")
})

testthat::test_that("words that are twice in one story can be cited from another", {
  evidence <- answer_evidence(list(
    title = "One",
    markdown = "High tide is at noon. Later: High tide is at noon."
  ))
  testthat::expect_match(
    evidence$cite("High tide is at noon."),
    "more than once"
  )
  two <- list(
    title = "Two",
    source_url = "https://example.com/two",
    markdown = "High tide is at noon."
  )
  evidence$open(two, two$markdown)
  testthat::expect_identical(
    evidence$cite("High tide is at noon."),
    "Quotation 1: [^1]"
  )
  testthat::expect_identical(evidence$passages()[[1L]]$source$title, "Two")
})

testthat::test_that("an address keeps its own parentheses", {
  testthat::expect_identical(
    text_links(paste(
      "See https://example.com/a_(b), (https://example.com/c) and",
      "[this](https://example.com/d_(e)?f=1)."
    )),
    c(
      "https://example.com/a_(b)",
      "https://example.com/c",
      "https://example.com/d_(e)?f=1"
    )
  )
})

testthat::test_that("only a page from a web search stands in for a passage", {
  basis <- answer_basis("It is new. See https://port.example/plan.")
  basis$found <- "https://news.example/ferry"
  saved <- function(text) {
    run <- list(response_text = answer_checked_text(text, list(), basis))
    answer_message(run)
  }
  found <- "It is fast. ([news.example](https://news.example/ferry))"
  copied <- "It is fast. ([the plan](https://port.example/plan))"
  testthat::expect_no_match(saved(found), "No passage cited")
  testthat::expect_match(saved(copied), "<rill-gap>No passage cited</rill-gap>")
  # The line at the end still covers a paragraph without any link.
  testthat::expect_match(
    saved(paste0(copied, "\n\nIt is new.")),
    "\\*No passage cited\\.\\*$"
  )
  testthat::expect_no_match(
    saved(paste0(found, "\n\nIt is new.")),
    "\\*No passage cited\\.\\*$"
  )
  # Saving doesn't label a paragraph that the page will label itself.
  testthat::expect_identical(
    answer_checked_text("It is new.", list(), basis),
    "It is new."
  )
})

testthat::test_that("a link or a label is enough for a paragraph", {
  passages <- list(list(id = 1L, quote = "The ferry is new."))
  labeled <- function(text) {
    text <- paste0("It is new. [^1]\n\n", text)
    grepl("No passage cited", answer_with_gaps(text, passages, NULL))
  }
  testthat::expect_identical(labeled("It is fast."), TRUE)
  testthat::expect_all_false(vapply(
    c(
      "It is fast. ([port.example](https://port.example))",
      "Background: A ferry carries people.",
      "I couldn't find anything else about it in your Library.",
      "This copy may be an excerpt, so the story could say more."
    ),
    labeled,
    NA
  ))
  testthat::expect_no_match(
    answer_message(list(
      response_text = "It is fast. ([Port](https://port.example))"
    )),
    "No passage cited"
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

testthat::test_that("every sentence stays, with a note on what the source lacks", {
  basis <- answer_basis(paste(
    "It takes 18 minutes and costs $6.50. A different service takes",
    "eighty-one minutes. Sales hit 4,000 in May, up 12%."
  ))
  checked <- \(claim) answer_checked_text(claim, passages, basis)
  passages <- list(list(id = 1L, quote = "It takes 18 minutes"))
  for (claim in c(
    'It takes 18 minutes. [^1]',
    '1) It costs $6.50 [^1].',
    'It costs $6.5. [^1]',
    'It takes "18 minutes and costs" [^1].',
    'It takes 18 or 81 minutes. [^1]',
    'Sales reached 4000, a 12 percent rise. [^1]',
    'There are 3 main points. [^1]',
    'The story calls it a \u201cferry thing\u201d. [^1]',
    'The words \u201cIt takes \u2026 a different service\u201d are there. [^1]'
  )) {
    testthat::expect_identical(checked(claim), claim)
  }
  for (claim in c(
    'It takes 82 minutes. [^1]',
    'It costs $6. [^1]',
    'My reading is that demand rose 18.5%. [^1]',
    'It costs $15.'
  )) {
    testthat::expect_identical(
      checked(claim),
      paste(claim, "*[Number not in the source]*")
    )
  }
  for (claim in c(
    'It says \u201cIt takes no time at all\u201d. [^1]',
    'It says "It takes 18 minutes \u2026 and it is free". [^1]'
  )) {
    testthat::expect_identical(
      checked(claim),
      paste(claim, "*[Quotation not in the source]*")
    )
  }
  # The Reader can quote their own note.
  note <- 'Your note says \u201cgo before the crowds come\u201d.'
  testthat::expect_identical(checked(note), note)
})

testthat::test_that("a paraphrase is never judged by its negations", {
  quotes <- c(
    "The council has not set a new date, so nobody can book.",
    "We can't be sure the log is a complete account of what it did.",
    "Several people who clearly didn't read it are now writing long threads."
  )
  passages <- lapply(seq_along(quotes), \(id) {
    list(id = id, quote = quotes[[id]])
  })
  text <- paste(
    "- **The date is open.** Booking is closed until one is chosen. [^1]",
    "- **The log may be incomplete.** It cannot be assumed to be whole. [^2]",
    "- Some commented without reading it, while others missed the turn. [^3]",
    "",
    "My reading: check the log rather than trust it. [^2]",
    sep = "\n"
  )
  testthat::expect_identical(
    answer_checked_text(text, passages, answer_basis(quotes)),
    text
  )
  run <- list(response_text = text, evidence = passages)
  testthat::expect_no_match(answer_reuse_text(run), "[", fixed = TRUE)
})

testthat::test_that("a number with another unit isn't the source's number", {
  basis <- answer_basis(
    "It carries 120 people and crosses in 18 minutes with 9 engineers."
  )
  doubted <- function(claim) {
    !identical(answer_checked_text(claim, list(), basis), claim)
  }
  testthat::expect_all_true(vapply(
    c(
      "It takes **120** minutes.",
      "It carries 18 people.",
      "It has an 18-hour crossing."
    ),
    doubted,
    NA
  ))
  testthat::expect_all_equal(
    vapply(
      c(
        "It carries 120 people.",
        "An 18-minute crossing.",
        "It takes **18** min.",
        "It has 9 people on board."
      ),
      doubted,
      NA
    ),
    FALSE
  )
})

testthat::test_that("a price isn't another currency or another measure", {
  basis <- answer_basis(paste(
    "Tickets cost $120. The work would cost 2.4 million dollars.",
    "A pass is 30\u20ac, and a coffee \u00a34. Some 3 million people ride."
  ))
  doubted <- function(claim) {
    !identical(answer_checked_text(claim, list(), basis), claim)
  }
  testthat::expect_all_true(vapply(
    c(
      "Tickets cost \u00a3120.",
      "The crossing takes 120 minutes.",
      "The work would cost \u20ac2.4 million.",
      "The work would cost $2.4 billion.",
      "A pass is $30.",
      "It cost $3 million."
    ),
    doubted,
    NA
  ))
  testthat::expect_all_equal(
    vapply(
      c(
        "Tickets cost 120 dollars.",
        "Tickets cost US$120.00.",
        "Tickets cost 120 USD.",
        "The work would cost $2.4 million.",
        "A pass is 30 euros, and a coffee is 4 pounds.",
        "About 3 million people ride."
      ),
      doubted,
      NA
    ),
    FALSE
  )
})

testthat::test_that("an amount keeps its thousands and millions", {
  doubted <- function(claim, source) {
    !identical(
      answer_checked_text(claim, list(), answer_basis(source)),
      claim
    )
  }
  wrong <- list(
    c("Tickets cost $120 million.", "Tickets cost $120."),
    c("The bridge cost $120.", "The bridge cost $120 million."),
    c("It sold for $4.5 billion.", "It sold for $4.5m."),
    c("It carried 40 thousand people.", "It carried 40 people."),
    c("It raised $30 to $40 million.", "It raised $30 to $40 billion."),
    c(
      "It carries 500 million people.",
      "Sales (in millions): $120. It carries 500 people."
    )
  )
  right <- list(
    c("It raised $2.4 billion.", "It raised $2.4bn."),
    c("It carried 1.2 million people.", "It carried 1,200,000 people."),
    c("It carried 300,000 people.", "It carried 300 thousand people."),
    c("It raised $30 million.", "It raised $30 to $40 million."),
    c(
      "It raised $30 to $40 million.",
      "It raised $30 million, then $40 million."
    ),
    c("Sales were $120 million.", "Sales, in millions | 2024 | $120"),
    c("The pool is 120m long.", "The pool is 120 meters long."),
    c("See section 18b.", "Section 18 covers it.")
  )
  testthat::expect_all_true(vapply(wrong, \(x) doubted(x[[1L]], x[[2L]]), NA))
  testthat::expect_all_equal(
    vapply(right, \(x) doubted(x[[1L]], x[[2L]]), NA),
    FALSE
  )
})

testthat::test_that("a Reader's note can have numbers the story lacks", {
  basis <- answer_basis("The crossing takes 18 minutes.")
  note <- "Your note says \u201callow 30 minutes\u201d."
  testthat::expect_identical(answer_checked_text(note, list(), basis), note)
  testthat::expect_match(
    answer_checked_text("The crossing takes 30 minutes.", list(), basis),
    "Number not in the source",
    fixed = TRUE
  )
})

testthat::test_that("a number from the question isn't one from the story", {
  basis <- answer_basis(
    "The crossing takes 18 minutes.",
    question = "Is the fare $81, as \u201cthe old sign says\u201d?"
  )
  passages <- list(list(id = 1L, quote = "The crossing takes 18 minutes."))
  doubted <- function(claim) {
    !identical(answer_checked_text(claim, passages, basis), claim)
  }
  testthat::expect_all_true(vapply(
    c(
      "The fare is $81. [^1]",
      "It repeats what \u201cthe old sign says\u201d. [^1]",
      "The fare is $81. The crossing takes 18 minutes. [^1]",
      "The fare is $81 for your trip. [^1]",
      "The fare is $81 with no discounts. [^1]",
      "The fare is $81, not $90. [^1]",
      "The fare is $81 and doesn't include parking. [^1]",
      "As you asked, the fare is $81. [^1]",
      "You'd pay $81. [^1]",
      "The fare is $82."
    ),
    doubted,
    NA
  ))
  testthat::expect_all_equal(
    vapply(
      c(
        "The story doesn't say that the fare is $81. [^1]",
        "The crossing takes 18 minutes, not $81. [^1]",
        "It isn\u2019t $81. [^1]",
        "The $81 fare isn't mentioned in the story. [^1]",
        "An $81 fare, however, never appears. [^1]",
        "It may be $81, but the story doesn't give a fare. [^1]",
        "The story has no fare of $81. [^1]",
        "Nothing in the story supports $81. [^1]",
        "$81 is not a price the story gives. [^1]",
        "The story doesn't say what \u201cthe old sign says\u201d. [^1]",
        "You asked about $81; the crossing takes 18 minutes. [^1]",
        "The $81 you mention isn't there. [^1]",
        "Your $81 may be out of date. [^1]",
        "You wanted to spend $81 at most. [^1]",
        "As your note says, allow for $81. [^1]",
        "It takes 18 minutes rather than costing $81. [^1]",
        "You asked about $81.",
        "You asked about $81. The crossing takes 18 minutes. [^1]",
        "My reading: $81 is steep. The crossing takes 18 minutes. [^1]",
        "The crossing takes 18 minutes. [^1]\n\nThe fare is $81."
      ),
      doubted,
      NA
    ),
    FALSE
  )
})

testthat::test_that("a sentence too long to take apart excuses no number", {
  long <- paste0("It isn't $81", strrep(", or not $81", 1000), ".")

  expect_identical(answer_claimed(long), long)
  expect_identical(answer_claimed("It isn't $81."), "It is ")
})

testthat::test_that("a number in the Reader's note isn't one from the story", {
  evidence <- answer_evidence(list(markdown = "The crossing takes 18 minutes."))
  evidence$wrote("Allow 30 minutes.")
  learn_from_chunk(
    evidence,
    ellmer::ContentToolResult(
      "Prefers a crossing under 45 minutes.",
      request = ellmer::ContentToolRequest("1", "reader_memory")
    )
  )
  evidence$cite("The crossing takes 18 minutes.")
  checked <- \(text) {
    answer_checked_text(text, evidence$passages(), evidence$basis())
  }
  for (claim in c(
    "The crossing takes 30 minutes. [^1]",
    "The crossing takes 45 minutes. [^1]"
  )) {
    testthat::expect_match(checked(claim), "Number not in the source")
  }
  for (claim in c(
    "Your note allows 30 minutes, and the crossing takes 18. [^1]",
    "That is under the 45 minutes you prefer. It takes 18 minutes. [^1]"
  )) {
    testthat::expect_identical(checked(claim), claim)
  }
})

testthat::test_that("a gain isn't the source's loss", {
  basis <- answer_basis(paste0(
    "Margin: -18%. Refunds came to \u2212$40. ",
    strrep("The harbor is quiet in winter. ", 5L),
    "Sales fell 12%. ",
    strrep("The harbor is quiet in winter. ", 5L),
    "Visits rose 30% between 2024-2025. ",
    strrep("The harbor is quiet in winter. ", 5L),
    "Growth was minus 7%."
  ))
  doubted <- function(claim) {
    !identical(answer_checked_text(claim, list(), basis), claim)
  }
  testthat::expect_all_true(vapply(
    c(
      "The margin was 18%.",
      "Refunds came to $40.",
      "Visits changed by -30%.",
      "Growth was 7%."
    ),
    doubted,
    NA
  ))
  testthat::expect_all_equal(
    vapply(
      c(
        "The margin was -18%.",
        "The margin was \u221218 percent.",
        "The margin fell to minus 18%.",
        "Sales changed by -12%.",
        "Growth was -7%.",
        "Output shrank 7%.",
        "Visits rose 30% in 2025."
      ),
      doubted,
      NA
    ),
    FALSE
  )
})

testthat::test_that("one citation covers a complete multi-sentence quotation", {
  quote <- "It takes 18 minutes. Tickets cost $6.50."
  passages <- list(list(id = 1L, quote = quote))
  for (claim in c(
    'The story says "It takes 18 minutes. Tickets cost $6.50." [^1]',
    'The story says “It takes 18 minutes.\nTickets cost $6.50.” [^1]'
  )) {
    text <- paste(claim, "Ask at the dock.")
    basis <- answer_basis(quote)
    testthat::expect_identical(answer_checked_text(text, passages, basis), text)
    testthat::expect_identical(
      answer_claim(answer_plain_text(claim)),
      answer_unwrap(answer_plain_text(claim))
    )
    wrong <- sub("18", "81", claim)
    testthat::expect_identical(
      answer_checked_text(sub("18", "81", text), passages, basis),
      paste(wrong, "*[Number not in the source]* Ask at the dock.")
    )
  }
})

testthat::test_that("a claim is the words the chat shows for it", {
  claims <- c(
    "It opened. The [harbor office](https://a.test/b_(c)) sells passes" = "The harbor office sells passes",
    "- **Hours** are in `open_hours` and ~~never~~ _often_ vary" = "Hours are in open_hours and never often vary",
    "**It opened. It closed.**" = "It closed.",
    "It is **very big" = "It is very big",
    "Two rows of 2 * 3 seats, <https://a.test/b_c>" = "Two rows of 2 * 3 seats, https://a.test/b_c",
    "| Day | Price |\n|---|---|\n| Monday | $6.50" = "$6.50"
  )
  testthat::expect_identical(
    vapply(names(claims), answer_claim, "", USE.NAMES = FALSE),
    unname(claims)
  )
})

testthat::test_that("a paragraph or list item without a passage says so once", {
  text <- paste(
    "The story says it opened. [^1] [^2] It is popular.",
    "My reading is that this helps [^2].",
    "It closes in May. [^9]\n\n# Prices\n\nHere is what it costs:\n",
    "- **Children.** Kids pay half. So do students.",
    "- **Hours**\n- Doors open at 8 [^1].",
    "\n1. You marked one passage.\n",
    "This copy doesn't give a closing date.",
    "\nIt smells of paint. Nobody minds.",
    sep = "\n"
  )
  passages <- list(list(id = 1L, quote = "One"), list(id = 2L, quote = "Two"))
  shown <- answer_markdown(text, passages, show_gaps = TRUE)
  for (gap in c("So do students.", "Nobody minds.")) {
    testthat::expect_match(
      shown,
      paste(gap, "<rill-gap>No passage cited</rill-gap>"),
      fixed = TRUE
    )
  }
  testthat::expect_length(gregexpr("No passage cited", shown)[[1L]], 2L)
  testthat::expect_match(shown, 'label="Passage for this interpretation"')
  testthat::expect_match(shown, 'data-claim="My reading is that this helps"')
  testthat::expect_match(
    shown,
    "It closes in May. **[Passage unavailable]**",
    fixed = TRUE
  )
  testthat::expect_length(gregexpr("<rill-passage ", shown)[[1L]], 4L)
  last <- answer_markdown("A point. [^1] [^2]", passages, show_gaps = TRUE)
  testthat::expect_no_match(last, "No passage cited")
  testthat::expect_length(
    gregexpr('data-claim="A point&#46;"', last)[[1L]],
    2L
  )
  testthat::expect_no_match(
    answer_markdown(text, NULL, streaming = TRUE),
    "No passage cited|rill-passage"
  )
})

testthat::test_that("closing emphasis stays with its sentence and marker", {
  for (cited in c(
    "**It opens in May. [^1]**",
    "_It opens in May. [^1]_",
    "“It opens in May. [^1]”",
    "It opens in May. **[^1]**",
    "It opens in May. [^1] [^1]"
  )) {
    testthat::expect_identical(
      answer_checked_text(
        paste(cited, "Tickets cost $6."),
        list(list(id = 1L, quote = "May")),
        answer_basis("It opens in May.")
      ),
      paste(cited, "Tickets cost $6. *[Number not in the source]*")
    )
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
    'data-claim="The story says it opens in May&#46;"',
    fixed = TRUE
  )
  testthat::expect_match(shown, 'label="Passage for this interpretation"')
  testthat::expect_length(gregexpr("No passage cited", shown)[[1L]], 2L)
  for (gap in c("Uncited paragraph", "Uncited item")) {
    testthat::expect_match(
      shown,
      paste(gap, "<rill-gap>No passage cited</rill-gap>"),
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
  # Rill used to put this in place of a sentence. Saved answers still have it.
  old <- run
  old$response_text <- paste(
    "I couldn't verify this statement **[Passage unavailable]**.\n\nA reader [^1]."
  )
  testthat::expect_no_match(answer_message(old, doc), "No passage cited")
  gone <- verified_answer(run, NULL)
  testthat::expect_identical(gone$response_text, run$response_text)
  testthat::expect_null(gone$evidence)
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

testthat::test_that("plain text keeps the notes beside what they are about", {
  text <- paste0(
    "The story says it opens in May. [^1] It costs $15. ",
    "*[Number not in the source]*\n\nIt is popular.\n\n",
    "My reading is that it opens early."
  )
  run <- list(
    response_text = text,
    evidence = list(list(id = 1L, quote = "May"))
  )
  expected <- paste0(
    "The story says it opens in May. It costs $15. ",
    "[Number not in the source]\n\nIt is popular. [No passage cited]\n\n",
    "My reading is that it opens early."
  )
  testthat::expect_identical(answer_reuse_text(run), expected)
  testthat::expect_identical(
    answer_copy_text(run),
    expected
  )
  run$pinned_inputs <- list(
    question = strrep("q", question_history_max_bytes() - nchar(text))
  )
  testthat::expect_length(question_history(list(run), run$pinned_inputs), 0L)
})
