testthat::test_that("Ask Rill answers from a story through a ChatGPT plan", {
  openai <- local_chatgpt()
  withr::local_envvar(OPENAI_BASE_URL = "https://gateway.example/v1")
  chatgpt_login()
  document <- sample_rill_data()$documents[[1]]
  evidence <- answer_evidence(document)
  quote <- strsplit(document$markdown, "(?<=[.]) ", perl = TRUE)[[1]][[2]]
  openai$answers <- list(
    chatgpt_answer(
      chatgpt_tool_call("cite_passages", list(quotes = I(quote)), "call-1")
    ),
    chatgpt_answer("The story says so [^1].")
  )
  agent <- rill_reader_agent(
    document,
    "reader",
    "session",
    model = "chatgpt",
    evidence = evidence
  )
  result <- agent$run_sync("What does it say?")

  testthat::expect_identical(agent_result_reason(result), "complete")
  testthat::expect_identical(
    answer_ending(result, NULL, "The story says so [^1].")$finished,
    TRUE
  )
  testthat::expect_length(openai$requests, 2L)
  body <- openai$requests[[2]]
  testthat::expect_identical(body$model, chatgpt_default_model)
  testthat::expect_match(body$instructions, document$title, fixed = TRUE)
  testthat::expect_identical(body$stream, TRUE)
  testthat::expect_identical(body$store, FALSE)
  testthat::expect_in(
    names(body),
    c("input", "include", "model", "stream", "store", "instructions")
  )

  input <- body$input
  testthat::expect_identical(input[[1]]$type, "additional_tools")
  testthat::expect_identical(input[[1]]$tools[[1]]$name, "cite_passages")
  types <- vapply(input, \(item) item$type %||% "message", character(1))
  testthat::expect_contains(types, c("function_call", "function_call_output"))
  testthat::expect_identical(
    unlist(lapply(input, `[[`, "call_id")),
    c("call-1", "call-1")
  )
  testthat::expect_no_match(
    unlist(lapply(input, `[[`, "role")),
    "system",
    fixed = TRUE
  )
})

testthat::test_that("a plan streams answers that ellmer wants whole", {
  openai <- local_chatgpt()
  chatgpt_login()
  openai$answers <- list(
    chatgpt_answer("{\"value\":5}"),
    chatgpt_answer("Five"),
    chatgpt_answer("Cinq")
  )
  chat <- chatgpt_chat("gpt-6.3-astra")$clone()
  structured <- chat$chat_structured(
    "2 + 3",
    type = ellmer::type_object(value = ellmer::type_integer())
  )

  testthat::expect_identical(structured$value, 5L)
  testthat::expect_identical(as.character(chat$chat("In words")), "Five")
  answer <- new.env()
  promises::then(
    chat$chat_async("In French"),
    \(text) assign("text", as.character(text), envir = answer)
  )
  while (is.null(answer$text)) {
    later::run_now(1)
  }
  testthat::expect_identical(answer$text, "Cinq")
  testthat::expect_identical(
    lapply(openai$requests, `[[`, "stream"),
    list(TRUE, TRUE, TRUE)
  )
  testthat::expect_identical(openai$requests[[1]]$model, "gpt-6.3-astra")
  testthat::expect_identical(
    openai$requests[[1]]$text$format$type,
    "json_schema"
  )
})

testthat::test_that("parts that arrive before the end make the whole answer", {
  openai <- local_chatgpt()
  chatgpt_login()
  part <- chatgpt_event(
    "response.output_item.done",
    output_index = 1,
    item = chatgpt_message("34129")
  )
  finished <- list(
    status = "completed",
    output = list(),
    usage = list(input_tokens = 20, output_tokens = 6)
  )
  openai$answers <- list(
    c(part, chatgpt_event("response.completed", response = finished)),
    part
  )
  chat <- chatgpt_chat()

  testthat::expect_identical(as.character(chat$chat("Count")), "34129")
  testthat::expect_identical(chat$get_tokens()$output, 6)
  # A finished part isn't an answer until OpenAI says the reply is done.
  testthat::expect_error(
    chat$chat("Again"),
    "stopped before it was done",
    class = "rill_chatgpt_failed"
  )
})

testthat::test_that("an answer that runs out of room counts as cut short", {
  openai <- local_chatgpt()
  chatgpt_login()
  openai$answers <- list(chatgpt_answer(
    "The start",
    status = "incomplete",
    incomplete_details = list(reason = "max_output_tokens")
  ))
  chat <- chatgpt_chat()
  suppressWarnings(chat$chat("Tell me everything"))

  testthat::expect_identical(chat$last_turn()@finish_reason, "max_tokens")
})

testthat::test_that("the Reader hears about a plan's limits", {
  openai <- local_chatgpt()
  chatgpt_login()
  limit <- list(
    code = "subscription_sharing_usage_limit_exceeded",
    message = "Limit {stop('evaluated')} reached"
  )
  openai$answers <- list(
    chatgpt_event("response.failed", response = list(error = limit)),
    httr2::response_json(429, body = list(error = limit))
  )
  document <- sample_rill_data()$documents[[1]]
  ending <- function() {
    agent <- rill_reader_agent(
      document,
      "reader",
      "session",
      model = "chatgpt"
    )
    error <- tryCatch(agent$run_sync("Why?"), error = identity)
    result <- if (inherits(error, "error")) agent$last_run() else error
    answer_ending(result, if (inherits(error, "error")) error, "")$reason
  }

  testthat::expect_identical(ending(), "provider_error:rill_chatgpt_limit")
  testthat::expect_identical(ending(), "provider_error:httr2_http_429")
  chatgpt_logout()
  testthat::expect_identical(
    ending(),
    "provider_error:rill_chatgpt_signed_out"
  )
})

testthat::test_that("a chat never holds the token or counts as priced", {
  local_chatgpt()
  chatgpt_login()
  chat <- rill_agent_chat("chatgpt/gpt-6.3-astra")

  testthat::expect_identical(chat$get_model(), "gpt-6.3-astra")
  testthat::expect_identical(
    rill_agent_chat("chatgpt")$get_model(),
    chatgpt_default_model
  )
  testthat::expect_identical(rill_agent_model_priced(chat), FALSE)
  testthat::expect_no_match(
    rawToChar(serialize(chat$get_provider(), NULL, ascii = TRUE)),
    "access-1",
    fixed = TRUE
  )
  testthat::expect_error(chat$token_count("Hi"), class = "not_implemented")
})

testthat::test_that("an ellmer update that moves its parts is explained", {
  testthat::expect_error(
    ellmer_internal("moved_somewhere_else"),
    "has no `moved_somewhere_else`",
    fixed = TRUE,
    class = "rill_chatgpt_unsupported_ellmer"
  )
})
