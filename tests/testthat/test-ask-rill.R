testthat::test_that("an answer is what the model says after its last tool call", {
  chunks <- list(
    ellmer::ContentText("Let me check. "),
    ellmer::ContentToolRequest("1", "reader_memory"),
    ellmer::ContentToolResult("done"),
    ellmer::ContentText("The author "),
    ellmer::ContentThinking("Hmm."),
    ellmer::ContentText("disagrees.")
  )
  testthat::expect_identical(
    Reduce(answer_text_with, chunks, ""),
    "The author disagrees."
  )
})

testthat::test_that("an answer counts only when the run finished it", {
  cases <- list(
    list("complete", "success", "Yes.", "complete", TRUE),
    # A gateway may not say why its response ended.
    list("complete", NULL, "Yes.", "complete", TRUE),
    list("complete", "max_tokens", "Yes.", "max_tokens", TRUE),
    list("complete", "content_filter", "Half", "content_filter", FALSE),
    list("complete", "context_window", "Half", "context_window", FALSE),
    list("complete", "pause_turn", "Half", "pause_turn", FALSE),
    list("complete", "success", " ", "empty_answer", FALSE),
    list("total_token_limit", "success", "Yes.", "total_token_limit", TRUE),
    list("cost_limit", NULL, "Yes.", "cost_limit", TRUE),
    list("total_token_limit", "max_tokens", "Ye", "total_token_limit", FALSE),
    list("cost_unavailable", "success", " ", "cost_unavailable", FALSE),
    list("provider_error", "success", "Half", "provider_error", FALSE),
    list("reader_cancelled", "success", "Yes.", "reader_cancelled", FALSE)
  )
  for (case in cases) {
    result <- agent_test_result(case[[1L]], case[[2L]], case[[3L]])
    testthat::expect_identical(
      answer_ending(result, NULL, case[[3L]]),
      list(reason = case[[4L]], finished = case[[5L]])
    )
  }
})

testthat::test_that("text beside an unanswered tool call isn't an answer", {
  request <- ellmer::ContentToolRequest("1", "cite_passages")
  turns <- list(
    ellmer::AssistantTurn(list(ellmer::ContentText("Let me look."), request)),
    ellmer::UserTurn(list(ellmer::ContentToolResult("done", request = request)))
  )
  for (count in 1:2) {
    result <- deputy::AgentResult(
      stop_reason = "request_limit",
      turns = turns[seq_len(count)]
    )
    testthat::expect_identical(
      answer_ending(result, NULL, "Let me look."),
      list(reason = "request_limit", finished = FALSE)
    )
  }
})

testthat::test_that("a stop can't pass for an answer by its reason", {
  result <- deputy::AgentResult(
    stop_reason = "complete",
    ending = deputy::RunEndingStopped("caller", reason = "complete")
  )
  testthat::expect_identical(
    answer_ending(result, NULL, "Visible text."),
    list(reason = "complete", finished = FALSE)
  )
})

testthat::test_that("a failed answer keeps the class of the error behind it", {
  error <- rlang::error_cnd("httr2_http_401", message = "HTTP 401.")
  testthat::expect_identical(
    answer_ending(agent_test_result("error"), error, "Half")$reason,
    "provider_error:httr2_http_401"
  )
  testthat::expect_identical(
    answer_ending(agent_test_result(), error, "Half"),
    list(reason = "provider_error:httr2_http_401", finished = FALSE)
  )
  failed <- deputy::AgentResult(
    stop_reason = "provider_error",
    ending = deputy::RunEndingFailed("provider_error", error = error)
  )
  testthat::expect_identical(
    answer_ending(failed, NULL, "Half"),
    list(reason = "provider_error:httr2_http_401", finished = FALSE)
  )
  testthat::expect_identical(
    answer_ending(NULL, NULL, "")$reason,
    "no_result"
  )
  # A limit is a better explanation than the error it causes.
  testthat::expect_identical(
    answer_ending(agent_test_result("request_limit"), error, "Half")$reason,
    "request_limit"
  )
})

testthat::test_that("each way a run can end has its own explanation", {
  reasons <- c(
    "provider_error:httr2_http_401",
    "provider_error:httr2_http_404",
    "provider_error:httr2_http_429",
    "provider_error:httr2_http_503",
    "provider_error:httr2_http_400",
    "provider_error:httr2_failure",
    "interrupt_unconfirmed:wall_time_limit",
    "setup_error:rlang_error",
    "max_tokens",
    "wall_time_limit",
    "total_token_limit",
    "process_restarted",
    "not_saved",
    "empty_answer",
    "private-provider-value"
  )
  explain <- function(reason) {
    agent_run_explanation(list(
      terminal_reason = reason,
      pinned_inputs = list(data_destination = "OpenAI at api.openai.com")
    ))
  }
  testthat::expect_snapshot(
    cat(paste0(reasons, "\n  ", vapply(reasons, explain, "")), sep = "\n")
  )
})

testthat::test_that("each way a real run ends is settled once, with its usage", {
  withr::local_envvar(DATABASE_URL = "")
  local_agent_runs()
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  document <- store$memory$documents[[1L]]
  ask <- function(name, replies, priced = FALSE) {
    provider <- local_test_provider(replies)
    asked <- ask_rill(
      store,
      config,
      reader_id = config$actor_id,
      session_id = "session",
      document = document,
      question = "What is the main point?",
      request_key = name,
      previous = NULL,
      agent_factory = test_provider_agent(provider, priced)
    )
    endings <- 0L
    asked$live$watch(on_change = \(run) endings <<- endings + 1L)
    wait_until(asked$live$ended)
    # Anything that arrives late has its chance to end the run again.
    later::run_now(0.05)
    run <- store_get_agent_run(store, config$actor_id, asked$run$run_id)
    testthat::expect_identical(endings, 1L)
    testthat::expect_null(run$lease_expires_at)
    testthat::expect_length(as.list(store$live_runs), 0L)
    c(run, list(sent = provider$requests()))
  }
  ending <- \(run) paste0(run$status, ": ", run$terminal_reason)
  gap <- list(text = "The story doesn't say.")

  free <- ask("unpriced", list(gap))
  testthat::expect_identical(ending(free), "completed: complete")
  testthat::expect_identical(
    trimws(free$response_text),
    "The story doesn't say."
  )
  testthat::expect_identical(free$usage$cost_usd, NA_real_)
  testthat::expect_equal(free$usage$total_tokens, 15)

  priced <- ask("priced", list(gap), priced = TRUE)
  testthat::expect_identical(ending(priced), "completed: complete")
  testthat::expect_gt(priced$usage$cost_usd, 0)
  testthat::expect_identical(
    priced$usage$known_cost_usd,
    priced$usage$cost_usd
  )

  testthat::expect_warning(
    cut <- ask("cut", list(c(gap, finish = "length"))),
    "truncated"
  )
  testthat::expect_identical(ending(cut), "completed: max_tokens")
  testthat::expect_identical(cut$usage$deputy_stop_reason, "complete")

  testthat::expect_warning(
    filtered <- ask("filtered", list(c(gap, finish = "content_filter"))),
    "filtered"
  )
  testthat::expect_identical(ending(filtered), "failed: content_filter")
  testthat::expect_identical(filtered$usage$deputy_stop_reason, "complete")

  failed <- ask("failed", list(list(status = "401 Unauthorized")))
  testthat::expect_identical(
    ending(failed),
    "failed: provider_error:httr2_http_401"
  )

  # The limit trips on the response that finished the answer.
  costly <- c(gap, list(tokens = c(1000000L, 5L)))
  finished <- ask("finished", list(costly))
  testthat::expect_identical(
    ending(finished),
    "completed: total_token_limit"
  )
  testthat::expect_identical(
    trimws(finished$response_text),
    "The story doesn't say."
  )

  # A model that never answers stops at Rill's limit, without another request.
  cite <- \(index) list(calls = list(paste("Not in the story", index)))
  suppressWarnings(
    endless <- ask("endless", lapply(1:12, cite)),
    classes = "ellmer_tool_failure"
  )
  testthat::expect_identical(ending(endless), "failed: request_limit")
  testthat::expect_identical(endless$sent, 14L)
  testthat::expect_identical(endless$usage$requests, 14L)
})

testthat::test_that("a question pins its inputs, streams, and keeps its answer", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  provenance <- list(card_id = "card")

  asked <- ask_rill(
    store,
    config,
    reader_id = config$actor_id,
    session_id = "session",
    document = document,
    question = "What is the main point?",
    request_key = "first",
    orientation_selection = provenance
  )
  testthat::expect_identical(asked$run$status, "running")
  testthat::expect_identical(asked$new_conversation, FALSE)
  testthat::expect_length(fakes$latest()$asked, 0L)

  wait_until(\() length(fakes$latest()$asked) > 0L)
  fakes$latest()$say("It is ")
  fakes$latest()$say("this.")
  wait_until(\() identical(asked$live$text, "It is this."))
  fakes$latest()$end()
  wait_until(asked$live$ended)

  run <- store_get_agent_run(store, config$actor_id, asked$run$run_id)
  pinned <- run$pinned_inputs
  testthat::expect_identical(run$status, "completed")
  testthat::expect_identical(run$response_text, "It is this.")
  testthat::expect_identical(run$deputy_run_id, "deputy-run")
  testthat::expect_identical(run$usage$requests, 1L)
  testthat::expect_identical(
    fakes$latest()$run_context$rill_agent_run_id,
    run$run_id
  )
  testthat::expect_identical(pinned$submission_id, run$request_key)
  testthat::expect_identical(pinned$question, "What is the main point?")
  testthat::expect_identical(
    pinned$document_content_hash,
    document$content_hash
  )
  testthat::expect_identical(pinned$document_record_hash, document$record_hash)
  testthat::expect_identical(
    pinned$research_scope,
    list(kind = "library", document_ids = document$document_id, web = TRUE)
  )
  testthat::expect_identical(pinned$orientation_selection, provenance)
  testthat::expect_identical(
    pinned$data_destination,
    "OpenAI at api.openai.com"
  )
  testthat::expect_identical(
    pinned$data_destination_id,
    rill_agent_data_destination_details("openai")$id
  )
  testthat::expect_identical(pinned$limits, rill_agent_run_limits())
  testthat::expect_identical(pinned$history_run_ids, list())

  again <- ask_rill(
    store,
    config,
    reader_id = config$actor_id,
    session_id = "session",
    document = document,
    question = "What is the main point?",
    request_key = "first"
  )
  testthat::expect_identical(again$run$run_id, run$run_id)
  testthat::expect_null(again$live)
  testthat::expect_length(fakes$agents, 1L)
})

testthat::test_that("an answer is stored with the passages it uses", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  fakes <- local_fake_reader_agents()
  ask <- function() {
    ask_rill(
      store,
      config,
      reader_id = config$actor_id,
      session_id = "session",
      document = store$memory$documents[[1L]],
      question = "What is it?",
      request_key = rill_id("ask", stats::runif(1))
    )
  }
  asked <- ask()
  fakes$latest()$cite("On a phone", "Rill is a feed reader.")
  fakes$latest()$say("A reader [^2].")
  fakes$latest()$end()
  wait_until(asked$live$ended)
  testthat::expect_identical(
    asked$live$run$evidence,
    list(list(id = 2L, quote = "Rill is a feed reader.", start = 1L, end = 22L))
  )

  # The next question starts numbering again. This model answers before it
  # looks anything up.
  asked <- ask()
  testthat::expect_identical(fakes$latest()$turns[[2L]]@text, "A reader.")
  fakes$latest()$say("It has columns [^1].")
  fakes$latest()$cite("Rill has three columns.")
  fakes$latest()$end()
  wait_until(asked$live$ended)
  testthat::expect_identical(
    asked$live$run$response_text,
    "It has columns [^1]."
  )
  testthat::expect_identical(
    asked$live$run$evidence,
    list(list(
      id = 1L,
      quote = "Rill has three columns.",
      start = 139L,
      end = 161L
    ))
  )
})

testthat::test_that("an invented detail is kept, and noted for the Reader", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  document <- sample_rill_data()$documents[[1L]]
  fakes <- local_fake_reader_agents()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    allow_test_questions(store, config)
    ask <- function(key) {
      ask_rill(store, config, reader, "session", document, "What is it?", key)
    }
    asked <- ask("cited")
    agent <- fakes$latest()
    agent$cite("Rill is a feed reader.", "Rill has three columns.")
    agent$say(paste(
      'The story says “Rill is a feed reader.” [^1]',
      'It says “Rill is a database.” [^2]',
      'It costs $81. [^2] It is free. [^9]',
      "It costs $97 ([source](https://invented.example/price))."
    ))
    agent$end()
    wait_until(asked$live$ended)
    saved <- store_get_agent_run(store, reader, asked$run$run_id)
    testthat::expect_identical(
      saved$response_text,
      paste(
        'The story says “Rill is a feed reader.” [^1]',
        'It says “Rill is a database.” [^2] *[Quotation not in the source]*',
        'It costs $81. [^2] *[Number not in the source]* It is free.',
        "It costs $97 (source). *[Number not in the source]*"
      )
    )
    testthat::expect_identical(vapply(saved$evidence, \(x) x$id, 0L), 1:2)
    shown <- answer_message(saved, document)
    testthat::expect_match(shown, "rill-passage")
    testthat::expect_no_match(shown, "Passage unavailable", fixed = TRUE)
    feedback <- feedback_target(store, reader, "question", saved)
    testthat::expect_identical(
      feedback$snapshot$output$response,
      saved$response_text
    )
    testthat::expect_identical(
      feedback$snapshot$output$evidence,
      canonicalize_json_value(saved$evidence)
    )
    followup <- ask("follow-up")
    testthat::expect_identical(
      fakes$latest()$turns[[2L]]@text,
      paste(
        'The story says “Rill is a feed reader.”',
        'It says “Rill is a database.” [Quotation not in the source]',
        'It costs $81. [Number not in the source] It is free.',
        "It costs $97 (source). [Number not in the source]"
      )
    )
    fakes$latest()$fail()
    wait_until(followup$live$ended)
  }
})

testthat::test_that("a question continues the conversation about its Document", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  documents <- store$memory$documents[1:2]
  fakes <- local_fake_reader_agents()
  ask <- function(question, document = documents[[1L]], answer = NULL, ...) {
    asked <- ask_rill(
      store,
      config,
      reader_id = config$actor_id,
      session_id = "session",
      document = document,
      question = question,
      request_key = rill_id(question, stats::runif(1)),
      ...
    )
    if (!is.null(answer)) {
      fakes$latest()$say(answer)
      fakes$latest()$end()
    } else {
      fakes$latest()$fail()
    }
    wait_until(asked$live$ended)
    asked
  }
  said <- function(agent) {
    vapply(agent$turns, \(turn) turn@text, character(1))
  }

  first <- ask("Who wrote it?", answer = "Ada.")
  ask("Elsewhere?", documents[[2L]], answer = "Yes.")
  failed <- ask("And when?")
  testthat::expect_identical(
    said(fakes$latest()),
    c("Who wrote it?", "Ada.")
  )
  testthat::expect_identical(
    failed$run$pinned_inputs$history_run_ids,
    list(first$run$run_id)
  )

  ask("Where?", answer = "London.")
  retried <- ask(
    "And when?",
    answer = "1843.",
    retry_of = store_get_agent_run(
      store,
      config$actor_id,
      failed$run$run_id
    )
  )
  testthat::expect_identical(retried$run$retry_of_run_id, failed$run$run_id)
  testthat::expect_identical(
    retried$run$pinned_inputs,
    failed$run$pinned_inputs
  )
  testthat::expect_identical(
    said(fakes$latest()),
    c("Who wrote it?", "Ada.")
  )

  # Failed attempts since then don't push out what the question followed.
  for (attempt in 1:10) {
    ask("Anything else?")
  }
  ask(
    "And when?",
    answer = "1843.",
    retry_of = store_get_agent_run(
      store,
      config$actor_id,
      failed$run$run_id
    )
  )
  testthat::expect_identical(
    said(fakes$latest()),
    c("Who wrote it?", "Ada.")
  )

  config$agent_model <- "anthropic/another-model"
  allow_test_questions(store, config)
  moved <- ask("Why?", answer = "Because.")
  testthat::expect_null(fakes$latest()$turns)
  testthat::expect_identical(moved$new_conversation, TRUE)
})

testthat::test_that("truncated replies alone do not signal a provider change", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  store <- rill_store(config)
  allow_test_questions(store, config)
  fakes <- local_fake_reader_agents()
  ask <- function(key) {
    asked <- ask_rill(
      store,
      config,
      reader,
      "session",
      store$memory$documents[[1L]],
      "Why?",
      key
    )
    testthat::expect_length(asked$run$pinned_inputs$history_run_ids, 0L)
    fakes$latest()$say("Because")
    fakes$latest()$end(finish_reason = "max_tokens")
    wait_until(asked$live$ended)
    asked$new_conversation
  }
  testthat::expect_identical(ask("first"), FALSE)
  testthat::expect_identical(ask("second"), FALSE)
  config$agent_model <- "anthropic/another-model"
  allow_test_questions(store, config)
  testthat::expect_identical(ask("moved"), TRUE)
  testthat::expect_identical(ask("same"), FALSE)
})

testthat::test_that("Retry requires every original exchange in order", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  fakes <- local_fake_reader_agents()
  documents <- sample_rill_data()$documents
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    allow_test_questions(store, config)
    ask <- function(key, document = documents[[1L]], retry = NULL) {
      asked <- ask_rill(
        store,
        config,
        reader,
        "session",
        document,
        "Why?",
        key,
        retry_of = retry
      )
      if (key == "failed") {
        fakes$latest()$fail()
      } else if (key == "cut-off") {
        fakes$latest()$say("The missing number is")
        fakes$latest()$end(finish_reason = "max_tokens")
      } else {
        fakes$latest()$say(key)
        fakes$latest()$end()
      }
      wait_until(asked$live$ended)
      store_get_agent_run(store, reader, asked$run$run_id)
    }
    first <- ask("first")
    second <- ask("second")
    testthat::expect_identical(
      second$pinned_inputs$history_run_ids,
      list(first$run_id)
    )
    other <- ask("other", documents[[2L]])
    partial <- ask("cut-off")
    testthat::expect_identical(partial$terminal_reason, "max_tokens")
    testthat::expect_match(
      answer_message(partial, documents[[1L]]),
      "Partial answer"
    )
    failed <- ask("failed")
    testthat::expect_identical(
      vapply(fakes$latest()$turns, \(turn) turn@text, ""),
      c("Why?", "first", "Why?", "second")
    )
    testthat::expect_identical(
      unlist(failed$pinned_inputs$history_run_ids),
      c(first$run_id, second$run_id)
    )
    agents <- length(fakes$agents)
    for (id in c(
      "unavailable",
      other$run_id,
      failed$run_id,
      first$run_id,
      partial$run_id
    )) {
      changed <- failed
      changed$pinned_inputs$history_run_ids[[2L]] <- id
      testthat::expect_error(
        ask(paste0("retry-", id), retry = changed),
        class = "rill_agent_history_changed"
      )
    }
    testthat::expect_length(fakes$agents, agents)
    retried <- ask("retry", retry = failed)
    testthat::expect_identical(retried$retry_of_run_id, failed$run_id)
    testthat::expect_identical(
      vapply(fakes$latest()$turns, \(turn) turn@text, ""),
      c("Why?", "first", "Why?", "second")
    )
  }
})

testthat::test_that("a marked passage past the end of a long copy can be cited", {
  config <- ask_rill_test_config()
  config$actor_id <- "reader-1"
  fakes <- local_fake_reader_agents()
  store <- highlight_test_store("memory")
  allow_test_questions(store, config)
  document <- store_get_document(store, "reader-1", "story-1")
  highlight_save(
    store,
    "reader-1",
    "mark",
    document$document_id,
    "Bring a coat"
  )
  testthat::local_mocked_bindings(rill_agent_document_max_bytes = \() 20L)
  asked <- ask_rill(
    store,
    config,
    "reader-1",
    "session",
    document,
    "Why?",
    "key"
  )
  evidence <- fakes$latest()$evidence
  testthat::expect_identical(evidence$cite("Bring a coat"), "Quotation 1: [^1]")
  fakes$latest()$fail()
  wait_until(asked$live$ended)
})

testthat::test_that("a link in an older answer isn't trusted", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  link <- "https://found.example/page"
  ask <- function(key) {
    ask_rill(store, config, config$actor_id, "session", document, "Why?", key)
  }
  knows <- function(version) {
    force(version)
    local({
      testthat::local_mocked_bindings(question_policy_version = \() version)
      first <- ask(paste("first", version))
      fakes$latest()$evidence$learn(link, web = TRUE)
      fakes$latest()$say(sprintf("See [this](%s).", link))
      fakes$latest()$end()
      wait_until(first$live$ended)
    })
    followup <- ask(paste("then", version))
    known <- fakes$latest()$evidence$knows(link)
    fakes$latest()$fail()
    wait_until(followup$live$ended)
    known
  }
  testthat::expect_identical(knows("ask-rill-v6"), FALSE)
  testthat::expect_identical(knows(question_policy_version()), TRUE)
})

testthat::test_that("a question carries the open story's highlights", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  config$actor_id <- "reader-1"
  fakes <- local_fake_reader_agents()
  sent <- function() {
    vapply(fakes$latest()$highlights, \(one) one$note %||% one$passage, "")
  }
  for (backend in c("memory", "postgres")) {
    store <- highlight_test_store(backend)
    allow_test_questions(store, config)
    add_newsletter_test_story(store, 2L)
    ask <- function(key, retry = NULL) {
      asked <- ask_rill(
        store,
        config,
        "reader-1",
        "session",
        store_get_document(store, "reader-1", "story-1"),
        "Why?",
        key,
        retry_of = retry
      )
      fakes$latest()$fail()
      wait_until(asked$live$ended)
      store_get_agent_run(store, "reader-1", asked$run$run_id)
    }

    none <- ask("none")
    testthat::expect_length(sent(), 0L)
    testthat::expect_disjoint(names(none$pinned_inputs), "highlight_ids")

    mark_test_passage(store, "captain waved", note = "Kind of them")
    mark_test_passage(store, "Bring a coat")
    highlight_save(
      store,
      "reader-1",
      "other",
      store_get_document(store, "reader-1", "story-2")$document_id,
      "The mayor",
      note = "About another story"
    )
    failed <- ask("failed")
    testthat::expect_identical(sent(), c("Kind of them", "Bring a coat"))
    testthat::expect_identical(
      failed$pinned_inputs$highlight_ids,
      list("captain waved", "Bring a coat")
    )
    testthat::expect_no_match(
      as.character(canonical_json(failed$pinned_inputs)),
      "Kind of them"
    )

    # Trying again sends none that were made or removed since.
    highlight_remove(store, "reader-1", "Bring a coat")
    mark_test_passage(store, "Nobody minded")
    ask("retry", failed)
    testthat::expect_identical(sent(), "Kind of them")
  }
})

testthat::test_that("a long conversation sends only its latest part", {
  exchange <- function(run_id, bytes, destination = "here") {
    list(
      run_id = run_id,
      response_text = strrep("x", bytes),
      pinned_inputs = list(question = "", data_destination_id = destination)
    )
  }
  now <- list(data_destination_id = "here")
  ids <- \(runs) vapply(question_history(runs, now), `[[`, "", "run_id")

  testthat::expect_identical(
    ids(list(exchange("a", 30000), exchange("b", 20000), exchange("c", 20000))),
    c("b", "c")
  )
  testthat::expect_identical(
    ids(list(exchange("a", 1), exchange("b", 1, "there"), exchange("c", 1))),
    "c"
  )
  testthat::expect_identical(ids(list(exchange("a", 50000))), character())
  testthat::expect_identical(
    question_context_changed(list(exchange("a", 50000)), now),
    FALSE
  )
  memory <- exchange("a", 1)
  memory$pinned_inputs$reader_memory <- list("fact")
  testthat::expect_identical(question_context_changed(list(memory), now), TRUE)
  cut <- exchange("cut", 50000)
  cut$terminal_reason <- "max_tokens"
  testthat::expect_identical(ids(list(exchange("a", 1), cut)), "a")
  cut$pinned_inputs$data_destination_id <- "there"
  testthat::expect_identical(ids(list(exchange("a", 1), cut)), character())
})

testthat::test_that("an agent that can't be set up leaves a failed run behind", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  testthat::local_mocked_bindings(
    rill_reader_agent = \(...) rlang::abort("No key.", class = "test_no_key")
  )
  asked <- ask_rill(
    store,
    config,
    reader_id = config$actor_id,
    session_id = "session",
    document = store$memory$documents[[1L]],
    question = "Why?",
    request_key = "first"
  )
  testthat::expect_identical(asked$run$status, "failed")
  testthat::expect_identical(
    asked$run$terminal_reason,
    "setup_error:test_no_key"
  )
  testthat::expect_s3_class(asked$error, "test_no_key")
  testthat::expect_null(asked$live)
})

testthat::test_that("a retry is refused once its conditions have changed", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  config$agent_model <- "openai/gpt-test"
  store <- rill_store(config)
  allow_test_questions(store, config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  ask <- function(memory_access = NULL, retry_of = NULL) {
    ask_rill(
      store,
      config,
      reader_id = config$actor_id,
      session_id = "session",
      document = document,
      question = "Why?",
      request_key = rill_id("ask", stats::runif(1)),
      retry_of = retry_of,
      memory_access = memory_access
    )
  }
  fail <- function(asked) {
    force(asked)
    fakes$latest()$fail()
    wait_until(asked$live$ended)
    asked$live$run
  }
  access <- reader_memory_access(store, config$actor_id)
  saved <- reader_memory_accept(
    access,
    reader_memory_propose(access, "An accepted preference")
  )
  without_memory <- fail(ask())
  with_memory <- fail(ask(access))
  runs <- length(store$memory$agent_runs)

  testthat::expect_error(
    ask(access, retry_of = without_memory),
    class = "rill_agent_memory_changed"
  )
  testthat::expect_error(
    ask(retry_of = with_memory),
    class = "rill_agent_memory_changed"
  )
  reader_memory_archive(
    access,
    saved$memory_id,
    saved$decision$id,
    "another-session"
  )
  testthat::expect_error(
    ask(access, retry_of = with_memory),
    class = "rill_agent_memory_changed"
  )
  testthat::expect_length(fakes$agents, 2L)

  config$agent_model <- "anthropic/another-model"
  allow_test_questions(store, config)
  testthat::expect_error(
    ask(retry_of = without_memory),
    class = "rill_agent_runtime_changed"
  )
  testthat::expect_length(store$memory$agent_runs, runs)
})

testthat::test_that("a question isn't sent before the Reader agrees", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  fakes <- local_fake_reader_agents()
  ask <- function(reader_id, config) {
    ask_rill(
      store,
      config,
      reader_id = reader_id,
      session_id = "session",
      document = store$memory$documents[[1L]],
      question = "Why?",
      request_key = rill_id("ask", stats::runif(1))
    )
  }
  allow_test_questions(store, config, "reader-2")

  refused <- "rill_question_destination_unconfirmed"
  testthat::expect_error(ask("reader-1", config), class = refused)
  elsewhere <- config
  elsewhere$agent_base_url <- "https://models.example/v1"
  testthat::expect_error(ask("reader-2", elsewhere), class = refused)
  testthat::expect_length(fakes$agents, 0L)
  testthat::expect_length(
    Filter(\(run) identical(run$kind, "question"), store$memory$agent_runs),
    0L
  )

  testthat::expect_identical(
    ask("reader-2", config)$run$status,
    "running"
  )
})

testthat::test_that("a follow-up keeps the gap beside the unsupported detail", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  ask <- function(key) {
    ask_rill(store, config, config$actor_id, "session", document, "What?", key)
  }
  first <- ask("first")
  fakes$latest()$cite("Rill is a feed reader.")
  fakes$latest()$say("Rill is a feed reader. [^1] It costs $15.")
  fakes$latest()$end()
  wait_until(first$live$ended)
  next_question <- ask("next")
  testthat::expect_identical(
    fakes$latest()$turns[[2L]]@text,
    "Rill is a feed reader. It costs $15. [Number not in the source]"
  )
  fakes$latest()$fail()
  wait_until(next_question$live$ended)
})

testthat::test_that("an answer can repeat a number from an earlier question", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  document <- store$memory$documents[[1L]]
  fakes <- local_fake_reader_agents()
  ask <- function(question, answer) {
    asked <- ask_rill(
      store,
      config,
      config$actor_id,
      "session",
      document,
      question,
      request_key = question
    )
    fakes$latest()$cite("Rill is a feed reader.")
    fakes$latest()$say(answer)
    fakes$latest()$end()
    wait_until(asked$live$ended)
    asked$live$run$response_text
  }
  ask("Is the fare $81?", "Rill is a feed reader. [^1]")
  repeated <- "You asked about $81; the story doesn't give that fare. [^1]"
  testthat::expect_identical(ask("Can you clarify?", repeated), repeated)
  testthat::expect_identical(
    ask("And so?", "The fare is $81. [^1]"),
    "The fare is $81. [^1] *[Number not in the source]*"
  )
})

testthat::test_that("an answer reads the same on reopen, copy, rating and Retry", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  reader <- config$actor_id
  fakes <- local_fake_reader_agents()
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, reader)
    doc <- sample_rill_data()$documents[[1L]]
    allow_test_questions(store, config)
    ask <- function(key, retry = NULL) {
      ask_rill(
        store,
        config,
        reader,
        "session",
        doc,
        "What is it?",
        key,
        retry_of = retry
      )
    }
    first <- ask("first")
    fakes$latest()$cite("Rill is a feed reader.")
    fakes$latest()$say("It isn't a database, but a reader. [^1]")
    fakes$latest()$end()
    wait_until(first$live$ended)
    run <- store_get_agent_run(store, reader, first$run$run_id, history = TRUE)
    said <- "It isn't a database, but a reader."
    testthat::expect_identical(run$response_text, paste(said, "[^1]"))
    testthat::expect_match(answer_message(run, doc), said, fixed = TRUE)
    testthat::expect_match(answer_message(run, doc), "rill-passage")
    feedback <- feedback_target(store, reader, "question", run)
    testthat::expect_identical(
      feedback$snapshot$output$response,
      run$response_text
    )
    testthat::expect_identical(
      copy_answer_ui(run)$attribs[["data-answer"]],
      said
    )
    failed <- ask("failed")
    fakes$latest()$fail()
    wait_until(failed$live$ended)
    retried <- ask("retry", failed$live$run)
    testthat::expect_identical(fakes$latest()$turns[[2L]]@text, said)
    retried$live$stop("reader_cancelled")
    fakes$latest()$end("reader_cancelled")
    wait_until(retried$live$ended)
    testthat::expect_identical(retried$live$run$status, "cancelled")
  }
})
