# Asking Rill about one Document.
#
# Nothing in this file knows about browser sessions. A question belongs to the
# Reader, and its answer keeps arriving whether or not anyone is watching.

question_history_max_bytes <- function() {
  40000L
}

question_reader_memory_key <- function(pinned_inputs) {
  if ("reader_memory" %in% names(pinned_inputs)) {
    as.character(canonical_json(pinned_inputs$reader_memory))
  } else {
    "off"
  }
}

question_same_context <- function(previous, current) {
  identical(previous$data_destination_id, current$data_destination_id) &&
    identical(
      question_reader_memory_key(previous),
      question_reader_memory_key(current)
    )
}

# Even a partial answer can establish that the Reader has already seen the
# change notice. An empty history alone can also mean the byte limit was hit.
question_context_changed <- function(runs, pinned_inputs) {
  for (run in rev(runs)) {
    if (store_scalar_string(run$response_text)) {
      return(!question_same_context(run$pinned_inputs, pinned_inputs))
    }
  }
  FALSE
}

# The finished exchanges that go back to the model, oldest first. A change of
# Reader Memory or provider starts a new conversation (ADR 0011), so only the
# latest unbroken stretch counts.
question_history <- function(runs, pinned_inputs) {
  kept <- list()
  bytes <- 0
  for (run in rev(Filter(
    \(run) store_scalar_string(run$response_text),
    runs
  ))) {
    if (!question_same_context(run$pinned_inputs, pinned_inputs)) {
      break
    }
    # A token-truncated answer stays visible for the Reader to rate.
    # It is not a finished exchange, even when the Run says completed.
    if (answer_is_partial(run)) {
      next
    }
    bytes <- bytes +
      nchar(run$pinned_inputs$question, type = "bytes") +
      max(
        nchar(run$response_text, type = "bytes"),
        nchar(answer_reuse_text(run), type = "bytes")
      )
    if (bytes > question_history_max_bytes()) {
      break
    }
    kept <- c(list(run), kept)
  }
  kept
}

# Failed attempts can push the original exchanges out of the recent list.
# Read those exact IDs again. Retry must never send a shorter conversation.
question_retry_history <- function(store, reader_id, pinned, document) {
  ids <- pinned$history_run_ids
  if (
    !(is.list(ids) || is.character(ids)) ||
      !all(vapply(ids, store_scalar_string, logical(1))) ||
      anyDuplicated(unlist(ids)) > 0L
  ) {
    abort_question_history_changed()
  }
  history <- lapply(ids, function(id) {
    run <- store_get_agent_run(store, reader_id, id)
    if (
      !identical(run$kind, "question") ||
        (!is.null(pinned$conversation_id) &&
          !identical(conversation_id(run), pinned$conversation_id)) ||
        !identical(run$status, "completed") ||
        !store_scalar_string(run$pinned_inputs$question) ||
        !store_scalar_string(run$response_text) ||
        !answer_copy_matches(run$pinned_inputs, document)
    ) {
      abort_question_history_changed()
    }
    run
  })
  if (length(question_history(history, pinned)) != length(history)) {
    abort_question_history_changed()
  }
  history
}

question_history_turns <- function(history, document) {
  turns <- lapply(history, function(run) {
    run <- verified_answer(run, document)
    list(
      ellmer::UserTurn(list(ellmer::ContentText(run$pinned_inputs$question))),
      # An unknown cost would make Deputy's cost limit stop the next answer.
      ellmer::AssistantTurn(
        # The markers only mean something to the run that made them.
        list(ellmer::ContentText(answer_reuse_text(run))),
        tokens = c(0, 0, 0),
        cost = 0
      )
    )
  })
  unlist(turns, recursive = FALSE)
}

# A fresh visit reopens the story behind an answer that is still on its way,
# or one that failed within the last few minutes so that Retry stays in view
# after a reload.
question_run_reopens <- function(run, now = Sys.time(), window = 10 * 60) {
  if (!agent_run_ended(run)) {
    return(TRUE)
  }
  if (!run$status %in% c("failed", "interrupted")) {
    return(FALSE)
  }
  terminal_at <- tryCatch(
    as.POSIXct(run$terminal_at %||% NA_character_, tz = "UTC"),
    error = \(error) as.POSIXct(NA, tz = "UTC")
  )
  length(terminal_at) == 1L &&
    !is.na(terminal_at) &&
    difftime(now, terminal_at, units = "secs") <= window
}

question_policy_version <- function() {
  "ask-rill-v7"
}

# Retry repeats the same question under the same conditions. When those have
# changed, asking again is a new question, not a retry.
assert_question_memory_unchanged <- function(pinned_inputs, memory_access) {
  enabled <- !is.null(memory_access)
  if (!identical("reader_memory" %in% names(pinned_inputs), enabled)) {
    cli::cli_abort(
      c(
        "Reader Memory was turned on or off since you asked.",
        "i" = "Ask your question again to use the current setting."
      ),
      class = "rill_agent_memory_changed"
    )
  }
  if (enabled) {
    tryCatch(
      reader_memory_consult(memory_access, pinned_inputs$reader_memory),
      graft_artifact_error = function(error) {
        cli::cli_abort(
          c(
            "Your Reader Memory changed since you asked.",
            "i" = "Ask your question again to use it as it is now."
          ),
          class = "rill_agent_memory_changed",
          parent = error
        )
      }
    )
  }
  invisible(NULL)
}

assert_question_runtime_unchanged <- function(pinned_inputs, runtime) {
  current <- c(runtime, list(policy_version = question_policy_version()))
  if (!identical(pinned_inputs[names(current)], current)) {
    cli::cli_abort(
      c(
        "Rill's model changed since you asked.",
        "i" = "Ask your question again to send it to the current model."
      ),
      class = "rill_agent_runtime_changed"
    )
  }
  invisible(NULL)
}

# Start answering one question. The result holds the `run`, and:
# * `live`, when this call started the answer.
# * `new_conversation`, TRUE when earlier exchanges about this Document were
#   left out because Reader Memory or the provider changed.
# * `error`, when the agent couldn't be set up.
ask_rill <- function(
  store,
  config,
  reader_id,
  session_id,
  document,
  question,
  request_key,
  retry_of = NULL,
  memory_access = NULL,
  orientation_selection = NULL,
  agent_factory = rill_reader_agent,
  previous = latest_question(store, reader_id, document$document_id),
  timezone = Sys.timezone()
) {
  run_id <- rill_id("agent-run", reader_id, request_key)
  existing <- store_get_agent_run(store, reader_id, run_id)
  if (!is.null(existing)) {
    return(list(run = existing))
  }
  check_question_request(store, reader_id, run_id, retry_of$run_id)
  assert_question_destination(store, reader_id, config)

  pinned <- retry_of$pinned_inputs
  if (!is.null(retry_of)) {
    if (!answer_copy_matches(pinned, document)) {
      cli::cli_abort(
        "The original copy is unavailable. Ask a new question about this copy.",
        class = "rill_agent_copy_changed"
      )
    }
    assert_question_memory_unchanged(pinned, memory_access)
    history <- question_retry_history(store, reader_id, pinned, document)
  }
  memory_basis <- if (!is.null(memory_access)) {
    pinned$reader_memory %||%
      lapply(
        reader_memory_list(memory_access, consult = TRUE),
        `[[`,
        "basis"
      )
  }
  highlights <- question_highlights(store, reader_id, document, pinned)
  evidence <- answer_evidence(document)
  # A marked passage can be past the part of a long story that the model gets.
  for (one in highlights) {
    evidence$open(document, one$passage)
  }
  evidence$wrote(list(question, lapply(highlights, `[[`, "note")))
  research <- ask_rill_research(
    store,
    reader_id,
    config,
    document,
    evidence,
    timezone
  )
  agent <- tryCatch(
    agent_factory(
      document = document,
      reader_id = reader_id,
      session_id = session_id,
      model = config$agent_model,
      base_url = config$agent_base_url %||% "",
      memory_access = memory_access,
      memory_basis = memory_basis,
      evidence = evidence,
      highlights = highlights,
      research = research,
      notes = notes_enabled(config)
    ),
    error = \(error) error
  )
  destination <- rill_agent_data_destination_details(
    config$agent_model,
    base_url = config$agent_base_url %||% ""
  )
  runtime <- if (inherits(agent, "error")) {
    list(
      model = config$agent_model,
      data_destination = destination$label,
      data_destination_id = destination$id
    )
  } else {
    rill_agent_runtime_identity(
      agent,
      config$agent_model,
      configured_destination = destination$label,
      configured_destination_id = destination$id
    )
  }
  if (!is.null(retry_of)) {
    assert_question_runtime_unchanged(pinned, runtime)
  }

  new_context <- FALSE
  if (is.null(pinned)) {
    if (
      !is.null(previous) &&
        !answer_copy_matches(previous$pinned_inputs, document)
    ) {
      abort_question_history_changed()
    }
    earlier <- if (is.null(previous)) {
      list()
    } else {
      store_list_question_agent_runs(
        store,
        reader_id,
        document$document_id,
        conversation = conversation_id(previous)
      )
    }
    if (
      !all(vapply(
        earlier,
        \(run) answer_copy_matches(run$pinned_inputs, document),
        TRUE
      ))
    ) {
      abort_question_history_changed()
    }
    pinned <- c(
      list(
        submission_id = request_key,
        entry_id = document$entry_id,
        document_id = document$document_id,
        document_content_hash = document$content_hash,
        document_record_hash = document$record_hash,
        orientation_selection = orientation_selection,
        research_scope = list(
          kind = "library",
          document_ids = document$document_id,
          web = research$web
        )
      ),
      runtime,
      list(
        question = question,
        policy_version = question_policy_version(),
        limits = rill_agent_run_limits(
          if (is.null(agent$usage_limits)) {
            rill_agent_usage_limits()
          } else {
            agent$usage_limits
          }
        )
      )
    )
    if (!is.null(memory_access)) {
      pinned$reader_memory <- memory_basis
    }
    if (length(highlights)) {
      pinned$highlight_ids <- lapply(highlights, `[[`, "highlight_id")
    }
    new_context <- question_context_changed(earlier, pinned)
    if (new_context) {
      previous <- NULL
    }
    pinned$conversation_id <- conversation_id(previous) %||% run_id
    pinned$conversation_parent <- previous$run_id
    history <- question_history(earlier, pinned)
    pinned$history_run_ids <- as.list(vapply(history, `[[`, "", "run_id"))
  }

  run <- store_begin_agent_run(
    store,
    reader_id = reader_id,
    kind = "question",
    request_key = request_key,
    pinned_inputs = pinned,
    worker_id = session_id,
    wall_time_seconds = rill_agent_wall_time_seconds(),
    retry_of_run_id = retry_of$run_id
  )
  if (inherits(agent, "error")) {
    run <- store_finish_agent_run(
      store,
      reader_id = reader_id,
      run_id = run$run_id,
      worker_id = session_id,
      status = "failed",
      terminal_reason = paste0("setup_error:", class(agent)[[1L]])
    )
    return(list(run = run, error = agent))
  }
  if (length(history)) {
    agent$set_turns(question_history_turns(history, document))
    evidence$wrote(lapply(history, \(run) run$pinned_inputs$question))
    # Under these rules, Rill took out any link it hadn't seen. An older answer
    # can still have one that the model made up.
    checked <- Filter(
      \(run) {
        identical(run$pinned_inputs$policy_version, question_policy_version())
      },
      history
    )
    evidence$learn(lapply(checked, \(run) text_links(run$response_text)))
  }

  live <- supervise_agent_run(
    store,
    run,
    interrupt = \(reason) agent$interrupt(reason),
    wall_time_seconds = rill_agent_wall_time_seconds()
  )
  keep_run_record(live, agent, config$run_records, evidence)
  # The browser shows that Rill is on it before the provider holds up R.
  later::later(
    \() stream_answer(live, agent, question, evidence, research),
    0
  )
  list(
    run = run,
    live = live,
    new_conversation = new_context
  )
}

stream_answer <- function(live, agent, question, evidence, research = NULL) {
  if (live$ended()) {
    return(invisible(NULL))
  }
  fallback <- new.env(parent = emptyenv())
  fallback$draft <- ""
  finish_trace <- telemetry_finalizer(telemetry_start("ask_rill.answer"))
  end <- function(error = NULL) {
    result <- tryCatch(agent$last_run(), error = \(error) NULL)
    if (!nzchar(trimws(live$text))) {
      live$say(fallback$draft)
    }
    ending <- answer_ending(result, error, live$text)
    response <- answer_known_markers(
      without_provider_marks(live$text),
      live$evidence
    )
    # A link that Rill takes out can't stand in for a source below.
    response <- answer_known_links(response, evidence$links())
    if (ending$finished && identical(ending$reason, "complete")) {
      response <- answer_checked_text(
        response,
        live$evidence,
        evidence$basis(question)
      )
    }
    live$finish(
      ending$reason,
      finished = ending$finished,
      usage = agent_result_usage(result),
      deputy_run_id = result$run_id,
      response_text = response,
      evidence = cited_evidence(without_footnotes(response), live$evidence)
    )
    finish_trace(
      if (ending$finished) "ok" else "unset",
      list(
        "ask_rill.outcome" = live$run$status,
        "ask_rill.stop_reason" = live$run$terminal_reason
      )
    )
    NULL
  }
  drain <- coro::async(function() {
    stream <- agent$stream_async(
      question,
      stream = "content",
      run_context = list(rill_agent_run_id = live$run$run_id)
    )
    repeat {
      chunk <- coro::await(stream())
      if (coro::is_exhausted(chunk)) {
        break
      }
      learn_from_chunk(evidence, chunk)
      live$do(research_activity(chunk, research))
      if (inherits(chunk, "ellmer::ContentToolResult")) {
        live$evidence <- evidence$passages()
        # Some models write the whole answer before they look anything up.
        if (nzchar(trimws(live$text))) {
          fallback$draft <- live$text
        }
      }
      live$say(answer_text_with(live$text, chunk))
    }
  })
  promises::then(drain(), \(value) end(), \(error) end(error))
  invisible(NULL)
}

# What a tool or a web search told the model, so Rill can tell a number or an
# address that came from there from one that came from nowhere.
learn_from_chunk <- function(evidence, chunk) {
  if (inherits(chunk, "ellmer::ContentToolResult")) {
    # The other tools keep their own record of what they found. Their replies also
    # have numbers that Rill made up, such as a story's place in a list.
    name <- if (is.null(chunk@request)) "" else chunk@request@name
    if (identical(name, "reader_memory")) {
      evidence$wrote(chunk@value)
    }
  } else if (inherits(chunk, "ellmer::ContentToolRequestSearch")) {
    evidence$learn(character(), web = TRUE)
  } else if (inherits(chunk, "ellmer::ContentToolResponseSearch")) {
    found <- Filter(
      \(source) inherits(source, "ellmer::WebSource"),
      chunk@sources
    )
    evidence$learn(lapply(found, \(source) source@url), web = TRUE)
  } else if (inherits(chunk, "ellmer::ContentCitation")) {
    evidence$learn(citation_link(chunk)$url, web = TRUE)
  }
}

citation_link <- function(chunk) {
  source <- chunk@source
  if (
    inherits(source, "ellmer::WebSource") &&
      grepl("^https?://", source@url %||% "", ignore.case = TRUE)
  ) {
    list(url = clean_link(source@url), title = source@title)
  }
}

# What the model says before it calls a tool isn't part of its answer.
answer_text_with <- function(text, chunk) {
  if (inherits(chunk, "ellmer::ContentToolResult")) {
    ""
  } else if (inherits(chunk, "ellmer::ContentCitation")) {
    # Some providers send the address apart from the words it belongs to.
    link <- citation_link(chunk)
    last <- utils::tail(strsplit(text, "\n\\s*\n")[[1L]], 1L)
    if (
      is.null(link) || any(link_key(text_links(last)) == link_key(link$url))
    ) {
      text
    } else {
      paste0(text, " ([", link_preview_host(link$url), "](", link$url, "))")
    }
  } else if (inherits(chunk, "ellmer::ContentText")) {
    paste0(text, chunk@text)
  } else if (is.character(chunk) && length(chunk) == 1L) {
    paste0(text, chunk)
  } else {
    text
  }
}

# Why the agent stopped, and whether it had finished its answer by then.
answer_ending <- function(result, error, text) {
  ending <- result$ending
  answered <- S7::S7_inherits(ending, deputy::RunEndingAnswered)
  failed <- S7::S7_inherits(ending, deputy::RunEndingFailed)
  if (failed) {
    error <- error %||% ending$error
  }
  # A limit is a better explanation than the error it causes.
  if (!is.null(error) && (is.null(ending) || answered || failed)) {
    return(list(
      reason = paste0("provider_error:", class(error)[[1L]]),
      finished = FALSE
    ))
  }
  reason <- agent_result_reason(result) %||% "no_result"
  if (!is.null(error)) {
    return(list(reason = reason, finished = FALSE))
  }
  if (!nzchar(trimws(text))) {
    return(list(
      reason = if (answered) "empty_answer" else reason,
      finished = FALSE
    ))
  }
  list(
    reason = reason,
    finished = answered ||
      # A long answer is kept, with a notice that it is cut short. Nothing else
      # that a provider cut off is safe to keep.
      (S7::S7_inherits(ending, deputy::RunEndingCutOff) &&
        identical(reason, "max_tokens")) ||
      (S7::S7_inherits(ending, deputy::RunEndingLimit) &&
        answer_was_final(result))
  )
}

# A token or cost limit can trip on the very response that completed the answer.
# That response is the last turn, whole, and asks for no more tools.
answer_was_final <- function(result) {
  last <- utils::tail(result$turns, 1L)
  length(last) == 1L &&
    inherits(last[[1L]], "ellmer::AssistantTurn") &&
    !result$cut_off &&
    !any(vapply(
      last[[1L]]@contents,
      inherits,
      logical(1),
      what = "ellmer::ContentToolRequest"
    ))
}

# Why a run ended, in one or two sentences for the Reader.
agent_run_explanation <- function(run) {
  reason <- run$terminal_reason %||% ""
  provider <- run$pinned_inputs$data_destination %||% "The model provider"
  http_status <- sub("^.*httr2_http_([0-9]{3})$", "\\1", reason)
  if (startsWith(provider, "ChatGPT at ")) {
    explanation <- chatgpt_explanation(sub("^.*:", "", reason))
    if (!is.null(explanation)) {
      return(explanation)
    }
  }
  if (!identical(http_status, reason)) {
    if (http_status %in% c("401", "403")) {
      return(paste(
        provider,
        "turned Rill down. Its API key may be missing, wrong, or not allowed",
        "to use this model."
      ))
    }
    if (identical(http_status, "404")) {
      return(paste(
        provider,
        "doesn't have the model that Rill is set to use."
      ))
    }
    if (identical(http_status, "429")) {
      return(paste(
        provider,
        "is turning requests away: too many at once, or the account has",
        "reached its limit. Try again in a minute."
      ))
    }
    if (startsWith(http_status, "5")) {
      return(paste(
        provider,
        "is having trouble. Try again in a minute."
      ))
    }
    return(paste(provider, "didn't accept the request."))
  }
  if (grepl("httr2_failure$", reason)) {
    return(paste0(
      "Rill couldn't reach ",
      provider,
      ", or it took too long to reply."
    ))
  }
  if (startsWith(reason, "interrupt_unconfirmed")) {
    return(paste(provider, "stopped responding, so Rill gave up on it."))
  }
  if (startsWith(reason, "setup_error")) {
    return(paste(
      "Rill couldn't start its model. Check the RILL_AGENT_MODEL setting and",
      "the provider's API key."
    ))
  }
  switch(
    reason,
    max_tokens = paste(
      "This answer is cut short: it reached the longest reply the model gives."
    ),
    context_window = "The conversation reached the model's size limit.",
    content_filter = "The model provider stopped the reply with a content filter.",
    wall_time_limit = "Rill ran out of time.",
    request_limit = ,
    tool_call_limit = ,
    input_token_limit = ,
    output_token_limit = ,
    total_token_limit = ,
    cost_limit = "Rill reached its limit for a single run.",
    process_restarted = ,
    lease_expired = "Rill restarted before it could finish.",
    not_saved = paste(
      "Rill couldn't save how this ended. Copy the answer now if you need it."
    ),
    empty_answer = "The model replied without an answer.",
    "Something went wrong before Rill could finish."
  )
}
