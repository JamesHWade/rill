# Reading checks: fixed stories, questions, and model replies that show whether
# Rill opens the right passage, admits what a story doesn't say, and recovers
# when a run goes wrong. A scripted model stands in for the provider, so
# everything except the model's words is Rill's own code. See
# docs/reading-evaluation.md.

reading_eval_suite <- function(path = NULL) {
  path <- path %||%
    system.file("evals", "reading-cases.json", package = "rill")
  suite <- jsonlite::fromJSON(path, simplifyVector = FALSE)
  documents <- lapply(suite$documents, reading_eval_document)
  suite$cases <- lapply(suite$cases, function(case) {
    case$stories <- documents[unlist(case$documents)]
    case$attempts <- lapply(case$attempts, function(attempt) {
      attempt$stories <- documents[unlist(attempt$arrivals)]
      attempt$replies <- reading_eval_name_documents(attempt$replies, documents)
      attempt
    })
    input_hash <- reading_eval_input_hash(case)
    if (!identical(case$input_hash, input_hash)) {
      cli::cli_abort(
        c(
          "The inputs of the case {.val {case$case_id}} have changed.",
          "i" = "Results for its old inputs can't be compared with new ones.",
          "i" = "If you meant to change it, set its {.field input_hash} to {.val {input_hash}}."
        ),
        class = "rill_reading_eval_case_changed"
      )
    }
    case
  })
  names(suite$cases) <- vapply(suite$cases, `[[`, "", "case_id")
  suite
}

# `filler` repeats a paragraph, for a story too long to write out in the file.
reading_eval_document <- function(record) {
  paragraphs <- c(
    unlist(record$markdown),
    rep(record$filler$paragraph, record$filler$times %||% 0L),
    unlist(record$ending)
  )
  record[c("markdown", "filler", "ending")] <- NULL
  do.call(
    new_rill_document,
    c(
      record,
      list(
        markdown = paste(paragraphs, collapse = "\n\n"),
        producer = "rill-reading-checks",
        producer_version = "1"
      )
    )
  )
}

# A script writes `@name` for the ID of a Document.
reading_eval_name_documents <- function(replies, documents) {
  rapply(
    replies,
    function(value) {
      named <- match(value, paste0("@", names(documents)))
      if (is.na(named)) value else documents[[named]]$document_id
    },
    classes = "character",
    how = "replace"
  )
}

# What a case asks of Rill. The model's replies are not part of it, so that
# two models or prompts can be compared on the same inputs.
reading_eval_input_hash <- function(case) {
  pins <- \(stories) {
    lapply(
      unname(stories),
      `[`,
      c("document_id", "content_hash", "record_hash")
    )
  }
  rill_id(
    "reading-case",
    canonical_json(list(
      kind = case$kind,
      question = case$question %||% "",
      stories = pins(case$stories),
      arrivals = lapply(case$attempts, \(attempt) pins(attempt$stories))
    ))
  )
}

# Runs each case through Rill and scores what happened.
run_reading_eval <- function(suite = reading_eval_suite()) {
  provider <- start_scripted_provider(lapply(suite$cases, function(case) {
    last <- case$attempts[[length(case$attempts)]]
    list(
      replies = unlist(
        lapply(case$attempts, `[[`, "replies"),
        recursive = FALSE
      ),
      repeats = isTRUE(last$repeats)
    )
  }))
  on.exit(provider$stop(), add = TRUE)
  previous_options <- rill_agent_limit_requests()
  on.exit(options(previous_options), add = TRUE)
  # R spends longer compiling the agents' short-lived functions than running
  # them.
  compiling <- compiler::enableJIT(0L)
  on.exit(compiler::enableJIT(compiling), add = TRUE)
  # The scripted provider ignores the key. This keeps a real one out of it.
  withr::local_envvar(OPENAI_API_KEY = "scripted")

  lapply(suite$cases, function(case) {
    observed <- withCallingHandlers(
      reading_eval_observe(case, provider),
      # Turning down a quotation and cutting an answer short are what some of
      # the cases are for.
      warning = function(warning) {
        if (
          inherits(warning, "ellmer_tool_failure") ||
            grepl("truncated", conditionMessage(warning), fixed = TRUE)
        ) {
          invokeRestart("muffleWarning")
        }
      }
    )
    reading_eval_outcome(case, observed)
  })
}

# One case, from the Reader's request to what they end up seeing.
reading_eval_observe <- function(case, provider) {
  config <- list(
    demo_mode = FALSE,
    actor_id = "reading-check",
    agent_model = "openai_compatible/scripted",
    agent_base_url = provider$url(case$case_id),
    agent_policy_url = "https://provider.example/privacy",
    orientation_enabled = TRUE
  )
  store <- reading_eval_store(config, case$stories)
  sent <- \() length(provider$requests(case$case_id))
  agents <- list()
  watched <- function(factory) {
    function(...) {
      agent <- factory(...)
      agents <<- c(agents, list(agent))
      agent
    }
  }
  attempt <- switch(
    case$kind,
    question = reading_eval_ask,
    orientation = reading_eval_orient
  )

  attempts <- list()
  for (index in seq_along(case$attempts)) {
    for (story in case$attempts[[index]]$stories) {
      reading_eval_add_story(store, story)
    }
    start <- attempt(case, index, attempts, store, config, watched)
    first <- start()
    before <- sent()
    # The same request again must not start or cost anything.
    again <- start()
    attempts[[index]] <- c(
      first,
      list(repeated = again$started || sent() > before)
    )
  }
  list(
    attempts = attempts,
    # Asking again can build an agent that never gets to work.
    agents = Filter(\(agent) length(agent$get_turns()) > 0L, agents),
    requests = provider$requests(case$case_id),
    run_count = length(store$memory$agent_runs)
  )
}

# A Library in memory that holds only the case's stories.
reading_eval_store <- function(config, stories) {
  store <- rill_store(list(demo_mode = TRUE, actor_id = config$actor_id))
  store$memory$entries <- store$memory$entries[0L, , drop = FALSE]
  store$memory$documents <- list()
  store$memory$document_heads <- character()
  store$memory$agent_runs <- list()
  store$memory$orientations <- list()
  for (story in stories) {
    reading_eval_add_story(store, story)
  }
  store
}

reading_eval_add_story <- function(store, document) {
  store_upsert_entries(
    store,
    data.frame(
      entry_id = document$entry_id,
      feed_id = store$memory$feeds$feed_id[[1L]],
      external_id = document$entry_id,
      url = document$source_url,
      canonical_url = NA_character_,
      title = document$title,
      author = document$author,
      summary = NA_character_,
      feed_content = NA_character_,
      published_at = document$published_at,
      inserted_at = utc_now(),
      content_hash = document$content_hash
    )
  )
  store_save_document(store, document)
  # The stories keep the dates they were written with, and a saved story stays in
  # Unread however old it is.
  store_set_entry_flag(
    store,
    store$private_reader_id,
    document$entry_id,
    "saved",
    TRUE
  )
}

reading_eval_wait <- function(ended, case, seconds = 30) {
  deadline <- Sys.time() + seconds
  while (!ended()) {
    if (Sys.time() > deadline) {
      cli::cli_abort(
        "The case {.val {case$case_id}} didn't end within {seconds} seconds.",
        class = "rill_reading_eval_timeout"
      )
    }
    later::run_now(0.05)
  }
}

# Each of these returns a function that makes one request the way Rill's own
# pages do, and says whether that `started` a run.
reading_eval_ask <- function(case, index, earlier, store, config, watched) {
  reader_id <- config$actor_id
  set_questions_enabled(store, reader_id, TRUE, config)
  entry_id <- case$stories[[1L]]$entry_id
  function() {
    asked <- ask_rill(
      store,
      config,
      reader_id = reader_id,
      session_id = "reading-check",
      document = store_get_document(store, reader_id, entry_id),
      question = case$question,
      request_key = paste(case$case_id, index, sep = "-"),
      retry_of = if (index > 1L) earlier[[index - 1L]]$run,
      agent_factory = watched(rill_reader_agent)
    )
    if (!is.null(asked$error)) {
      stop(asked$error)
    }
    if (!is.null(asked$live)) {
      reading_eval_wait(asked$live$ended, case)
    }
    run <- store_get_agent_run(store, reader_id, asked$run$run_id)
    answered <- identical(run$status, "completed")
    cut_short <- answered && !identical(run$terminal_reason, "complete")
    # Evaluate the scripted reply and its original citations together, even
    # if Rill removed a statement from the reader-visible answer.
    output <- if (answered) asked$live$text %||% run$response_text
    evidence <- if (answered && !is.null(asked$live$text)) {
      cited_evidence(without_footnotes(output), asked$live$evidence)
    } else {
      run$evidence
    }
    list(
      started = !is.null(asked$live),
      run = run,
      shown = if (cut_short) {
        "answer, cut short"
      } else if (answered) {
        "answer"
      } else {
        "explanation"
      },
      explanation = if (cut_short || !answered) agent_run_explanation(run),
      output = output,
      evidence = evidence,
      passages = if (answered) {
        lapply(evidence, function(passage) {
          list(
            quote = passage$quote,
            document_id = passage$source$document_id %||%
              run$pinned_inputs$document_id
          )
        })
      }
    )
  }
}

reading_eval_orient <- function(case, index, earlier, store, config, watched) {
  reader_id <- config$actor_id
  confirm_orientation_destination(store, reader_id, config)
  function() {
    checked <- maintain_orientation_async(
      store,
      reader_id = reader_id,
      worker_id = "reading-check",
      model = config$agent_model,
      base_url = config$agent_base_url,
      destination_check = \() {
        orientation_destination_state(store, reader_id, config)
      },
      agent_factory = watched(rill_orientation_agent)
    )
    started <- identical(checked$status, "running")
    if (started) {
      reading_eval_wait(checked$live$ended, case)
    }
    run <- store_get_latest_agent_run(store, reader_id, "orientation")
    current <- store_get_orientation(store, reader_id)
    published <- identical(current$agent_run_id, run$run_id)
    list(
      started = started,
      run = run,
      shown = if (published) {
        "orientation"
      } else if (!is.null(current)) {
        "previous orientation"
      } else {
        "explanation"
      },
      explanation = if (!published) orientation_failure_message(run),
      output = if (!is.null(current)) {
        as.character(canonical_json(list(
          status = current$status,
          question = current$question,
          cards = lapply(
            current$cards,
            `[`,
            c("document_id", "interpretation", "why_now", "evidence")
          )
        )))
      },
      passages = lapply(current$cards, function(card) {
        list(quote = card$evidence, document_id = card$document_id)
      }),
      cards = current$cards
    )
  }
}
