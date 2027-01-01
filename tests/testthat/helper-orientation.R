register_orientation_test_run <- function(
  store,
  reader_id,
  run_id,
  status = "completed"
) {
  store$memory$agent_runs[[run_id]] <- list(
    run_id = run_id,
    reader_id = reader_id,
    kind = "orientation",
    request_key = paste0("test-orientation:", run_id),
    retry_of_run_id = NULL,
    status = status,
    pinned_inputs = list(),
    requested_at = as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  )
  invisible(store$memory$agent_runs[[run_id]])
}

orientation_destination_test_config <- function(
  model = "openai/gpt-test",
  enabled = TRUE,
  demo_mode = FALSE,
  base_url = "",
  policy_url = "https://provider.example/privacy"
) {
  list(
    agent_model = model,
    orientation_model = model,
    agent_base_url = base_url,
    agent_policy_url = policy_url,
    orientation_enabled = enabled,
    demo_mode = demo_mode
  )
}

# Show an Orientation's cards the way `orientation_status()` does.
with_test_picks <- function(orientation, candidates, state = "open") {
  ids <- vapply(candidates, \(item) item$document$document_id, character(1))
  shown <- Filter(\(card) card$document_id %in% ids, orientation$cards)
  orientation$picks <- lapply(shown, function(card) {
    candidate <- candidates[[match(card$document_id, ids)]]
    c(
      card,
      list(
        state = state,
        current = TRUE,
        entry = candidate$entry,
        document = candidate$document
      )
    )
  })
  orientation
}

confirm_test_orientation_destination <- function(store, config) {
  confirm_orientation_destination(store, config$actor_id, config)
}

forget_test_orientation <- function(store, reader_id) {
  store$memory$orientations[[reader_id]] <- NULL
  store$memory$agent_runs <- Filter(
    \(run) !identical(run$kind, "orientation"),
    store$memory$agent_runs
  )
}

# Keep the sample Orientation, but let every unread story count as new.
outdate_test_orientation <- function(store, reader_id) {
  orientation <- store$memory$orientations[[reader_id]]
  forget_test_orientation(store, reader_id)
  orientation$boundary$candidates <- list()
  store$memory$orientations[[reader_id]] <- orientation
}

orientation_test_destination_check <- function(
  store,
  reader_id,
  model = "openai/gpt-test",
  base_url = ""
) {
  config <- orientation_destination_test_config(
    model = model,
    base_url = base_url
  )
  state <- orientation_destination_state(store, reader_id, config)
  if (!isTRUE(state$enabled)) {
    confirm_orientation_destination(store, reader_id, config)
  }
  \() orientation_destination_state(store, reader_id, config)
}

expect_orientation_policy_consent_contract <- function(store, reader_id) {
  config <- orientation_destination_test_config(
    policy_url = "https://provider.example/privacy"
  )
  confirm_orientation_destination(store, reader_id, config)
  revised_config <- orientation_destination_test_config(
    policy_url = "https://provider.example/revised-privacy"
  )

  revised <- orientation_destination_state(store, reader_id, revised_config)

  testthat::expect_identical(revised$enabled, FALSE)
  testthat::expect_identical(revised$confirmed, FALSE)
  testthat::expect_identical(revised$needs_confirmation, TRUE)
  testthat::expect_error(
    set_orientation_enabled(
      store,
      reader_id,
      enabled = TRUE,
      config = revised_config
    ),
    class = "rill_orientation_confirmation_required"
  )

  reconfirmed <- confirm_orientation_destination(
    store,
    reader_id,
    revised_config
  )
  record <- data_destination_record(store, reader_id, "orientation")
  testthat::expect_identical(reconfirmed$enabled, TRUE)
  testthat::expect_identical(
    record$policy_url,
    "https://provider.example/revised-privacy"
  )

  record$policy_url <- "https://reader:secret@provider.example/privacy"
  testthat::expect_error(
    store_save_data_destination(store, record),
    class = "rill_agent_url_invalid"
  )
}

orientation_test_tool_state <- function(
  agent,
  output = NULL,
  source_calls = if (is.null(output)) 0L else 1L
) {
  state <- rill_orientation_tool_state()
  state$source_calls <- as.integer(source_calls)
  if (!is.null(output)) {
    state$submission_attempts <- 1L
    state$submission_calls <- 1L
    state$output <- output
  }
  attr(agent, "rill_orientation_tool_state") <- state
  state
}

orientation_test_submit <- function(state, output) {
  state$submission_attempts <- 1L
  state$submission_calls <- 1L
  state$output <- output
  invisible(output)
}

orientation_test_agent_result <- function(
  stop_reason = "complete",
  requests = 1L,
  tool_calls = 2L,
  run_id = "deputy-orientation-test"
) {
  agent_test_result(
    stop_reason,
    usage = deputy::AgentUsage(
      requests = requests,
      tool_calls = tool_calls
    ),
    run_id = run_id
  )
}

# An Orientation agent that submits `output` as soon as it runs, unless
# `run_async` says otherwise.
orientation_test_agent <- function(
  output = NULL,
  run_async = \(...) promises::promise_resolve(orientation_test_agent_result()),
  source_calls = if (is.null(output)) 0L else 1L
) {
  agent <- new.env(parent = emptyenv())
  agent$get_model <- \() "gpt-test"
  agent$get_provider <- \() stop("No provider object in this test.")
  agent$run_async <- run_async
  agent$interrupts <- character()
  agent$interrupt <- function(reason) {
    agent$interrupts <- c(agent$interrupts, reason)
    TRUE
  }
  orientation_test_tool_state(agent, output, source_calls)
  agent
}

# An agent that works until the test calls `submit()`, `end()`, or `fail()`.
orientation_test_working_agent <- function() {
  end <- NULL
  agent <- orientation_test_agent(run_async = function(...) {
    promises::promise(function(resolve, reject) end <<- resolve)
  })
  agent$submit <- function(output) {
    state <- rill_orientation_agent_tool_state(agent)
    state$source_calls <- 1L
    orientation_test_submit(state, output)
  }
  agent$end <- function(...) end(orientation_test_agent_result(...))
  agent$fail <- function(error) end(promises::promise_reject(error))
  agent
}

# A model's reply: a call to one tool, or the end of its turn.
orientation_test_reply <- function(
  name = NULL,
  arguments = list(),
  id = "call"
) {
  message <- list(role = "assistant", content = "Done.")
  if (!is.null(name)) {
    message$content <- NULL
    message$tool_calls <- list(list(
      id = id,
      type = "function",
      `function` = list(
        name = name,
        arguments = as.character(jsonlite::toJSON(
          arguments,
          auto_unbox = TRUE
        ))
      )
    ))
  }
  httr2::response_json(
    body = list(
      choices = list(list(index = 0L, message = message)),
      usage = list(prompt_tokens = 10L, completion_tokens = 10L)
    )
  )
}

orientation_test_output <- function(document) {
  list(
    status = "One story deserves attention.",
    question = "What changed?",
    cards = list(list(
      document_id = document$document_id,
      interpretation = "This is worth reading first.",
      why_now = "It is unread.",
      evidence = "This story comes with Rill's demo"
    ))
  )
}

# Start a check of the test Reader's unread stories with a fake `agent`.
maintain_test_orientation <- function(
  store,
  agent,
  reader_id = "reader-1",
  worker_id = "orientation-worker-1",
  candidate_limit = 3L,
  destination_check = orientation_test_destination_check(store, reader_id),
  agent_factory = \(...) agent,
  ...
) {
  maintain_orientation_async(
    store = store,
    reader_id = reader_id,
    worker_id = worker_id,
    model = "openai/gpt-test",
    candidate_limit = candidate_limit,
    destination_check = destination_check,
    agent_factory = agent_factory,
    ...
  )
}

await_orientation <- function(control) {
  ended <- NULL
  promises::then(control$promise, \(value) ended <<- value)
  wait_until(\() !is.null(ended))
  ended
}

local_orientation_backend_store <- function(
  backend,
  reader_id,
  env = parent.frame()
) {
  backend <- match.arg(backend, c("memory", "postgres"))
  if (identical(backend, "memory")) {
    store <- rill_store(list(demo_mode = TRUE, actor_id = reader_id))
    store$memory$agent_runs <- list()
    store$memory$orientations <- list()
    return(store)
  }

  database_url <- Sys.getenv("RILL_TEST_DATABASE_URL", unset = "")
  testthat::skip_if(
    !nzchar(database_url),
    "RILL_TEST_DATABASE_URL is not configured"
  )
  connection_args <- postgres_connection_args(database_url)
  admin <- do.call(
    DBI::dbConnect,
    c(list(drv = RPostgres::Postgres()), connection_args)
  )
  schema_name <- paste0(
    "rill_orientation_contract_",
    substr(rill_id(Sys.getpid(), Sys.time(), stats::runif(1)), 1L, 16L)
  )
  schema_identifier <- DBI::dbQuoteIdentifier(admin, schema_name)
  DBI::dbExecute(admin, paste("CREATE SCHEMA", schema_identifier))
  withr::defer(
    {
      DBI::dbExecute(
        admin,
        paste("DROP SCHEMA", schema_identifier, "CASCADE")
      )
      DBI::dbDisconnect(admin)
    },
    envir = env
  )

  connection_args$options <- paste0("-csearch_path=", schema_name)
  database_pool <- do.call(
    pool::dbPool,
    c(
      list(drv = RPostgres::Postgres()),
      connection_args,
      list(minSize = 1, maxSize = 2, idleTimeout = 60)
    )
  )
  store <- structure(
    list(
      mode = "postgres",
      pool = database_pool,
      private_reader_id = reader_id,
      live_runs = new.env(parent = emptyenv()),
      orientation_readers = new.env(parent = emptyenv())
    ),
    class = "rill_store"
  )
  withr::defer(rill_store_close(store), envir = env)
  store_apply_schema(store)

  sample <- sample_rill_data()
  for (index in seq_len(nrow(sample$feeds))) {
    feed <- as.list(sample$feeds[index, , drop = FALSE])
    store_upsert_feed(store, feed)
    store_subscribe_feed(store, reader_id, feed$feed_id, folder = feed$folder)
  }
  store_upsert_entries(store, sample$entries)
  for (document in sample$documents) {
    store_save_document(store, document)
  }
  store
}

seed_orientation_backend <- function(store, reader_id, candidate_limit = 12L) {
  candidates <- orientation_candidates(
    store,
    reader_id,
    limit = candidate_limit
  )
  boundary <- orientation_boundary(candidates)
  worker_id <- paste0("seed-worker-", store$mode)
  run <- store_start_agent_run(
    store,
    reader_id = reader_id,
    kind = "orientation",
    request_key = paste0("seed-orientation:", boundary$hash),
    pinned_inputs = list(
      boundary_hash = boundary$hash,
      candidate_limit = as.integer(candidate_limit)
    ),
    worker_id = worker_id
  )
  run <- store_claim_agent_run(
    store,
    reader_id = reader_id,
    run_id = run$run_id,
    worker_id = worker_id,
    lease_expires_at = Sys.time() + 120
  )
  cards <- Map(
    function(candidate, role, frame, notes) {
      list(
        role = role,
        frame = frame,
        document_id = candidate$document$document_id,
        entry_id = candidate$entry$entry_id,
        interpretation = "This Document tests the shared store contract.",
        why_now = "It is part of the current bounded unread set.",
        evidence = "This story comes with Rill's demo",
        notes = notes
      )
    },
    candidates[1:2],
    c("anchor", "contrast"),
    c("unresolved_question", "counterpoint"),
    list(
      list(list(
        kind = "limit",
        passage = "Rill has three columns.",
        note = "A phone shows one at a time."
      )),
      list()
    )
  )
  orientation <- new_rill_orientation(
    reader_id = reader_id,
    boundary = boundary,
    question = "What must remain source-grounded?",
    introduction = "Read these two Documents as a short path.",
    cards = cards,
    agent_run_id = run$run_id
  )
  completed <- store_complete_orientation_run(
    store,
    orientation,
    worker_id = worker_id,
    finished_at = orientation$evaluated_at
  )
  completed$orientation
}

orientation_backend_run_count <- function(store, reader_id) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      "SELECT count(*)::integer AS count FROM agent_runs WHERE reader_id = $1",
      params = list(reader_id)
    )
    return(rows$count[[1L]])
  }
  sum(vapply(
    store$memory$agent_runs,
    \(run) identical(run$reader_id, reader_id),
    logical(1)
  ))
}

orientation_backend_open_events <- function(store, reader_id) {
  if (identical(store$mode, "postgres")) {
    return(DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT entry_id, event_type, surface, position, payload::text AS payload",
        "FROM events WHERE reader_id = $1 AND event_type = 'entry_opened'",
        "ORDER BY happened_at, event_id"
      ),
      params = list(reader_id)
    ))
  }
  store$memory$events[
    store$memory$events$reader_id == reader_id &
      store$memory$events$event_type == "entry_opened",
    c("entry_id", "event_type", "surface", "position", "payload"),
    drop = FALSE
  ]
}

orientation_backend_entry_state <- function(store, reader_id, entry_id) {
  if (identical(store$mode, "postgres")) {
    return(DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT reader_id, entry_id, read_at, read_reason, last_opened_at",
        "FROM entry_state WHERE reader_id = $1 AND entry_id = $2"
      ),
      params = list(reader_id, entry_id)
    ))
  }
  store$memory$state[
    store$memory$state$reader_id == reader_id &
      store$memory$state$entry_id == entry_id,
    c("reader_id", "entry_id", "read_at", "read_reason", "last_opened_at"),
    drop = FALSE
  ]
}

expect_orientation_selection_rollback <- function(store, reader_id) {
  orientation <- seed_orientation_backend(store, reader_id)
  card <- orientation$cards[[1L]]
  before_state <- orientation_backend_entry_state(
    store,
    reader_id,
    card$entry_id
  )
  before_events <- orientation_backend_open_events(store, reader_id)

  testthat::expect_error(
    store_select_orientation_card(
      store,
      reader_id = reader_id,
      orientation_id = orientation$orientation_id,
      revision_id = orientation$revision_id,
      card_id = card$card_id,
      entry_id = card$entry_id,
      document_id = card$document_id,
      basis_hash = card$basis_hash,
      rationale_hash = card$rationale_hash,
      event_id = paste0("failed-selection-", store$mode),
      session_id = "selection-session",
      selected_at = as.POSIXct("2026-09-02 13:00:00", tz = "UTC")
    ),
    class = "rill_test_event_failure"
  )

  testthat::expect_equal(
    orientation_backend_entry_state(store, reader_id, card$entry_id),
    before_state
  )
  testthat::expect_equal(
    orientation_backend_open_events(store, reader_id),
    before_events
  )
}

expect_orientation_selection_event_conflict <- function(store, reader_id) {
  orientation <- seed_orientation_backend(store, reader_id)
  card <- orientation$cards[[1L]]
  event_id <- paste0("occupied-selection-event-", store$mode)
  store_record_event(
    store,
    list(
      event_id = event_id,
      reader_id = reader_id,
      entry_id = card$entry_id,
      session_id = "other-session",
      event_type = "entry_saved",
      happened_at = as.POSIXct("2026-09-02 12:30:00", tz = "UTC"),
      surface = "story_list",
      position = 3L,
      payload = list(source = "unrelated")
    )
  )
  before_state <- orientation_backend_entry_state(
    store,
    reader_id,
    card$entry_id
  )

  testthat::expect_error(
    store_select_orientation_card(
      store,
      reader_id = reader_id,
      orientation_id = orientation$orientation_id,
      revision_id = orientation$revision_id,
      card_id = card$card_id,
      entry_id = card$entry_id,
      document_id = card$document_id,
      basis_hash = card$basis_hash,
      rationale_hash = card$rationale_hash,
      event_id = event_id,
      session_id = "selection-session",
      selected_at = as.POSIXct("2026-09-02 13:00:00", tz = "UTC")
    ),
    class = "rill_event_id_conflict"
  )

  testthat::expect_equal(
    orientation_backend_entry_state(store, reader_id, card$entry_id),
    before_state
  )
  if (identical(store$mode, "postgres")) {
    events <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT event_id, event_type FROM events",
        "WHERE reader_id = $1 ORDER BY event_id"
      ),
      params = list(reader_id)
    )
  } else {
    events <- store$memory$events[
      store$memory$events$reader_id == reader_id,
      c("event_id", "event_type"),
      drop = FALSE
    ]
  }
  testthat::expect_equal(nrow(events), 1L)
  testthat::expect_identical(events$event_id[[1L]], event_id)
  testthat::expect_identical(events$event_type[[1L]], "entry_saved")
}

expect_orientation_backend_contract <- function(store, reader_id) {
  seeded <- seed_orientation_backend(store, reader_id, candidate_limit = 2L)
  initial_run_count <- orientation_backend_run_count(store, reader_id)
  launched <- FALSE

  reused <- maintain_orientation_async(
    store = store,
    reader_id = reader_id,
    worker_id = paste0("reuse-worker-", store$mode),
    model = "openai/gpt-test",
    candidate_limit = 2L,
    agent_factory = function(...) {
      launched <<- TRUE
      stop("A current Orientation must not construct an Agent.")
    }
  )

  testthat::expect_identical(reused, list(status = "current"))
  testthat::expect_identical(launched, FALSE)
  testthat::expect_identical(
    orientation_backend_run_count(store, reader_id),
    initial_run_count
  )

  # The rest of the sample stories count as new arrivals.
  candidate_limit <- 12L
  invalidated <- seeded$cards[[1L]]
  retained <- seeded$cards[[2L]]
  store_mark_opened(store, reader_id, invalidated$entry_id)
  state <- orientation_status(store, reader_id, limit = candidate_limit)

  testthat::expect_identical(state$due, TRUE)
  testthat::expect_identical(
    state$invalid_document_ids,
    invalidated$document_id
  )
  testthat::expect_length(state$orientation$cards, 1L)
  testthat::expect_identical(
    state$orientation$cards[[1L]]$document_id,
    retained$document_id
  )
  testthat::expect_length(store_get_orientation(store, reader_id)$cards, 2L)

  control <- maintain_test_orientation(
    store,
    orientation_test_agent(run_async = function(...) {
      promises::promise_reject(simpleError("Provider unavailable."))
    }),
    reader_id = reader_id,
    worker_id = paste0("failure-worker-", store$mode),
    candidate_limit = candidate_limit
  )
  ended <- await_orientation(control)

  failed_run <- store_get_agent_run(
    store,
    reader_id,
    control$run$run_id
  )
  fallback <- orientation_status(store, reader_id, limit = candidate_limit)
  queue <- store_list_entries(store, reader_id, view = "unread", limit = 500L)

  testthat::expect_s3_class(ended$error, "simpleError")
  testthat::expect_identical(failed_run$status, "failed")
  testthat::expect_identical(
    failed_run$terminal_reason,
    "agent_error:simpleError"
  )
  testthat::expect_identical(
    store_get_orientation(store, reader_id)$revision_id,
    seeded$revision_id
  )
  testthat::expect_length(fallback$orientation$cards, 1L)
  testthat::expect_identical(
    fallback$orientation$cards[[1L]]$document_id,
    retained$document_id
  )
  testthat::expect_identical(invalidated$entry_id %in% queue$entry_id, FALSE)
  testthat::expect_gt(nrow(queue), 0L)

  visible_orientation <- fallback$orientation
  visible_card <- visible_orientation$cards[[1L]]
  config <- rill_config()
  config$actor_id <- reader_id
  config$demo_mode <- identical(store$mode, "memory")
  config$orientation_enabled <- FALSE
  config$refresh_on_start <- FALSE
  selection <- NULL
  shiny::testServer(rill_server(config, store), {
    session$setInputs(select_entry = NULL)
    session$flushReact()
    session$setInputs(
      select_entry = list(
        id = visible_card$entry_id,
        position = 1L,
        surface = "orientation",
        orientation_id = visible_orientation$orientation_id,
        revision_id = visible_orientation$revision_id,
        card_id = visible_card$card_id,
        document_id = visible_card$document_id,
        basis_hash = visible_card$basis_hash,
        rationale_hash = visible_card$rationale_hash,
        nonce = 1
      )
    )
    session$flushReact()
    selection <<- list(
      entry_id = selected_id(),
      document_id = selected_document_id(),
      document = selected_document(),
      provenance = selected_orientation_provenance()
    )
  })

  testthat::expect_identical(selection$entry_id, visible_card$entry_id)
  testthat::expect_identical(selection$document_id, visible_card$document_id)
  testthat::expect_identical(
    selection$document$document_id,
    visible_card$document_id
  )
  opened_state <- orientation_backend_entry_state(
    store,
    reader_id,
    visible_card$entry_id
  )
  testthat::expect_identical(nrow(opened_state), 1L)
  testthat::expect_identical(opened_state$read_reason[[1L]], "opened")
  testthat::expect_identical(is.na(opened_state$read_at[[1L]]), FALSE)
  testthat::expect_equal(
    opened_state$last_opened_at[[1L]],
    opened_state$read_at[[1L]]
  )
  testthat::expect_identical(
    selection$provenance,
    list(
      orientation_id = visible_orientation$orientation_id,
      revision_id = visible_orientation$revision_id,
      card_id = visible_card$card_id,
      entry_id = visible_card$entry_id,
      document_id = visible_card$document_id,
      basis_hash = visible_card$basis_hash,
      rationale_hash = visible_card$rationale_hash,
      agent_run_id = visible_orientation$agent_run_id,
      role = visible_card$role,
      frame = visible_card$frame,
      interpretation = visible_card$interpretation,
      why_now = visible_card$why_now,
      evidence = visible_card$evidence,
      notes = visible_card$notes,
      boundary_hash = visible_orientation$boundary$hash,
      evaluated_at = format(
        visible_orientation$evaluated_at,
        tz = "UTC",
        usetz = TRUE
      ),
      policy_version = visible_orientation$policy_version
    )
  )

  events <- orientation_backend_open_events(store, reader_id)
  testthat::expect_identical(nrow(events), 1L)
  testthat::expect_identical(events$entry_id[[1L]], visible_card$entry_id)
  testthat::expect_identical(events$surface[[1L]], "orientation")
  testthat::expect_identical(events$position[[1L]], 2L)
  payload <- jsonlite::fromJSON(events$payload[[1L]], simplifyVector = FALSE)
  testthat::expect_identical(
    payload$orientation_id,
    visible_orientation$orientation_id
  )
  testthat::expect_identical(
    payload$revision_id,
    visible_orientation$revision_id
  )
  testthat::expect_identical(payload$card_id, visible_card$card_id)
  testthat::expect_identical(payload$entry_id, visible_card$entry_id)
  testthat::expect_identical(payload$document_id, visible_card$document_id)
  testthat::expect_identical(payload$basis_hash, visible_card$basis_hash)
  testthat::expect_identical(
    payload$rationale_hash,
    visible_card$rationale_hash
  )
  testthat::expect_identical(
    payload$agent_run_id,
    visible_orientation$agent_run_id
  )
  testthat::expect_identical(payload$role, visible_card$role)
  testthat::expect_identical(payload$frame, visible_card$frame)
  testthat::expect_identical(
    payload$interpretation,
    visible_card$interpretation
  )
  testthat::expect_identical(payload$why_now, visible_card$why_now)
  testthat::expect_identical(payload$evidence, visible_card$evidence)
  testthat::expect_identical(payload$notes, visible_card$notes)
  testthat::expect_identical(
    payload$boundary_hash,
    visible_orientation$boundary$hash
  )
  testthat::expect_identical(
    payload$evaluated_at,
    format(visible_orientation$evaluated_at, tz = "UTC", usetz = TRUE)
  )
  testthat::expect_identical(
    payload$policy_version,
    visible_orientation$policy_version
  )
}

expect_orientation_unread_total_contract <- function(store, reader_id) {
  entries <- sample_rill_data()$entries[rep(1L, 501L), ]
  entries$entry_id <- paste0("count-entry-", seq_len(nrow(entries)))
  entries$external_id <- entries$entry_id
  entries$url <- paste0("https://example.com/", entries$entry_id)
  # Older than the sample stories, but still in Unread.
  entries$published_at <- format(
    Sys.time() - 20 * 86400,
    "%F %T UTC",
    tz = "UTC"
  )
  store_upsert_entries(store, entries)
  testthat::expect_equal(
    nrow(store_list_entries(store, reader_id, limit = 500L)),
    500L
  )
  testthat::expect_identical(
    orientation_unread_total(orientation_candidates(store, reader_id)),
    507L
  )
  before <- orientation_status(store, reader_id)
  token <- store_orientation_poll_token(store, reader_id)
  store_mark_opened(store, reader_id, entries$entry_id[[1L]])
  after <- orientation_status(store, reader_id)
  updated_token <- store_orientation_poll_token(store, reader_id)
  testthat::expect_identical(after$boundary, before$boundary)
  testthat::expect_identical(identical(updated_token, token), FALSE)
  store_ensure_reader(store, "other-reader")
  store_subscribe_feed(store, "other-reader", entries$feed_id[[1L]])
  store_mark_opened(store, "other-reader", entries$entry_id[[2L]])
  testthat::expect_identical(
    store_orientation_poll_token(store, reader_id),
    updated_token
  )
  testthat::expect_identical(
    orientation_unread_total(orientation_candidates(store, reader_id)),
    506L
  )
}

# A newly prepared story for session-free Orientation checks.
orientation_arrival <- function(store, key, published_at = utc_now()) {
  sample <- sample_rill_data()
  entry <- sample$entries[1L, ]
  entry$entry_id <- entry$external_id <- key
  entry$url <- entry$canonical_url <- paste0("https://example.com/", key)
  entry$published_at <- published_at
  store_upsert_entries(store, entry)
  document <- new_rill_document(
    entry_id = key,
    source_url = entry$url,
    markdown = sample$documents[[1L]]$markdown,
    acquisition_method = "sample",
    producer = "orientation-fixture"
  )
  store_save_document(store, document)
  document
}

expect_orientation_finished_picks_contract <- function(store, reader_id) {
  orientation <- seed_orientation_backend(store, reader_id)
  read <- orientation$cards[[1L]]
  dismissed <- orientation$cards[[2L]]
  states <- function() {
    vapply(
      orientation_status(store, reader_id)$orientation$picks,
      `[[`,
      character(1),
      "state"
    )
  }
  event <- function(id, type) {
    list(
      event_id = id,
      actor_id = reader_id,
      session_id = "picks-session",
      event_type = type,
      surface = "orientation"
    )
  }
  dismiss <- function(id = "dismissed") {
    store_dismiss_orientation_card(
      store,
      reader_id,
      dismissed$card_id,
      orientation$revision_id,
      dismissed$rationale_hash,
      event = event(id, "orientation_card_dismissed")
    )
  }

  testthat::expect_identical(states(), c("open", "open"))
  store_mark_opened(store, reader_id, read$entry_id)
  token <- store_orientation_poll_token(store, reader_id)
  dismiss()
  state <- orientation_status(store, reader_id)
  testthat::expect_identical(states(), c("read", "dismissed"))
  testthat::expect_identical(state$orientation$question, orientation$question)
  testthat::expect_identical(
    state$orientation$status,
    "You're through these picks."
  )
  # The Reader finished every pick, so Rill waits for more to read.
  testthat::expect_identical(state$due, FALSE)
  testthat::expect_identical(
    identical(store_orientation_poll_token(store, reader_id), token),
    FALSE
  )

  store_restore_orientation_card(
    store,
    reader_id,
    dismissed$card_id,
    orientation$revision_id,
    event = event("restored", "orientation_card_restored")
  )
  testthat::expect_identical(states(), c("read", "open"))
  testthat::expect_null(store_restore_orientation_card(
    store,
    reader_id,
    dismissed$card_id,
    orientation$revision_id
  ))
  testthat::expect_error(
    store_restore_orientation_card(
      store,
      reader_id,
      dismissed$card_id,
      "an-earlier-revision"
    ),
    class = "rill_orientation_invalid"
  )
}

# What a Reader can rate on the card at `index`: the pick, and its first note.
orientation_test_rating <- function(store, reader_id, index) {
  orientation <- store_get_orientation(store, reader_id)
  card <- orientation$cards[[index]]
  candidate <- Find(
    \(item) identical(item$document$document_id, card$document_id),
    orientation_candidates(store, reader_id)
  )
  source <- function(passage = NULL) {
    orientation_rating_source(
      reader_id,
      c(card, list(agent_run_id = orientation$agent_run_id)),
      candidate$document,
      candidate$entry,
      passage
    )
  }
  passage <- if (length(card$notes)) card$notes[[1L]]$passage
  list(
    pick = source(),
    note = if (!is.null(passage)) source(passage),
    passage = passage,
    title = candidate$document$title
  )
}

# An Orientation the Reader could judge, with this many made-up picks.
orientation_test_verdict_target <- function(
  store,
  reader_id,
  picks = 3L,
  revision = "revision-1"
) {
  titles <- c("A ferry route", "A launch", "Lock gates")
  feedback_target(
    store,
    reader_id,
    "orientation",
    list(
      reader_id = reader_id,
      revision_id = revision,
      agent_run_id = "missing",
      question = if (picks) "What gets rebuilt?",
      status = "Current",
      cards = lapply(seq_len(picks), function(index) {
        list(
          document_id = paste0("document-", index),
          interpretation = "It moves slowly.",
          why_now = "It opened today.",
          evidence = "The gates were rebuilt.",
          source = list(title = titles[[index]], site = "Example")
        )
      })
    )
  )
}

# A server that keeps what the Reader says, and how the browser tells it.
verdicts_test_app <- function(store, reader_id) {
  function(input, output, session) {
    verdicts <- orientation_verdicts_server(
      session,
      store,
      reader_id,
      \() list(demo_mode = TRUE)
    )
  }
}

answer_verdict <- function(session) {
  answers <- list()
  session$sendCustomMessage <- function(type, message) {
    testthat::expect_identical(type, "rill-verdict-saved")
    answers[[length(answers) + 1L]] <<- message
  }
  function(about, ...) {
    request <- paste0("request-", length(answers) + 1L)
    session$setInputs(
      orientation_verdict = list(request = request, about = about, ...)
    )
    answer <- utils::tail(answers, 1L)[[1L]]
    testthat::expect_identical(answer$request, request)
    answer
  }
}

# An Orientation as the page has it, with `picks` from the store's stories.
verdict_test_orientation <- function(store, reader_id, revision, picks = 2L) {
  candidates <- orientation_candidates(store, reader_id, limit = picks)
  with_test_picks(
    list(
      reader_id = reader_id,
      orientation_id = "orientation",
      revision_id = revision,
      agent_run_id = "missing",
      question = "What gets rebuilt?",
      status = "Current",
      cards = lapply(candidates, function(candidate) {
        document_id <- candidate$document$document_id
        list(
          card_id = paste0("card-", document_id),
          document_id = document_id,
          entry_id = candidate$entry$entry_id,
          interpretation = "It moves slowly.",
          why_now = "It opened today.",
          evidence = "The gates were rebuilt."
        )
      })
    ),
    candidates
  )
}

# Open a pick the way the page does.
open_orientation_pick <- function(
  store,
  reader_id,
  orientation,
  index,
  selected_at = Sys.time()
) {
  card <- orientation$cards[[index]]
  store_select_orientation_card(
    store,
    reader_id = reader_id,
    orientation_id = orientation$orientation_id,
    revision_id = orientation$revision_id,
    card_id = card$card_id,
    entry_id = card$entry_id,
    document_id = card$document_id,
    basis_hash = card$basis_hash,
    rationale_hash = card$rationale_hash,
    event_id = rill_id("opened", card$card_id, selected_at, stats::runif(1)),
    session_id = "session-1",
    selected_at = selected_at
  )
}

expect_orientation_hold_contract <- function(store, reader_id) {
  # The rest of the sample stories count as new arrivals.
  seeded <- seed_orientation_backend(store, reader_id, candidate_limit = 2L)
  cards <- seeded$cards
  due <- function(hours = 0) {
    orientation_status(store, reader_id, now = Sys.time() + hours * 3600)$due
  }
  dismiss <- function(index, action = store_dismiss_orientation_card, ...) {
    action(
      store,
      reader_id,
      cards[[index]]$card_id,
      seeded$revision_id,
      ...
    )
  }
  testthat::expect_identical(due(), TRUE)

  # Read from the queue, it's a story like any other.
  store_mark_opened(store, reader_id, cards[[1L]]$entry_id)
  testthat::expect_identical(due(), TRUE)
  store_mark_unread(store, reader_id, cards[[1L]]$entry_id)

  dismiss(1L, rationale_hash = cards[[1L]]$rationale_hash)
  testthat::expect_identical(due(), FALSE)
  dismiss(1L, store_restore_orientation_card)
  testthat::expect_identical(due(), TRUE)

  open_orientation_pick(store, reader_id, seeded, 1L)
  testthat::expect_identical(due(), FALSE)
  testthat::expect_identical(due(17), FALSE)
  testthat::expect_identical(due(19), TRUE)
  open_orientation_pick(store, reader_id, seeded, 2L)
  testthat::expect_identical(due(0.5), FALSE)
  testthat::expect_identical(due(2), TRUE)
}

expect_orientation_waiting_contract <- function(store, reader_id) {
  seeded <- seed_orientation_backend(store, reader_id, candidate_limit = 2L)
  orientation <- \() store_get_orientation(store, reader_id)
  candidates <- orientation_candidates(store, reader_id)
  # Look again, and open a pick before (`FALSE`) or while Rill looks, or not at
  # all (`NA`).
  look_again <- function(document, reading, asked = TRUE) {
    agent <- orientation_test_working_agent()
    open <- \() open_orientation_pick(store, reader_id, orientation(), 1L)
    if (isFALSE(reading)) {
      open()
      Sys.sleep(0.01)
    }
    control <- maintain_test_orientation(
      store,
      agent,
      reader_id = reader_id,
      candidate_limit = 12L,
      retry_id = paste(document$document_id, reading, asked),
      requested = TRUE,
      asked = asked
    )
    if (isTRUE(reading)) {
      open()
    }
    agent$submit(orientation_test_output(document))
    agent$end()
    await_orientation(control)$orientation
  }

  # The Reader picked this Orientation up while Rill was looking.
  published <- look_again(candidates[[3L]]$document, reading = TRUE)
  status <- orientation_status(store, reader_id)
  testthat::expect_identical(orientation()$revision_id, seeded$revision_id)
  testthat::expect_identical(
    orientation()$waiting$revision_id,
    published$revision_id
  )
  testthat::expect_identical(
    vapply(status$waiting, `[[`, character(1), "document_id"),
    candidates[[3L]]$document$document_id
  )
  testthat::expect_equal(
    as.numeric(orientation()$waiting$evaluated_at),
    as.numeric(published$evaluated_at),
    tolerance = 1e-9
  )

  # What they turned down meanwhile stays turned down.
  second <- seeded$cards[[2L]]
  store_dismiss_orientation_card(
    store,
    reader_id,
    second$card_id,
    seeded$revision_id,
    second$rationale_hash
  )
  testthat::expect_null(
    store_show_waiting_orientation(store, reader_id, "another")
  )
  store_show_waiting_orientation(store, reader_id, published$revision_id)
  testthat::expect_identical(orientation()$revision_id, published$revision_id)
  testthat::expect_null(orientation()$waiting)
  testthat::expect_identical(
    vapply(orientation()$dismissals, `[[`, character(1), "basis_hash"),
    second$basis_hash
  )
  testthat::expect_identical(
    store_get_agent_run(store, reader_id, published$agent_run_id)$status,
    "completed"
  )

  # Whoever is on the page keeps its picks, unless they asked for others.
  orientation_set_in_use(store, reader_id, "another-session", TRUE)
  kept <- orientation()$revision_id
  published <- look_again(candidates[[4L]]$document, NA, asked = FALSE)
  testthat::expect_identical(orientation()$revision_id, kept)
  testthat::expect_identical(
    orientation()$waiting$revision_id,
    published$revision_id
  )
  published <- look_again(candidates[[3L]]$document, NA)
  testthat::expect_identical(orientation()$revision_id, published$revision_id)
  orientation_set_in_use(store, reader_id, "another-session", FALSE)

  # Whoever reads a pick and then asks for more gets more.
  published <- look_again(candidates[[4L]]$document, reading = FALSE)
  testthat::expect_identical(orientation()$revision_id, published$revision_id)
  testthat::expect_null(orientation()$waiting)

  # A story they turned down and then took back is still one of the new picks.
  kept <- orientation()
  turned_down <- kept$cards[[1L]]
  agent <- orientation_test_working_agent()
  control <- maintain_test_orientation(
    store,
    agent,
    reader_id = reader_id,
    candidate_limit = 12L,
    retry_id = "taken-back",
    requested = TRUE
  )
  store_dismiss_orientation_card(
    store,
    reader_id,
    turned_down$card_id,
    kept$revision_id,
    turned_down$rationale_hash
  )
  agent$submit(orientation_test_output(candidates[[4L]]$document))
  agent$end()
  await_orientation(control)
  waiting <- \() length(orientation_status(store, reader_id)$waiting)
  testthat::expect_identical(waiting(), 0L)
  store_restore_orientation_card(
    store,
    reader_id,
    turned_down$card_id,
    kept$revision_id
  )
  testthat::expect_identical(waiting(), 1L)
  store_show_waiting_orientation(
    store,
    reader_id,
    orientation()$waiting$revision_id
  )
  testthat::expect_length(orientation()$dismissals, 1L)

  # New picks that were all read from the queue leave nothing to show.
  published <- look_again(candidates[[5L]]$document, reading = TRUE)
  kept <- orientation()$revision_id
  store_mark_opened(store, reader_id, candidates[[5L]]$document$entry_id)
  testthat::expect_length(orientation_status(store, reader_id)$waiting, 0L)
  store_show_waiting_orientation(store, reader_id, published$revision_id)
  testthat::expect_identical(orientation()$revision_id, kept)
  testthat::expect_null(orientation()$waiting)
}
