# Agent Run identity, replay, and ownership.

agent_run_pending_lease_seconds <- function() {
  30
}

store_with_agent_run_reader_lock <- function(store, reader_id, code) {
  if (
    identical(store$mode, "postgres") &&
      inherits(store$pool, "Pool")
  ) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      DBI::dbGetQuery(
        connection,
        paste(
          "SELECT pg_advisory_xact_lock(",
          "hashtextextended($1::text, 20260902))"
        ),
        params = list(reader_id)
      )
      transaction_store <- structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      )
      code(transaction_store)
    }))
  }
  code(store)
}

store_start_agent_run <- function(
  store,
  reader_id,
  kind,
  request_key,
  pinned_inputs,
  requested_at = Sys.time(),
  retry_of_run_id = NULL,
  worker_id = NULL,
  lease_at = requested_at
) {
  if (
    identical(store$mode, "postgres") &&
      inherits(store$pool, "Pool")
  ) {
    return(store_with_agent_run_reader_lock(
      store,
      reader_id,
      function(transaction_store) {
        store_start_agent_run(
          transaction_store,
          reader_id = reader_id,
          kind = kind,
          request_key = request_key,
          pinned_inputs = pinned_inputs,
          requested_at = requested_at,
          retry_of_run_id = retry_of_run_id,
          worker_id = worker_id,
          lease_at = lease_at
        )
      }
    ))
  }
  store_interrupt_expired_agent_runs(store, recovered_at = lease_at)
  run_id <- rill_id("agent-run", reader_id, request_key)
  existing <- store_get_agent_run(store, reader_id, run_id)
  if (!is.null(existing)) {
    validate_agent_run_replay(existing, kind, pinned_inputs, retry_of_run_id)
    return(existing)
  }
  if (identical(kind, "question")) {
    if (!is.null(pinned_inputs$conversation_parent)) {
      parent <- store_get_agent_run(
        store,
        reader_id,
        pinned_inputs$conversation_parent,
        history = TRUE
      )
      if (
        is.null(parent) ||
          !identical(conversation_id(parent), pinned_inputs$conversation_id) ||
          !identical(
            parent$pinned_inputs$document_id,
            pinned_inputs$document_id
          )
      ) {
        abort_question_history_changed()
      }
    }
    check_question_request(
      store,
      reader_id,
      run_id,
      c(retry_of_run_id, unlist(pinned_inputs$history_run_ids))
    )
  }
  lease_expires_at <- as.POSIXct(lease_at, tz = "UTC") +
    agent_run_pending_lease_seconds()

  if (identical(store$mode, "postgres")) {
    tryCatch(
      DBI::dbExecute(
        store$pool,
        paste(
          "INSERT INTO agent_runs (",
          paste(
            "run_id, reader_id, kind, request_key, retry_of_run_id,",
            "status, pinned_inputs, requested_at, updated_at, worker_id,",
            "lease_expires_at"
          ),
          paste(
            ") SELECT $1, $2, $3, $4, $5, 'pending', $6::jsonb,",
            "$7, $7, $8, $9"
          ),
          paste(
            "WHERE NOT EXISTS (SELECT 1 FROM agent_runs",
            "WHERE reader_id = $2 AND kind = $3",
            "AND status IN ('pending', 'running', 'cancelling'))"
          ),
          "ON CONFLICT (reader_id, request_key) DO NOTHING"
        ),
        params = list(
          run_id,
          reader_id,
          kind,
          request_key,
          retry_of_run_id %||% NA_character_,
          agent_run_json(pinned_inputs),
          requested_at,
          worker_id %||% NA_character_,
          lease_expires_at
        )
      ),
      error = function(error) {
        if (
          grepl(
            "agent_runs_one_active_idx",
            conditionMessage(error),
            fixed = TRUE
          )
        ) {
          abort_agent_run_conflict(kind, error)
        }
        stop(error)
      }
    )
    run <- store_get_agent_run(store, reader_id, run_id)
    if (is.null(run)) {
      abort_agent_run_conflict(kind)
    }
    validate_agent_run_replay(run, kind, pinned_inputs, retry_of_run_id)
    return(run)
  }

  if (!is.null(store_get_active_agent_run(store, reader_id, kind))) {
    abort_agent_run_conflict(kind)
  }

  run <- list(
    run_id = run_id,
    reader_id = reader_id,
    kind = kind,
    request_key = request_key,
    retry_of_run_id = retry_of_run_id,
    status = "pending",
    pinned_inputs = pinned_inputs,
    requested_at = requested_at,
    worker_id = worker_id,
    lease_expires_at = lease_expires_at
  )
  store$memory$agent_runs[[run_id]] <- run
  run
}

abort_agent_run_conflict <- function(kind, parent = NULL) {
  cli::cli_abort(
    if (identical(kind, "question")) {
      "Rill is still answering your last question."
    } else {
      "Rill is already updating Orientation."
    },
    class = "rill_agent_run_conflict",
    parent = parent
  )
}

validate_agent_run_replay <- function(
  run,
  kind,
  pinned_inputs,
  retry_of_run_id
) {
  # Compare both as they read back from the database.
  saved <- function(inputs) {
    inputs <- agent_run_inputs(agent_run_json(inputs), kind)
    as.character(canonical_json(inputs))
  }
  if (
    !identical(run$kind, kind) ||
      !identical(saved(run$pinned_inputs), saved(pinned_inputs)) ||
      !identical(run$retry_of_run_id %||% NULL, retry_of_run_id %||% NULL)
  ) {
    cli::cli_abort(
      "The Agent Run request key was reused with different pinned inputs.",
      class = "rill_agent_run_replay_conflict"
    )
  }
  invisible(run)
}

store_get_active_agent_run <- function(store, reader_id, kind) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT * FROM agent_runs WHERE reader_id = $1 AND kind = $2",
        "AND status IN ('pending', 'running', 'cancelling')",
        "ORDER BY requested_at LIMIT 1"
      ),
      params = list(reader_id, kind)
    )
    return(agent_run_from_rows(rows))
  }
  active <- Filter(
    function(run) {
      identical(run$reader_id, reader_id) &&
        identical(run$kind, kind) &&
        run$status %in% c("pending", "running", "cancelling")
    },
    store$memory$agent_runs
  )
  if (!length(active)) NULL else active[[1L]]
}

store_get_latest_agent_run <- function(
  store,
  reader_id,
  kind,
  status = NULL,
  history = FALSE
) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT * FROM",
        if (history) "reader_question_history" else "agent_run_outputs",
        "WHERE reader_id = $1 AND kind = $2",
        "AND ($3::text IS NULL OR status = $3)",
        "ORDER BY requested_at DESC LIMIT 1"
      ),
      params = list(reader_id, kind, status %||% NA_character_)
    )
    return(agent_run_from_rows(rows))
  }

  runs <- Filter(
    \(run) {
      identical(run$reader_id, reader_id) &&
        identical(run$kind, kind) &&
        (is.null(status) || identical(run$status, status))
    },
    memory_run_outputs(store, history)
  )
  if (!length(runs)) {
    return(NULL)
  }
  requested_at <- vapply(
    runs,
    \(run) as.numeric(as.POSIXct(run$requested_at, tz = "UTC")),
    numeric(1)
  )
  runs[[which.max(requested_at)]]
}

# The Reader's newest questions about one Document, oldest first.
store_list_question_agent_runs <- function(
  store,
  reader_id,
  document_id,
  limit = 10L,
  history = FALSE,
  conversation = NULL
) {
  if (identical(store$mode, "postgres")) {
    params <- list(reader_id, document_id, limit)
    if (!is.null(conversation)) {
      params[[4L]] <- conversation
    }
    runs <- agent_runs_from_rows(DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT * FROM",
        if (history) "reader_question_history" else "agent_run_outputs",
        "WHERE reader_id = $1 AND kind = 'question'",
        "AND pinned_inputs->>'document_id' = $2",
        if (!is.null(conversation)) {
          "AND COALESCE(pinned_inputs->>'conversation_id', pinned_inputs->>'document_id') = $4"
        },
        "ORDER BY requested_at DESC, run_id LIMIT $3"
      ),
      params = params
    ))
    return(rev(runs))
  }
  runs <- unname(Filter(
    \(run) {
      identical(run$reader_id, reader_id) &&
        identical(run$kind, "question") &&
        identical(run$pinned_inputs$document_id, document_id) &&
        (is.null(conversation) || identical(conversation_id(run), conversation))
    },
    memory_run_outputs(store, history)
  ))
  requested_at <- vapply(
    runs,
    \(run) as.numeric(as.POSIXct(run$requested_at, tz = "UTC")),
    numeric(1)
  )
  utils::tail(runs[order(requested_at)], limit)
}

store_get_agent_run <- function(store, reader_id, run_id, history = FALSE) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT * FROM",
        if (history) "reader_question_history" else "agent_run_outputs",
        "WHERE reader_id = $1 AND run_id = $2"
      ),
      params = list(reader_id, run_id)
    )
    return(agent_run_from_rows(rows))
  }

  run <- memory_run_output(store, store$memory$agent_runs[[run_id]])
  if (history && is.null(run)) {
    run <- store$memory$exchanges[[run_id]]
  }
  if (is.null(run) || !identical(run$reader_id, reader_id)) {
    return(NULL)
  }
  run
}

store_claim_agent_run <- function(
  store,
  reader_id,
  run_id,
  worker_id,
  started_at = Sys.time(),
  lease_expires_at
) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE agent_runs SET",
        paste(
          "status = 'running', worker_id = $3, started_at = $4,",
          "updated_at = $4, lease_expires_at = $5"
        ),
        paste(
          "WHERE reader_id = $1 AND run_id = $2 AND status = 'pending'",
          "AND (worker_id IS NULL OR worker_id = $3)"
        ),
        "RETURNING *"
      ),
      params = list(
        reader_id,
        run_id,
        worker_id,
        started_at,
        lease_expires_at
      )
    )
    return(agent_run_from_rows(rows))
  }

  run <- store_get_agent_run(store, reader_id, run_id)
  if (
    is.null(run) ||
      !identical(run$status, "pending") ||
      (!is.null(run$worker_id) && !identical(run$worker_id, worker_id))
  ) {
    return(NULL)
  }

  run$status <- "running"
  run$worker_id <- worker_id
  run$started_at <- started_at
  run$lease_expires_at <- lease_expires_at
  run$updated_at <- started_at
  store$memory$agent_runs[[run_id]] <- run
  run
}
