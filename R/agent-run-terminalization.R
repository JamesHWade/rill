# Agent Run terminal states and recovery.

store_fail_unstarted_agent_run <- function(
  store,
  reader_id,
  run_id,
  worker_id,
  phase,
  terminal_reason,
  failed_at = utc_now()
) {
  phase <- match.arg(phase, c("start", "claim"))
  eligible_statuses <- if (identical(phase, "claim")) {
    c("pending", "running")
  } else {
    "pending"
  }
  statuses_sql <- if (identical(phase, "claim")) {
    "('pending', 'running')"
  } else {
    "('pending')"
  }
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE agent_runs SET status = 'failed',",
        "lease_expires_at = NULL, terminal_reason = $4,",
        "terminal_at = $5, updated_at = $5",
        paste(
          "WHERE reader_id = $1 AND run_id = $2 AND worker_id = $3",
          paste("AND status IN", statuses_sql)
        ),
        "RETURNING *"
      ),
      params = list(reader_id, run_id, worker_id, terminal_reason, failed_at)
    )
    return(agent_run_from_rows(rows))
  }

  run <- store_get_agent_run(store, reader_id, run_id)
  if (
    is.null(run) ||
      !run$status %in% eligible_statuses ||
      !identical(run$worker_id, worker_id)
  ) {
    return(NULL)
  }

  run$status <- "failed"
  run$lease_expires_at <- NULL
  run$terminal_reason <- terminal_reason
  run$terminal_at <- failed_at
  run$updated_at <- failed_at
  store$memory$agent_runs[[run_id]] <- run
  run
}

store_request_agent_run_cancel <- function(
  store,
  reader_id,
  run_id,
  requested_at = utc_now()
) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        paste(
          "UPDATE agent_runs SET status = CASE WHEN status = 'pending'",
          "THEN 'cancelled' ELSE 'cancelling' END,"
        ),
        paste(
          "cancel_requested_at = COALESCE(cancel_requested_at, $3),",
          "lease_expires_at = CASE WHEN status = 'pending' THEN NULL",
          "ELSE lease_expires_at END,",
          "terminal_at = CASE WHEN status = 'pending' THEN $3",
          "ELSE terminal_at END,"
        ),
        paste(
          "terminal_reason = CASE WHEN status = 'pending'",
          "THEN 'cancelled_before_start' ELSE terminal_reason END,"
        ),
        paste(
          "updated_at = CASE WHEN status = 'cancelling' THEN updated_at",
          "ELSE $3 END"
        ),
        paste(
          "WHERE reader_id = $1 AND run_id = $2",
          "AND status IN ('pending', 'running', 'cancelling')"
        ),
        "RETURNING *"
      ),
      params = list(reader_id, run_id, requested_at)
    )
    return(agent_run_from_rows(rows))
  }

  run <- store_get_agent_run(store, reader_id, run_id)
  if (is.null(run)) {
    return(NULL)
  }
  if (identical(run$status, "pending")) {
    run$status <- "cancelled"
    run$cancel_requested_at <- requested_at
    run$lease_expires_at <- NULL
    run$terminal_at <- requested_at
    run$terminal_reason <- "cancelled_before_start"
    run$updated_at <- requested_at
    store$memory$agent_runs[[run_id]] <- run
    return(run)
  }
  if (identical(run$status, "cancelling")) {
    return(run)
  }
  if (!run$status %in% c("pending", "running")) {
    return(NULL)
  }

  run$status <- "cancelling"
  run$cancel_requested_at <- requested_at
  run$updated_at <- requested_at
  store$memory$agent_runs[[run_id]] <- run
  run
}

store_finish_agent_run <- function(
  store,
  reader_id,
  run_id,
  worker_id,
  status,
  usage = list(),
  terminal_reason = NULL,
  deputy_run_id = NULL,
  response_text = NULL,
  evidence = NULL,
  finished_at = utc_now()
) {
  if (identical(store$mode, "postgres") && inherits(store$pool, "Pool")) {
    return(store_with_agent_run_reader_lock(store, reader_id, function(tx) {
      store_finish_agent_run(
        tx,
        reader_id,
        run_id,
        worker_id,
        status,
        usage,
        terminal_reason,
        deputy_run_id,
        response_text,
        evidence,
        finished_at
      )
    }))
  }
  if (!status %in% c("completed", "failed", "cancelled")) {
    cli::cli_abort(
      "{.arg status} must be completed, failed, or cancelled.",
      class = "rill_agent_run_status_invalid"
    )
  }

  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE agent_runs SET status = $4,",
        paste(
          "response_text = CASE WHEN $4 = 'completed' THEN $9::text END,",
          "evidence = CASE WHEN $4 = 'completed' THEN $10::jsonb END,",
          "lease_expires_at = NULL,",
          "usage = $5::jsonb,",
          "terminal_reason = $6, deputy_run_id = $7, terminal_at = $8,",
          "updated_at = $8"
        ),
        paste(
          "WHERE reader_id = $1 AND run_id = $2 AND worker_id = $3",
          "AND status IN ('running', 'cancelling')"
        ),
        "RETURNING *"
      ),
      params = list(
        reader_id,
        run_id,
        worker_id,
        status,
        agent_run_json(usage),
        terminal_reason %||% NA_character_,
        deputy_run_id %||% NA_character_,
        finished_at,
        response_text %||% NA_character_,
        if (length(evidence)) agent_run_json(evidence) else NA_character_
      )
    )
    run <- agent_run_from_rows(rows)
    store_record_exchange(store, run)
    return(run)
  }

  run <- store_get_agent_run(store, reader_id, run_id)
  if (
    is.null(run) ||
      !run$status %in% c("running", "cancelling") ||
      !identical(run$worker_id, worker_id)
  ) {
    return(NULL)
  }

  run$status <- status
  if (identical(status, "completed")) {
    run$response_text <- response_text
    run$evidence <- if (length(evidence)) evidence
  }
  run$lease_expires_at <- NULL
  run$usage <- usage
  run$terminal_reason <- terminal_reason
  run$deputy_run_id <- deputy_run_id
  run$terminal_at <- finished_at
  run$updated_at <- finished_at
  store$memory$agent_runs[[run_id]] <- run
  store_record_exchange(store, run)
  run
}

store_interrupt_agent_run <- function(
  store,
  reader_id,
  run_id,
  worker_id,
  terminal_reason,
  interrupted_at = utc_now()
) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE agent_runs SET status = 'interrupted',",
        paste(
          "lease_expires_at = NULL,",
          "terminal_reason = $4, terminal_at = $5, updated_at = $5"
        ),
        paste(
          "WHERE reader_id = $1 AND run_id = $2 AND worker_id = $3",
          "AND status IN ('running', 'cancelling')"
        ),
        "RETURNING *"
      ),
      params = list(
        reader_id,
        run_id,
        worker_id,
        terminal_reason,
        interrupted_at
      )
    )
    return(agent_run_from_rows(rows))
  }

  run <- store_get_agent_run(store, reader_id, run_id)
  if (
    is.null(run) ||
      !identical(run$worker_id, worker_id) ||
      !run$status %in% c("running", "cancelling")
  ) {
    return(NULL)
  }
  run$status <- "interrupted"
  run$lease_expires_at <- NULL
  run$terminal_reason <- terminal_reason
  run$terminal_at <- interrupted_at
  run$updated_at <- interrupted_at
  store$memory$agent_runs[[run_id]] <- run
  run
}

store_interrupt_agent_runs <- function(
  store,
  recovery,
  recovered_at = utc_now()
) {
  recovery <- match.arg(
    recovery,
    c("expired_lease", "process_restart")
  )
  process_restart <- identical(recovery, "process_restart")
  terminal_reason <- if (process_restart) {
    "process_restarted"
  } else {
    "lease_expired"
  }

  if (identical(store$mode, "postgres")) {
    where <- if (process_restart) {
      "WHERE status IN ('pending', 'running', 'cancelling')"
    } else {
      paste(
        "WHERE status IN ('pending', 'running', 'cancelling')",
        "AND lease_expires_at <= $1"
      )
    }
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE agent_runs SET status = 'interrupted',",
        paste(
          "lease_expires_at = NULL,",
          "terminal_reason = $2, terminal_at = $1,",
          "updated_at = $1"
        ),
        where,
        "RETURNING *"
      ),
      params = list(recovered_at, terminal_reason)
    )
    return(agent_runs_from_rows(rows))
  }

  interrupted <- list()
  for (run_id in names(store$memory$agent_runs)) {
    run <- store$memory$agent_runs[[run_id]]
    if (
      !run$status %in% c("pending", "running", "cancelling") ||
        (!process_restart &&
          (is.null(run$lease_expires_at) ||
            as.POSIXct(run$lease_expires_at, tz = "UTC") >
              as.POSIXct(recovered_at, tz = "UTC")))
    ) {
      next
    }

    run$status <- "interrupted"
    run$lease_expires_at <- NULL
    run$terminal_reason <- terminal_reason
    run$terminal_at <- recovered_at
    run$updated_at <- recovered_at
    store$memory$agent_runs[[run_id]] <- run
    interrupted[[length(interrupted) + 1L]] <- run
  }
  interrupted
}

store_interrupt_expired_agent_runs <- function(
  store,
  recovered_at = utc_now()
) {
  store_interrupt_agent_runs(
    store,
    recovery = "expired_lease",
    recovered_at = recovered_at
  )
}
