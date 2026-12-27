# An active Retry may still be reading its pinned predecessors. Leave those
# rows for the first sweep after it ends, even across the 30-day boundary.
expire_reader_runs <- function(store, reader_id, cutoff) {
  store_with_agent_run_reader_lock(store, reader_id, function(tx) {
    live <- store_get_active_agent_run(tx, reader_id, "question")
    protected <- c(
      live$retry_of_run_id,
      unlist(live$pinned_inputs$history_run_ids)
    )
    if (identical(tx$mode, "postgres")) {
      # Keep only the reference required by the current Orientation's
      # composite foreign key. Use the publication time for required dates.
      DBI::dbExecute(
        tx$pool,
        paste(
          "UPDATE agent_runs a SET pinned_inputs = '{}'::jsonb,",
          "request_key = 'orientation-reference:' || a.run_id,",
          "terminal_reason = 'orientation_reference', requested_at = o.evaluated_at,",
          "updated_at = o.evaluated_at, terminal_at = o.evaluated_at, started_at = NULL,",
          "worker_id = NULL, lease_expires_at = NULL, cancel_requested_at = NULL,",
          "usage = NULL, deputy_run_id = NULL, retry_of_run_id = NULL,",
          "response_text = NULL, evidence = NULL FROM orientations o",
          "WHERE a.reader_id = $1 AND a.kind = 'orientation' AND a.status = 'completed'",
          "AND o.reader_id = a.reader_id AND o.evaluation_run_id = a.run_id",
          "AND a.terminal_reason IS DISTINCT FROM 'orientation_reference'",
          "AND COALESCE(a.terminal_at, a.updated_at) <= $2"
        ),
        params = list(reader_id, cutoff)
      )
      return(DBI::dbExecute(
        tx$pool,
        paste(
          "DELETE FROM agent_runs WHERE reader_id = $1",
          "AND status IN ('completed', 'failed', 'cancelled', 'interrupted')",
          "AND COALESCE(terminal_at, updated_at) <= $2",
          "AND NOT EXISTS (SELECT 1 FROM orientations o",
          "WHERE o.reader_id = $1 AND o.evaluation_run_id = agent_runs.run_id)",
          "AND run_id NOT IN (SELECT jsonb_array_elements_text($3::jsonb))",
          # Fail closed for a legacy answer that could not be migrated.
          "AND NOT (kind = 'question' AND status = 'completed'",
          "AND terminal_reason IS DISTINCT FROM 'max_tokens' AND response_text IS NOT NULL)"
        ),
        params = list(reader_id, cutoff, agent_run_json(as.list(protected)))
      ))
    }
    runs <- tx$memory$agent_runs
    expired <- names(Filter(
      function(run) {
        at <- run$terminal_at %||% run$updated_at
        identical(run$reader_id, reader_id) &&
          agent_run_ended(run) &&
          !run$run_id %in% protected &&
          !is.null(at) &&
          isTRUE(as.POSIXct(at, tz = "UTC") <= cutoff) &&
          !(identical(run$kind, "question") &&
            identical(run$status, "completed") &&
            !answer_is_partial(run) &&
            !is.null(run$response_text))
      },
      runs
    ))
    orientation <- tx$memory$orientations[[reader_id]]
    producer <- orientation$agent_run_id
    if (isTRUE(producer %in% expired)) {
      expired <- setdiff(expired, producer)
      at <- orientation$evaluated_at
      runs[[producer]] <- list(
        run_id = producer,
        reader_id = reader_id,
        kind = "orientation",
        status = "completed",
        pinned_inputs = list(),
        request_key = paste0("orientation-reference:", producer),
        terminal_reason = "orientation_reference",
        requested_at = at,
        updated_at = at,
        terminal_at = at
      )
      tx$memory$agent_runs[[producer]] <- runs[[producer]]
    }
    if (length(expired)) {
      runs[expired] <- NULL
      for (id in names(runs)) {
        if (isTRUE(runs[[id]]$retry_of_run_id %in% expired)) {
          runs[[id]]$retry_of_run_id <- NULL
        }
      }
      tx$memory$agent_runs <- runs
    }
    length(expired)
  })
}

store_expire_agent_runs <- function(store, now = Sys.time()) {
  cutoff <- as.POSIXct(now, tz = "UTC") - 30 * 86400
  readers <- if (identical(store$mode, "postgres")) {
    DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT DISTINCT reader_id FROM agent_runs",
        "WHERE status IN ('completed', 'failed', 'cancelled', 'interrupted')",
        "AND COALESCE(terminal_at, updated_at) <= $1"
      ),
      params = list(cutoff)
    )$reader_id
  } else {
    unique(vapply(store$memory$agent_runs, `[[`, "", "reader_id"))
  }
  count <- 0L
  for (reader_id in readers) {
    count <- count + expire_reader_runs(store, reader_id, cutoff)
  }
  invisible(count)
}

schedule_run_retention <- function(store) {
  if (!identical(store$mode, "postgres")) {
    return(\() NULL)
  }
  timer <- new.env(parent = emptyenv())
  sweep <- function() {
    tryCatch(store_expire_agent_runs(store), error = function(error) {
      telemetry_log(
        "warn",
        "agent_run.retention_failed",
        list("error.type" = class(error)[[1L]])
      )
    })
    timer$cancel <- later::later(sweep, 3600)
  }
  sweep()
  \() timer$cancel()
}
