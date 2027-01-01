abort_question_history_changed <- function() {
  cli::cli_abort(
    c(
      "The original conversation is no longer available.",
      "i" = "Ask a new question about this copy."
    ),
    class = "rill_agent_history_changed"
  )
}

# A missing Run can be a deleted request or a display-only exchange. Neither
# permits a second dispatch. Repeat the check under the Reader lock at start.
check_question_request <- function(store, reader_id, run_id, previous = NULL) {
  used <- if (identical(store$mode, "postgres")) {
    DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT EXISTS (SELECT 1 FROM agent_runs WHERE reader_id = $1 AND run_id = $2",
        "UNION ALL SELECT 1 FROM conversation_exchanges",
        "WHERE reader_id = $1 AND run_id = $2",
        "UNION ALL SELECT 1 FROM deleted_question_keys WHERE reader_id = $1",
        "AND fingerprint = sha256(convert_to('deleted-question:' || $2, 'UTF8'))) AS used"
      ),
      params = list(reader_id, run_id)
    )$used
  } else {
    !is.null(store$memory$agent_runs[[run_id]]) ||
      !is.null(store$memory$exchanges[[run_id]]) ||
      rill_id("deleted-question", reader_id, run_id) %in%
        store$memory$deleted_question_keys[[reader_id]]
  }
  if (used) {
    abort_question_history_changed()
  }
  for (id in previous) {
    if (
      !identical(store_get_agent_run(store, reader_id, id)$kind, "question")
    ) {
      abort_question_history_changed()
    }
  }
}

# Confirm the full set, including older and unsuccessful attempts outside the
# panel's display limit. A subset is used only by the indexed history adapter.
# With `quoting`, also those about another story whose answers quote this copy.
question_ids <- function(store, reader_id, document_id, quoting = FALSE) {
  if (identical(store$mode, "postgres")) {
    return(
      DBI::dbGetQuery(
        store$pool,
        paste(
          "SELECT run_id FROM reader_question_history WHERE reader_id = $1",
          "AND (pinned_inputs->>'document_id' = $2",
          if (quoting) {
            paste(
              "OR evidence @> jsonb_build_array(jsonb_build_object('source',",
              "jsonb_build_object('document_id', $2::text)))"
            )
          },
          ") ORDER BY run_id"
        ),
        params = list(reader_id, document_id)
      )$run_id
    )
  }
  quoted <- function(run) {
    quoting &&
      document_id %in%
        unlist(lapply(run$evidence, \(passage) passage$source$document_id))
  }
  runs <- Filter(
    function(run) {
      identical(run$reader_id, reader_id) &&
        identical(run$kind, "question") &&
        (identical(run$pinned_inputs$document_id, document_id) || quoted(run))
    },
    memory_run_outputs(store, history = TRUE)
  )
  sort(unname(vapply(runs, `[[`, "", "run_id")))
}

store_delete_questions <- function(
  store,
  reader_id,
  document_id,
  ids,
  entire_copy = TRUE
) {
  if (
    !store_scalar_string(document_id) ||
      !is.character(ids) ||
      !length(ids) ||
      anyNA(ids) ||
      anyDuplicated(ids) > 0L
  ) {
    abort_question_history_changed()
  }
  store_with_agent_run_reader_lock(store, reader_id, function(tx) {
    if (
      !identical(
        store_resolve_reader(tx, reader_id, lock = TRUE)$status,
        "active"
      ) ||
        is.null(store_get_document_by_id(tx, reader_id, document_id))
    ) {
      abort_question_history_changed()
    }
    active <- store_get_active_agent_run(tx, reader_id, "question")
    current <- question_ids(tx, reader_id, document_id)
    if (
      identical(active$pinned_inputs$document_id, document_id) ||
        !all(ids %in% current) ||
        (entire_copy && !setequal(ids, current))
    ) {
      abort_question_history_changed()
    }
    delete_question_records(tx, reader_id, ids)
  })
  notify_history_change(store, reader_id)
  invisible(length(ids))
}

# Inside a transaction that holds the Reader lock.
delete_question_records <- function(tx, reader_id, ids) {
  if (identical(tx$mode, "postgres")) {
    params <- list(reader_id, agent_run_json(as.list(ids)))
    DBI::dbExecute(
      tx$pool,
      paste(
        "INSERT INTO deleted_question_keys (reader_id, fingerprint)",
        "SELECT $1, sha256(convert_to('deleted-question:' || id, 'UTF8'))",
        "FROM jsonb_array_elements_text($2::jsonb) AS keys(id)"
      ),
      params = params
    )
    DBI::dbExecute(
      tx$pool,
      paste(
        "DELETE FROM conversation_exchanges WHERE reader_id = $1",
        "AND run_id IN (SELECT jsonb_array_elements_text($2::jsonb))"
      ),
      params = params
    )
    DBI::dbExecute(
      tx$pool,
      paste(
        "UPDATE agent_runs SET status = 'cancelled', terminal_reason = 'conversation_deleted',",
        "pinned_inputs = '{}'::jsonb, response_text = NULL, evidence = NULL,",
        "usage = NULL, worker_id = NULL, deputy_run_id = NULL, retry_of_run_id = NULL",
        "WHERE reader_id = $1 AND kind = 'question'",
        "AND run_id IN (SELECT jsonb_array_elements_text($2::jsonb))"
      ),
      params = params
    )
  } else {
    tx$memory$deleted_question_keys[[reader_id]] <- c(
      tx$memory$deleted_question_keys[[reader_id]],
      unname(vapply(
        ids,
        \(id) rill_id("deleted-question", reader_id, id),
        ""
      ))
    )
    for (id in ids) {
      tx$memory$exchanges[[id]] <- NULL
      run <- tx$memory$agent_runs[[id]]
      if (is.null(run)) {
        next
      }
      run <- run[c(
        "reader_id",
        "run_id",
        "kind",
        "request_key",
        "requested_at",
        "terminal_at",
        "updated_at"
      )]
      run$status <- "cancelled"
      run$terminal_reason <- "conversation_deleted"
      run$pinned_inputs <- list()
      tx$memory$agent_runs[[id]] <- run
    }
  }
}

notify_history_change <- function(store, reader_id) {
  changed <- store$history_changes[[reader_id]]
  if (!is.null(changed)) {
    changed(shiny::isolate(changed()) + 1)
  }
  invisible(NULL)
}
