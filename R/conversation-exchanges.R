# Complete the transfer inside the same transaction as terminalization.
store_record_exchange <- function(store, run) {
  if (
    !identical(run$kind, "question") ||
      !identical(run$status, "completed") ||
      answer_is_partial(run) ||
      is.null(run$response_text) ||
      is.null(run$pinned_inputs$question)
  ) {
    return(invisible(NULL))
  }
  id <- run$run_id
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "WITH saved AS (INSERT INTO conversation_exchanges",
        "SELECT reader_id, run_id, requested_at, display_inputs ||",
        "jsonb_strip_nulls(jsonb_build_object('conversation_id', $3::text)),",
        "response_text, evidence, has_positions, can_cite",
        "FROM finished_exchanges WHERE reader_id = $1 AND run_id = $2",
        "RETURNING reader_id, run_id)",
        "UPDATE agent_runs a SET pinned_inputs = a.pinned_inputs - 'question',",
        "response_text = NULL, evidence = NULL FROM saved s",
        "WHERE a.reader_id = s.reader_id AND a.run_id = s.run_id"
      ),
      params = list(
        run$reader_id,
        id,
        run$pinned_inputs$conversation_id %||% NA_character_
      )
    )
  } else {
    fields <- c(
      "question",
      "conversation_id",
      "entry_id",
      "document_id",
      "document_content_hash",
      "document_record_hash"
    )
    store$memory$exchanges[[id]] <- list(
      run_id = id,
      reader_id = run$reader_id,
      kind = "question",
      status = "completed",
      terminal_reason = if (identical(run$terminal_reason, "complete")) {
        "complete"
      },
      requested_at = run$requested_at,
      pinned_inputs = run$pinned_inputs[intersect(
        names(run$pinned_inputs),
        fields
      )],
      response_text = run$response_text,
      evidence = run$evidence,
      archived = TRUE,
      has_positions = identical(
        run$pinned_inputs$policy_version,
        question_policy_version()
      )
    )
    run$pinned_inputs["question"] <- list(NULL)
    run["response_text"] <- list(NULL)
    if (!is.null(run$evidence)) {
      run["evidence"] <- list(NULL)
    }
    store$memory$agent_runs[[id]] <- run
  }
  invisible(NULL)
}

memory_run_output <- function(store, run) {
  if (is.null(run) || identical(run$terminal_reason, "conversation_deleted")) {
    return(NULL)
  }
  exchange <- store$memory$exchanges[[run$run_id]]
  if (!is.null(exchange) && identical(exchange$reader_id, run$reader_id)) {
    run$pinned_inputs$question <- exchange$pinned_inputs$question
    run$response_text <- exchange$response_text
    run$evidence <- exchange$evidence
  }
  run
}

memory_run_outputs <- function(store, history = FALSE) {
  runs <- store$memory$agent_runs
  outputs <- Filter(
    Negate(is.null),
    lapply(runs, \(run) memory_run_output(store, run))
  )
  if (history) {
    saved <- store$memory$exchanges
    outputs <- c(outputs, saved[setdiff(names(saved), names(runs))])
  }
  outputs
}
