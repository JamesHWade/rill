# Agent Run persistence conversion helpers.

agent_run_json <- function(value) {
  as.character(jsonlite::toJSON(
    value,
    auto_unbox = TRUE,
    null = "null",
    # Otherwise an unknown number, such as a price, is saved as the text "NA".
    na = "null",
    digits = NA
  ))
}

# Question history stays a list, even for a single exchange. In other kinds, a
# list of one identifier reads back as that identifier.
agent_run_inputs <- function(json, kind) {
  jsonlite::fromJSON(
    json,
    simplifyVector = !identical(kind, "question"),
    simplifyDataFrame = FALSE,
    simplifyMatrix = FALSE
  )
}

agent_run_from_rows <- function(rows) {
  if (!nrow(rows)) {
    return(NULL)
  }
  agent_run_from_row(rows[1L, , drop = FALSE])
}

agent_runs_from_rows <- function(rows) {
  if (!nrow(rows)) {
    return(list())
  }
  lapply(seq_len(nrow(rows)), function(index) {
    agent_run_from_row(rows[index, , drop = FALSE])
  })
}

agent_run_from_row <- function(row) {
  value <- function(name) {
    item <- row[[name]][[1L]]
    if (length(item) == 0L || is.na(item)) NULL else item
  }

  run <- list(
    run_id = value("run_id"),
    reader_id = value("reader_id"),
    kind = value("kind"),
    request_key = value("request_key"),
    retry_of_run_id = value("retry_of_run_id"),
    status = value("status"),
    pinned_inputs = agent_run_inputs(
      as.character(value("pinned_inputs")),
      value("kind")
    ),
    requested_at = value("requested_at")
  )

  if (isTRUE(value("archived"))) {
    run$archived <- TRUE
    run$has_positions <- value("has_positions")
  }
  optional_fields <- c(
    "started_at",
    "worker_id",
    "lease_expires_at",
    "response_text",
    "cancel_requested_at",
    "terminal_at",
    "terminal_reason",
    "deputy_run_id"
  )
  if (!identical(run$status, "pending")) {
    optional_fields <- c(optional_fields, "updated_at")
  }
  for (name in optional_fields) {
    item <- value(name)
    if (!is.null(item)) {
      run[[name]] <- item
    }
  }

  evidence <- value("evidence")
  if (!is.null(evidence)) {
    run$evidence <- jsonlite::fromJSON(
      as.character(evidence),
      simplifyVector = FALSE
    )
  }
  usage <- value("usage")
  if (!is.null(usage)) {
    run$usage <- jsonlite::fromJSON(
      as.character(usage),
      simplifyVector = TRUE
    )
  }
  run
}
