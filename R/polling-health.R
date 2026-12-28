# Return a stable, coarse failure category for an operator-facing report. The
# raw condition class remains in the private polling tables; this function is
# deliberately not a pass-through because condition messages and classes can
# contain source-specific details.
feed_poll_failure_category <- function(error_class) {
  value <- tolower(error_class %||% "")
  if (grepl("(^|_)http_(401|403)$", value)) {
    return("persistent_denial")
  }
  if (grepl("(^|_)http_(404|410)$", value)) {
    return("missing_endpoint")
  }
  if (grepl("(^|_)http_429$", value)) {
    return("rate_limited")
  }
  if (grepl("parse|xml|encoding|unsupported", value)) {
    return("parsing_fault")
  }
  "unclassified"
}

polling_health_check <- function(
  store,
  now = utc_now(),
  stale_after_minutes = 120L
) {
  if (
    length(stale_after_minutes) != 1L ||
      is.na(stale_after_minutes) ||
      !is.finite(stale_after_minutes) ||
      stale_after_minutes <= 0
  ) {
    cli::cli_abort(
      "The polling health age must be a positive number of minutes.",
      class = "rill_polling_health_invalid"
    )
  }

  snapshot <- if (identical(store$mode, "postgres")) {
    polling_health_postgres_snapshot(store)
  } else {
    polling_health_memory_snapshot(store)
  }
  checked_at <- polling_health_timestamp(now)
  last_run <- snapshot$last_run
  if (!is.null(last_run)) {
    last_run$age_minutes <- polling_health_age(
      checked_at,
      last_run$completed_at
    )
  }
  running_age <- polling_health_age(
    checked_at,
    snapshot$running_started_at
  )
  heartbeat_age <- if (snapshot$running_count > 0L && !is.na(running_age)) {
    running_age
  } else if (!is.null(last_run)) {
    last_run$age_minutes
  } else {
    NA_real_
  }
  last_successful_at <- snapshot$last_successful_acquisition_at
  last_successful_age <- polling_health_age(checked_at, last_successful_at)

  status <- if (is.null(last_run)) {
    if (
      snapshot$running_count > 0L &&
        isTRUE(heartbeat_age > stale_after_minutes)
    ) {
      "stale"
    } else if (snapshot$running_count > 0L) {
      "running"
    } else {
      "no_run"
    }
  } else if (!is.na(heartbeat_age) && heartbeat_age > stale_after_minutes) {
    "stale"
  } else if (identical(last_run$status, "failed")) {
    "failed"
  } else if (identical(last_run$status, "partial")) {
    "partial"
  } else if (!isTRUE(snapshot$preparation$available)) {
    "unavailable"
  } else if (snapshot$preparation$failed_count > 0L) {
    "preparation_failed"
  } else if (snapshot$running_count > 0L) {
    "running"
  } else if (
    identical(last_run$status, "succeeded") && last_run$due_count == 0L
  ) {
    "no_due"
  } else {
    "healthy"
  }

  structure(
    list(
      status = status,
      checked_at = checked_at,
      stale_after_minutes = as.numeric(stale_after_minutes),
      running_count = snapshot$running_count,
      running_age_minutes = running_age,
      heartbeat_age_minutes = heartbeat_age,
      last_run = last_run,
      last_successful_acquisition_at = last_successful_at,
      last_successful_acquisition_age_minutes = last_successful_age,
      preparation = snapshot$preparation,
      sanitized = TRUE
    ),
    class = "rill_polling_health"
  )
}

polling_health_memory_snapshot <- function(store) {
  runs <- store$memory$feed_poll_runs
  runs <- runs[
    !startsWith(runs$run_id, reader_refresh_run_prefix),
    ,
    drop = FALSE
  ]
  completed <- runs[
    runs$status != "running" & !is.na(runs$completed_at),
    ,
    drop = FALSE
  ]
  running_count <- sum(runs$status == "running")
  running_rows <- runs[
    runs$status == "running" & !is.na(runs$started_at),
    ,
    drop = FALSE
  ]
  running_started_at <- if (nrow(running_rows)) {
    min(polling_health_timestamp(running_rows$started_at))
  } else {
    polling_health_timestamp(NA_character_)
  }
  last_run <- NULL
  if (nrow(completed)) {
    completed_at <- polling_health_timestamp(completed$completed_at)
    order_index <- order(
      completed_at,
      completed$started_at,
      completed$run_id,
      decreasing = TRUE,
      na.last = TRUE
    )[[1L]]
    row <- completed[order_index, , drop = FALSE]
    run_id <- row$run_id[[1L]]
    failed_classes <- store$memory$feed_poll_outcomes$error_class[
      store$memory$feed_poll_outcomes$run_id == run_id &
        store$memory$feed_poll_outcomes$status == "failed"
    ]
    last_run <- list(
      status = row$status[[1L]],
      completed_at = polling_health_timestamp(row$completed_at[[1L]]),
      due_count = as.integer(row$due_count[[1L]]),
      succeeded_count = as.integer(row$succeeded_count[[1L]]),
      failed_count = as.integer(row$failed_count[[1L]]),
      failure_threshold = as.integer(row$failure_threshold[[1L]]),
      failure_categories = polling_health_failure_categories(failed_classes)
    )
  }

  outcomes <- store$memory$feed_poll_outcomes
  successful <- outcomes[
    outcomes$status != "failed" &
      !is.na(outcomes$completed_at) &
      !startsWith(outcomes$run_id, reader_refresh_run_prefix),
    ,
    drop = FALSE
  ]
  last_successful_at <- if (nrow(successful)) {
    max(polling_health_timestamp(successful$completed_at))
  } else {
    polling_health_timestamp(NA_character_)
  }

  preparations <- if (
    exists(
      "article_preparations",
      envir = store$memory,
      inherits = FALSE
    )
  ) {
    store$memory$article_preparations
  } else {
    NULL
  }
  preparation <- if (is.null(preparations)) {
    list(
      available = FALSE,
      succeeded_count = NA_integer_,
      failed_count = NA_integer_,
      running_count = NA_integer_
    )
  } else {
    statuses <- if (length(preparations)) {
      vapply(
        preparations,
        \(attempt) as.character(attempt$status %||% NA_character_),
        character(1)
      )
    } else {
      character()
    }
    list(
      available = TRUE,
      succeeded_count = sum(statuses == "succeeded", na.rm = TRUE),
      failed_count = sum(statuses == "failed", na.rm = TRUE),
      running_count = sum(statuses == "running", na.rm = TRUE)
    )
  }

  list(
    running_count = as.integer(running_count),
    running_started_at = running_started_at,
    last_run = last_run,
    last_successful_acquisition_at = last_successful_at,
    preparation = preparation
  )
}

polling_health_postgres_snapshot <- function(store) {
  scheduled_only <- "NOT starts_with(run_id, $1)"
  prefix <- list(reader_refresh_run_prefix)
  running <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT count(*)::integer AS running_count,",
      "min(started_at) AS running_started_at",
      "FROM feed_poll_runs WHERE status = 'running' AND",
      scheduled_only
    ),
    params = prefix
  )
  last <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT run_id, status, completed_at, due_count, succeeded_count,",
      "failed_count, failure_threshold FROM feed_poll_runs",
      "WHERE status <> 'running' AND completed_at IS NOT NULL AND",
      scheduled_only,
      "ORDER BY completed_at DESC, started_at DESC, run_id DESC LIMIT 1"
    ),
    params = prefix
  )
  last_run <- NULL
  if (nrow(last)) {
    failed_classes <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT error_class FROM feed_poll_outcomes",
        "WHERE run_id = $1 AND status = 'failed'"
      ),
      params = list(last$run_id[[1L]])
    )$error_class
    last_run <- list(
      status = as.character(last$status[[1L]]),
      completed_at = polling_health_timestamp(last$completed_at[[1L]]),
      due_count = as.integer(last$due_count[[1L]]),
      succeeded_count = as.integer(last$succeeded_count[[1L]]),
      failed_count = as.integer(last$failed_count[[1L]]),
      failure_threshold = as.integer(last$failure_threshold[[1L]]),
      failure_categories = polling_health_failure_categories(failed_classes)
    )
  }
  successful <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT max(completed_at) FILTER (WHERE status <> 'failed')",
      "AS last_successful_acquisition_at FROM feed_poll_outcomes WHERE",
      scheduled_only
    ),
    params = prefix
  )
  preparation <- tryCatch(
    {
      counts <- DBI::dbGetQuery(
        store$pool,
        paste(
          "SELECT count(*) FILTER (WHERE status = 'succeeded')::integer AS succeeded_count,",
          "count(*) FILTER (WHERE status = 'failed')::integer AS failed_count,",
          "count(*) FILTER (WHERE status = 'running')::integer AS running_count",
          "FROM article_preparations"
        )
      )
      list(
        available = TRUE,
        succeeded_count = as.integer(counts$succeeded_count[[1L]]),
        failed_count = as.integer(counts$failed_count[[1L]]),
        running_count = as.integer(counts$running_count[[1L]])
      )
    },
    error = function(error) {
      list(
        available = FALSE,
        succeeded_count = NA_integer_,
        failed_count = NA_integer_,
        running_count = NA_integer_
      )
    }
  )
  list(
    running_count = as.integer(running$running_count[[1L]]),
    running_started_at = polling_health_timestamp(
      running$running_started_at[[1L]]
    ),
    last_run = last_run,
    last_successful_acquisition_at = polling_health_timestamp(
      successful$last_successful_acquisition_at[[1L]]
    ),
    preparation = preparation
  )
}

polling_health_timestamp <- function(value) {
  if (inherits(value, "POSIXt")) {
    return(as.POSIXct(value, tz = "UTC"))
  }
  if (is.null(value) || !length(value)) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
  }
  parsed <- suppressWarnings(as.POSIXct(value, tz = "UTC"))
  if (length(parsed) == 1L && is.na(parsed[[1L]])) {
    return(as.POSIXct(NA_real_, origin = "1970-01-01", tz = "UTC"))
  }
  parsed
}

polling_health_age <- function(now, at) {
  if (is.na(at)) {
    return(NA_real_)
  }
  age <- as.numeric(difftime(now, at, units = "mins"))
  if (!is.finite(age)) NA_real_ else max(0, age)
}

polling_health_failure_categories <- function(error_classes) {
  if (!length(error_classes)) {
    return(integer())
  }
  counts <- table(vapply(
    error_classes,
    feed_poll_failure_category,
    character(1)
  ))
  as.integer(counts) |>
    stats::setNames(names(counts))
}

format_polling_health <- function(health) {
  lines <- c(
    paste0("status: ", health$status),
    paste0("running polls: ", health$running_count),
    paste0(
      "active run age (minutes): ",
      format_health_number(health$running_age_minutes)
    ),
    paste0(
      "heartbeat age (minutes): ",
      format_health_number(health$heartbeat_age_minutes)
    )
  )
  if (is.null(health$last_run)) {
    lines <- c(lines, "last run: none")
  } else {
    last <- health$last_run
    lines <- c(
      lines,
      paste0("last run: ", last$status),
      paste0(
        "last run age (minutes): ",
        format_health_number(last$age_minutes)
      ),
      paste0("last run due: ", last$due_count),
      paste0("last run succeeded: ", last$succeeded_count),
      paste0("last run failed: ", last$failed_count)
    )
    categories <- last$failure_categories
    if (length(categories)) {
      lines <- c(
        lines,
        paste0(
          "last run failure categories: ",
          paste(
            paste(names(categories), categories, sep = "="),
            collapse = ", "
          )
        )
      )
    }
  }
  lines <- c(
    lines,
    paste0(
      "last successful acquisition age (minutes): ",
      format_health_number(health$last_successful_acquisition_age_minutes)
    )
  )
  if (isTRUE(health$preparation$available)) {
    lines <- c(
      lines,
      paste0(
        "article preparation: ",
        health$preparation$succeeded_count,
        " succeeded; ",
        health$preparation$failed_count,
        " failed; ",
        health$preparation$running_count,
        " running"
      )
    )
  } else {
    lines <- c(lines, "article preparation: unavailable")
  }
  paste(lines, collapse = "\n")
}

format_health_number <- function(value) {
  if (is.na(value)) "unknown" else format(round(value, 1), trim = TRUE)
}

# Some Feeds and articles fail in most runs, and Rill retries them itself. Like
# poll_feeds(), signal an error only when polling as a whole needs attention.
polling_health_exit_status <- function(health) {
  if (health$status %in% c("no_run", "stale", "failed", "unavailable")) {
    1L
  } else {
    0L
  }
}

polling_health_database <- function(
  database_url,
  now = utc_now(),
  stale_after_minutes = 120L
) {
  connection_args <- postgres_connection_args(database_url)
  existing_options <- connection_args$options %||% ""
  connection_args$options <- paste(
    trimws(existing_options),
    "-c default_transaction_read_only=on"
  )
  database_pool <- tryCatch(
    do.call(
      pool::dbPool,
      c(
        list(drv = RPostgres::Postgres()),
        connection_args,
        list(minSize = 1L, maxSize = 1L, idleTimeout = 60)
      )
    ),
    error = function(error) {
      cli::cli_abort(
        "Can't read Feed polling health from PostgreSQL.",
        class = "rill_polling_health_unavailable"
      )
    }
  )
  on.exit(pool::poolClose(database_pool), add = TRUE)
  store <- structure(
    list(mode = "postgres", pool = database_pool),
    class = "rill_store"
  )
  tryCatch(
    polling_health_check(
      store,
      now = now,
      stale_after_minutes = stale_after_minutes
    ),
    error = function(error) {
      cli::cli_abort(
        "Can't read Feed polling health from PostgreSQL.",
        class = "rill_polling_health_unavailable"
      )
    }
  )
}
