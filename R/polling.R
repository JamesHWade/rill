#' Poll feeds that are due
#'
#' `poll_feeds()` refreshes each feed that at least one active reader follows
#' once its polling interval has passed, then prepares recent full articles.
#' Schedule it with `Rscript scripts/poll.R`. It needs `DATABASE_URL`.
#'
#' Only one poll runs at a time: a call made while another is running returns
#' without polling. Rill checks several feeds at once, but asks any one site for
#' at most four at a time. Each feed's outcome is saved in the database for 30
#' days. Feeds that keep failing are retried less often, from hourly up to
#' daily; a manual refresh in the app still checks them straight away. A feed
#' whose site says it is gone for good (HTTP 410) isn't checked again unless
#' you refresh that feed yourself. After polling, Rill tries the links you sent
#' that it couldn't read yet. Then it prepares up to 100 missing article copies
#' from the past seven days, for at most ten minutes. It does both even when
#' feeds failed.
#'
#' Two environment variables control polling:
#'
#' * `RILL_POLL_INTERVAL_MINUTES` (default 60): minutes before a feed is
#'   checked again. Schedule polls at least this often. A feed that is due
#'   within the next few minutes is checked early, so an hourly schedule checks
#'   every feed hourly.
#' * `RILL_POLL_FAILURE_THRESHOLD` (default 5): the number of failed feeds
#'   that makes the run signal an error.
#'
#' @return Invisibly, a summary of the run with one outcome per feed. When
#'   failures reach the threshold, `poll_feeds()` signals an error of class
#'   `rill_feed_poll_failure_threshold` instead, after preparing articles.
#' @export
poll_feeds <- function() {
  config <- rill_config()
  if (config$demo_mode) {
    cli::cli_abort(c(
      "Can't poll feeds without a durable store.",
      "i" = "Set {.envvar DATABASE_URL} to a PostgreSQL connection string."
    ))
  }

  init_telemetry(config)
  # This runs every hour, so records go on time even when nobody asks anything.
  delete_old_run_records(config$run_records)
  store <- rill_store(config)
  on.exit(rill_store_close(store), add = TRUE)

  result <- run_due_feed_polling(
    store,
    interval_minutes = config$poll_interval_minutes,
    failure_threshold = config$poll_failure_threshold
  )
  if (identical(result$status, "skipped_overlap")) {
    cli::cli_inform(c(
      "i" = "Another Feed polling run is active; skipped."
    ))
    return(invisible(result))
  }
  report_feed_poll_failures(result)
  result$links <- fetch_due_sent_links(store, config)
  if (result$links$read + result$links$failed > 0L) {
    cli::cli_inform(c(
      "i" = "Saved links: {result$links$read} read; {result$links$failed} without text."
    ))
  }
  result$preparation <- prepare_recent_articles(store, config)
  cli::cli_inform(c(
    "i" = "Article preparation: {result$preparation$prepared} prepared; {result$preparation$failed} failed."
  ))
  if (identical(result$status, "failed")) {
    cli::cli_abort(
      c(
        "Feed polling reached the failure threshold.",
        "x" = paste0(
          result$failed_count,
          " of ",
          result$due_count,
          " due Feeds failed; threshold: ",
          result$failure_threshold,
          "."
        )
      ),
      class = "rill_feed_poll_failure_threshold",
      result = result
    )
  }
  if (identical(result$status, "partial")) {
    cli::cli_warn(paste0(
      result$failed_count,
      " of ",
      result$due_count,
      " due Feeds failed; recorded for retry."
    ))
  } else {
    cli::cli_inform(c(
      "v" = "Checked {result$due_count} due Feed{?s}; all succeeded."
    ))
  }
  invisible(result)
}

report_feed_poll_failures <- function(result) {
  if (!result$failed_count) {
    return(invisible(NULL))
  }
  cli::cli_inform(c(
    "i" = "Feed polling run: {result$run_id}",
    "i" = "{result$succeeded_count} of {result$due_count} due Feeds succeeded; {result$failed_count} failed."
  ))
  failed <- Filter(
    \(outcome) identical(outcome$status, "failed"),
    result$outcomes
  )
  counts <- table(vapply(failed, \(outcome) outcome$error_class, character(1)))
  if (length(counts)) {
    details <- paste(
      names(counts),
      as.integer(counts),
      sep = ": ",
      collapse = "; "
    )
    cli::cli_inform(c("i" = "Feed failures by condition class: {details}."))
  }
  invisible(NULL)
}

run_due_feed_polling <- function(
  store,
  interval_minutes,
  failure_threshold,
  fetch = fetch_feeds,
  now = utc_now()
) {
  run_feed_polling(
    store,
    select_feeds = \() store_list_due_feeds(store, now, interval_minutes),
    failure_threshold = failure_threshold,
    fetch = fetch,
    now = now,
    scheduled = TRUE
  )
}

select_reader_feeds <- function(
  store,
  reader_id,
  feed_ids = NULL,
  failed_only = FALSE
) {
  feeds <- store_list_feeds(store, reader_id, source_kind = "subscription")
  feeds <- if (is.null(feed_ids)) {
    feeds[!feeds$poll_status %in% "gone", , drop = FALSE]
  } else {
    feeds[feeds$feed_id %in% feed_ids, , drop = FALSE]
  }
  if (failed_only) {
    feeds <- feeds[feeds$poll_status %in% "failed", , drop = FALSE]
  }
  feeds
}

refresh_reader_feeds <- function(
  store,
  reader_id,
  feed_ids = NULL,
  failed_only = FALSE,
  progress = function(index, total, title) NULL,
  fetch = fetch_feeds
) {
  run_feed_polling(
    store,
    select_feeds = function() {
      select_reader_feeds(store, reader_id, feed_ids, failed_only)
    },
    failure_threshold = 1L,
    fetch = fetch,
    progress = progress
  )
}

run_feed_polling <- function(
  store,
  select_feeds,
  failure_threshold,
  fetch,
  now = utc_now(),
  progress = function(index, total, title) NULL,
  scheduled = FALSE
) {
  locked <- store_with_feed_poll_lock(store, function() {
    recovered_count <- store_recover_feed_poll_runs(store, now)
    if (recovered_count) {
      telemetry_log(
        "warn",
        "feed_poll.recovered_interrupted_runs",
        list("poll.recovered_count" = recovered_count)
      )
    }
    feeds <- select_feeds()
    run_id <- new_feed_poll_run_id(now, scheduled)
    store_start_feed_poll_run(
      store,
      run_id,
      started_at = now,
      due_count = nrow(feeds),
      failure_threshold = failure_threshold
    )

    outcomes <- list()
    tryCatch(
      for (batch in feed_poll_batches(feeds$feed_url)) {
        progress(length(outcomes), nrow(feeds), feeds$title[[batch[[1L]]]])
        started_at <- utc_now()
        fetched <- fetch(feeds[batch, , drop = FALSE])
        for (position in seq_along(batch)) {
          index <- batch[[position]]
          outcomes[[length(outcomes) + 1L]] <- save_polled_feed(
            store,
            run_id,
            as.list(feeds[index, , drop = FALSE]),
            fetched[[position]],
            started_at
          )
          progress(length(outcomes), nrow(feeds), feeds$title[[index]])
        }
      },
      error = function(error) {
        failed <- vapply(
          outcomes,
          \(outcome) identical(outcome$status, "failed"),
          logical(1)
        )
        succeeded_count <- length(outcomes) - sum(failed)
        try(
          store_finish_feed_poll_run(
            store,
            run_id,
            status = "failed",
            succeeded_count = succeeded_count,
            failed_count = nrow(feeds) - succeeded_count,
            error_class = class(error)[[1L]],
            error_message = conditionMessage(error)
          ),
          silent = TRUE
        )
        stop(error)
      }
    )
    failed <- vapply(
      outcomes,
      \(outcome) identical(outcome$status, "failed"),
      logical(1)
    )
    failed_count <- sum(failed)
    succeeded_count <- length(outcomes) - failed_count
    status <- if (failed_count >= failure_threshold) {
      "failed"
    } else if (failed_count) {
      "partial"
    } else {
      "succeeded"
    }
    store_finish_feed_poll_run(
      store,
      run_id,
      status,
      succeeded_count,
      failed_count
    )
    store_prune_feed_poll_runs(store, now)
    telemetry_log(
      if (identical(status, "failed")) "error" else "info",
      "feed_poll.completed",
      list(
        "poll.run_id" = run_id,
        "poll.status" = status,
        "poll.due_count" = nrow(feeds),
        "poll.succeeded_count" = succeeded_count,
        "poll.failed_count" = failed_count
      )
    )
    list(
      run_id = run_id,
      status = status,
      due_count = nrow(feeds),
      succeeded_count = succeeded_count,
      failed_count = failed_count,
      failure_threshold = failure_threshold,
      recovered_count = recovered_count,
      outcomes = outcomes
    )
  })

  if (!locked$acquired) {
    telemetry_log("info", "feed_poll.skipped_overlap")
    return(list(
      run_id = NULL,
      status = "skipped_overlap",
      due_count = 0L,
      succeeded_count = 0L,
      failed_count = 0L,
      failure_threshold = failure_threshold,
      recovered_count = 0L,
      outcomes = list()
    ))
  }
  locked$value
}

store_recover_feed_poll_runs <- function(store, recovered_at) {
  error_class <- "rill_feed_poll_interrupted"
  error_message <- "The previous polling process stopped before completion."
  if (identical(store$mode, "postgres")) {
    recovered <- DBI::dbGetQuery(
      store$pool,
      paste(
        "WITH outcome_counts AS (",
        "SELECT runs.run_id, count(outcomes.feed_id) FILTER (",
        "WHERE outcomes.status <> 'failed')::integer AS succeeded_count",
        "FROM feed_poll_runs runs LEFT JOIN feed_poll_outcomes outcomes",
        "ON outcomes.run_id = runs.run_id WHERE runs.status = 'running'",
        "GROUP BY runs.run_id",
        ") UPDATE feed_poll_runs AS runs SET status = 'failed',",
        "completed_at = $1, succeeded_count = counts.succeeded_count,",
        "failed_count = runs.due_count - counts.succeeded_count,",
        "error_class = $2, error_message = $3 FROM outcome_counts counts",
        "WHERE runs.run_id = counts.run_id RETURNING runs.run_id"
      ),
      params = list(recovered_at, error_class, error_message)
    )
    return(nrow(recovered))
  }
  running <- which(store$memory$feed_poll_runs$status == "running")
  if (!length(running)) {
    return(0L)
  }
  store$memory$feed_poll_runs$status[running] <- "failed"
  store$memory$feed_poll_runs$completed_at[running] <- recovered_at
  store$memory$feed_poll_runs$error_class[running] <- error_class
  store$memory$feed_poll_runs$error_message[running] <- error_message
  for (index in running) {
    run_id <- store$memory$feed_poll_runs$run_id[[index]]
    outcomes <- store$memory$feed_poll_outcomes[
      store$memory$feed_poll_outcomes$run_id == run_id,
      ,
      drop = FALSE
    ]
    succeeded_count <- sum(outcomes$status != "failed")
    store$memory$feed_poll_runs$succeeded_count[[index]] <- succeeded_count
    store$memory$feed_poll_runs$failed_count[[index]] <-
      store$memory$feed_poll_runs$due_count[[index]] - succeeded_count
  }
  length(running)
}

# Feeds are fetched in batches that ask any one host for at most four at once.
feed_poll_batches <- function(feed_urls, size = 20L, per_host = 4L) {
  hosts <- tolower(sub("^[^:]*://([^/?#]*).*$", "\\1", feed_urls))
  place <- stats::ave(seq_along(hosts), hosts, FUN = seq_along)
  rounds <- split(seq_along(hosts), (place - 1L) %/% per_host)
  batches <- lapply(rounds, \(round) {
    split(round, (seq_along(round) - 1L) %/% size)
  })
  unlist(batches, recursive = FALSE, use.names = FALSE)
}

save_polled_feed <- function(store, run_id, feed, fetched, started_at) {
  saved <- if (inherits(fetched, "error")) {
    fetched
  } else {
    tryCatch(store_save_fetched_feed(store, fetched, feed), error = identity)
  }
  outcome <- if (inherits(saved, "error")) {
    telemetry_log(
      "warn",
      "feed_poll.feed_failed",
      list(
        "poll.run_id" = run_id,
        "feed.id" = feed$feed_id,
        "error.type" = class(saved)[[1L]]
      )
    )
    list(
      run_id = run_id,
      feed_id = feed$feed_id,
      status = "failed",
      added_count = 0L,
      error_class = class(saved)[[1L]],
      error_message = conditionMessage(saved)
    )
  } else {
    list(
      run_id = run_id,
      feed_id = feed$feed_id,
      status = if (saved$not_modified) "not_modified" else "updated",
      added_count = as.integer(saved$added),
      error_class = NA_character_,
      error_message = NA_character_
    )
  }
  store_record_feed_poll_outcome(
    store,
    outcome,
    started_at = started_at,
    completed_at = utc_now()
  )
  outcome
}

# A Reader's refresh shares the scheduled poll's history. The prefix keeps it
# from counting as a scheduled run in polling_health_check().
reader_refresh_run_prefix <- "reader-refresh-"

new_feed_poll_run_id <- function(now, scheduled) {
  id <- rill_id(
    "feed-poll-run",
    now,
    Sys.getpid(),
    Sys.time(),
    stats::runif(1)
  )
  if (scheduled) id else paste0(reader_refresh_run_prefix, id)
}

store_with_feed_poll_lock <- function(store, code) {
  if (!identical(store$mode, "postgres")) {
    if (isTRUE(store$memory$feed_poll_locked)) {
      return(list(acquired = FALSE, value = NULL))
    }
    store$memory$feed_poll_locked <- TRUE
    on.exit(store$memory$feed_poll_locked <- FALSE, add = TRUE)
    return(list(acquired = TRUE, value = code()))
  }

  pool::poolWithTransaction(store$pool, function(connection) {
    # The lock transaction intentionally waits while other connections save
    # fetched Feeds. Keep its lock alive through network work without changing
    # the timeout on pooled connections after commit or rollback.
    DBI::dbExecute(
      connection,
      "SET LOCAL idle_in_transaction_session_timeout = 0"
    )
    acquired <- isTRUE(DBI::dbGetQuery(
      connection,
      paste(
        "SELECT pg_try_advisory_xact_lock(",
        "hashtext('rill:feed-poll')) AS acquired"
      )
    )$acquired[[1L]])
    if (!acquired) {
      return(list(acquired = FALSE, value = NULL))
    }
    list(acquired = TRUE, value = code())
  })
}

store_list_due_feeds <- function(store, now, interval_minutes) {
  # Feeds are stamped when their check ends and schedulers start a little early
  # or late. Without this allowance an hourly schedule skips every other hour.
  early_minutes <- min(10, interval_minutes / 4)
  if (identical(store$mode, "postgres")) {
    feeds <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT f.*, COALESCE(retry.failures, 0)::integer AS retry_failures FROM feeds f",
        "LEFT JOIN LATERAL (",
        "SELECT COALESCE(min(position) FILTER (WHERE status <> 'failed') - 1, count(*)) AS failures",
        "FROM (SELECT status, row_number() OVER (ORDER BY completed_at DESC, run_id DESC) AS position",
        "FROM (SELECT status, completed_at, run_id FROM feed_poll_outcomes",
        "WHERE feed_id = f.feed_id ORDER BY completed_at DESC, run_id DESC LIMIT 6) recent) ordered",
        ") retry ON f.poll_status = 'failed'",
        "WHERE f.source_kind = 'subscription' AND f.poll_status <> 'gone'",
        "AND EXISTS (",
        "SELECT 1 FROM subscriptions s",
        "JOIN readers r ON r.reader_id = s.reader_id AND r.status = 'active'",
        "WHERE s.feed_id = f.feed_id AND s.status = 'active'",
        ") AND (f.last_polled_at IS NULL OR f.last_polled_at <=",
        "$1::timestamptz - ($2::double precision * interval '1 minute'))",
        "ORDER BY lower(f.title), f.feed_id"
      ),
      params = list(now, interval_minutes - early_minutes)
    )
  } else {
    feeds <- store_list_active_feeds(store)
    feeds <- feeds[!feeds$poll_status %in% "gone", , drop = FALSE]
    outcomes <- store$memory$feed_poll_outcomes
    feeds$retry_failures <- vapply(
      seq_len(nrow(feeds)),
      function(index) {
        if (!identical(feeds$poll_status[[index]], "failed")) {
          return(0L)
        }
        recent <- outcomes[
          outcomes$feed_id == feeds$feed_id[[index]],
          ,
          drop = FALSE
        ]
        recent <- recent[
          order(recent$completed_at, recent$run_id, decreasing = TRUE),
          ,
          drop = FALSE
        ]
        statuses <- utils::head(recent$status, 6L)
        first_success <- match(
          TRUE,
          statuses != "failed",
          nomatch = length(statuses) + 1L
        )
        as.integer(first_success - 1L)
      },
      integer(1)
    )
  }
  last_polled_at <- suppressWarnings(as.POSIXct(
    feeds$last_polled_at,
    tz = "UTC"
  ))
  delay <- ifelse(
    feeds$retry_failures > 0L,
    pmax(interval_minutes, pmin(1440, 60 * 2^(feeds$retry_failures - 1L))),
    interval_minutes
  )
  due_before <- as.POSIXct(now, tz = "UTC") - (delay - early_minutes) * 60
  feeds$retry_failures <- NULL
  feeds[
    is.na(last_polled_at) | last_polled_at <= due_before,
    ,
    drop = FALSE
  ]
}

store_start_feed_poll_run <- function(
  store,
  run_id,
  started_at,
  due_count,
  failure_threshold
) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "INSERT INTO feed_poll_runs (",
        "run_id, started_at, status, due_count, failure_threshold",
        ") VALUES ($1, $2, 'running', $3, $4)"
      ),
      params = list(run_id, started_at, due_count, failure_threshold)
    )
    return(invisible(run_id))
  }
  store$memory$feed_poll_runs <- rbind(
    store$memory$feed_poll_runs,
    data.frame(
      run_id = run_id,
      started_at = started_at,
      completed_at = NA_character_,
      status = "running",
      due_count = as.integer(due_count),
      succeeded_count = 0L,
      failed_count = 0L,
      failure_threshold = as.integer(failure_threshold),
      error_class = NA_character_,
      error_message = NA_character_,
      stringsAsFactors = FALSE
    )
  )
  invisible(run_id)
}

store_record_feed_poll_outcome <- function(
  store,
  outcome,
  started_at,
  completed_at
) {
  gone <- outcome$error_class %in% "httr2_http_410"
  poll_status <- if (gone) "gone" else outcome$status
  if (identical(store$mode, "postgres")) {
    pool::poolWithTransaction(store$pool, function(connection) {
      DBI::dbExecute(
        connection,
        paste(
          "INSERT INTO feed_poll_outcomes (",
          paste(
            "run_id, feed_id, started_at, completed_at, status, added_count,",
            "error_class, error_message"
          ),
          ") SELECT $1, feed_id, $3, $4, $5, $6, $7, $8",
          # The Feed is gone when it was merged into another one.
          "FROM feeds WHERE feed_id = $2"
        ),
        params = list(
          outcome$run_id,
          outcome$feed_id,
          started_at,
          completed_at,
          outcome$status,
          outcome$added_count,
          outcome$error_class,
          outcome$error_message
        )
      )
      DBI::dbExecute(
        connection,
        paste(
          "UPDATE feeds SET poll_status = $2, last_polled_at = $3",
          "WHERE feed_id = $1"
        ),
        params = list(outcome$feed_id, poll_status, completed_at)
      )
    })
    return(invisible(outcome))
  }
  index <- match(outcome$feed_id, store$memory$feeds$feed_id)
  if (is.na(index)) {
    return(invisible(outcome))
  }
  store$memory$feed_poll_outcomes <- rbind(
    store$memory$feed_poll_outcomes,
    data.frame(
      run_id = outcome$run_id,
      feed_id = outcome$feed_id,
      started_at = started_at,
      completed_at = completed_at,
      status = outcome$status,
      added_count = outcome$added_count,
      error_class = outcome$error_class,
      error_message = outcome$error_message,
      stringsAsFactors = FALSE
    )
  )
  store$memory$feeds$poll_status[[index]] <- poll_status
  store$memory$feeds$last_polled_at[[index]] <- completed_at
  invisible(outcome)
}

store_finish_feed_poll_run <- function(
  store,
  run_id,
  status,
  succeeded_count,
  failed_count,
  error_class = NA_character_,
  error_message = NA_character_,
  completed_at = utc_now()
) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "UPDATE feed_poll_runs SET completed_at = $2, status = $3,",
        paste(
          "succeeded_count = $4, failed_count = $5, error_class = $6,",
          "error_message = $7 WHERE run_id = $1"
        )
      ),
      params = list(
        run_id,
        completed_at,
        status,
        succeeded_count,
        failed_count,
        error_class,
        error_message
      )
    )
    return(invisible(run_id))
  }
  index <- match(run_id, store$memory$feed_poll_runs$run_id)
  store$memory$feed_poll_runs$completed_at[[index]] <- completed_at
  store$memory$feed_poll_runs$status[[index]] <- status
  store$memory$feed_poll_runs$succeeded_count[[index]] <- succeeded_count
  store$memory$feed_poll_runs$failed_count[[index]] <- failed_count
  store$memory$feed_poll_runs$error_class[[index]] <- error_class
  store$memory$feed_poll_runs$error_message[[index]] <- error_message
  invisible(run_id)
}

# Backing off looks at a Feed's latest checks, which are never this old.
store_prune_feed_poll_runs <- function(store, now, keep_days = 30L) {
  if (identical(store$mode, "postgres")) {
    return(invisible(DBI::dbExecute(
      store$pool,
      paste(
        "DELETE FROM feed_poll_runs WHERE started_at <",
        "$1::timestamptz - ($2::integer * interval '1 day')"
      ),
      params = list(now, keep_days)
    )))
  }
  runs <- store$memory$feed_poll_runs
  oldest <- as.POSIXct(now, tz = "UTC") - keep_days * 86400
  old <- runs$run_id[as.POSIXct(runs$started_at, tz = "UTC") < oldest]
  outcomes <- store$memory$feed_poll_outcomes
  store$memory$feed_poll_runs <- runs[!runs$run_id %in% old, , drop = FALSE]
  store$memory$feed_poll_outcomes <- outcomes[
    !outcomes$run_id %in% old,
    ,
    drop = FALSE
  ]
  invisible(length(old))
}
