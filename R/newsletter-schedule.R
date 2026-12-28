# When the next issue is due, and what starts it. Where Rill runs all the time,
# nobody needs to have it open. See ADR 0019.

# Rill that runs all the time keeps its own computer's time.
newsletter_timezone <- function(config, reader_timezone = "UTC") {
  normalize_reader_timezone(
    if (isTRUE(config$always_on)) Sys.timezone() else reader_timezone
  )
}

# The last Sunday at 5 in the morning, or the one some weeks after it.
newsletter_edition <- function(time, timezone, weeks = 0L) {
  # R warns when it compares times with different zones.
  time <- .POSIXct(as.numeric(time), tz = timezone)
  local <- as.POSIXlt(time)
  at <- \(day) as.POSIXct(paste(day, "05:00:00"), tz = timezone)
  sunday <- as.Date(local) - local$wday
  if (at(sunday) > time) {
    sunday <- sunday - 7
  }
  at(sunday + 7 * weeks)
}

# When Rill should next write without being asked: on a Sunday, but never within
# three days of the last issue. A run that failed is tried again six hours later.
# After three, or when signing in is what's missing, it waits for the next Sunday.
newsletter_due_at <- function(
  store,
  reader_id,
  timezone = Sys.timezone(),
  now = Sys.time()
) {
  latest <- store_list_newsletter_issues(store, reader_id, limit = 1L)
  due <- if (length(latest)) {
    rested <- latest[[1L]]$written_at + 3 * 86400
    newsletter_edition(rested, timezone, weeks = 1L)
  } else {
    .POSIXct(0, tz = timezone)
  }
  if (due > now) {
    return(due)
  }
  edition <- newsletter_edition(now, timezone)
  failed <- store_list_newsletter_failures(store, reader_id, max(due, edition))
  if (!length(failed)) {
    return(due)
  }
  if (length(failed) >= 3L || newsletter_signed_out(failed[[1L]])) {
    return(newsletter_edition(now, timezone, weeks = 1L))
  }
  last <- failed[[1L]]
  ended_at <- as.POSIXct(last$terminal_at %||% last$requested_at, tz = "UTC")
  .POSIXct(as.numeric(ended_at) + 6 * 3600, tz = timezone)
}

newsletter_signed_out <- function(run) {
  reasons <- c(
    "httr2_http_401",
    "rill_chatgpt_plan_not_allowed",
    "rill_chatgpt_signed_out"
  )
  sub("^.*:", "", run$terminal_reason %||% "") %in% reasons
}

# Nobody is reading, so Rill stops writing until they come back.
newsletter_unopened <- function(store, reader_id) {
  issues <- store_list_newsletter_issues(store, reader_id)
  written <- Filter(\(issue) is.null(issue$skipped), issues)
  latest <- utils::head(written, 2L)
  length(latest) == 2L &&
    all(vapply(latest, \(issue) is.null(issue$opened_at), logical(1)))
}

# The runs since then that failed, newest first.
store_list_newsletter_failures <- function(store, reader_id, since) {
  if (identical(store$mode, "postgres")) {
    return(agent_runs_from_rows(DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT * FROM agent_run_outputs",
        "WHERE reader_id = $1 AND kind = 'newsletter'",
        "AND status IN ('failed', 'interrupted') AND requested_at >= $2",
        "ORDER BY requested_at DESC"
      ),
      params = list(reader_id, since)
    )))
  }
  requested_at <- \(run) as.numeric(as.POSIXct(run$requested_at, tz = "UTC"))
  failed <- unname(Filter(
    function(run) {
      identical(run$reader_id, reader_id) &&
        identical(run$kind, "newsletter") &&
        run$status %in% c("failed", "interrupted") &&
        requested_at(run) >= as.numeric(since)
    },
    memory_run_outputs(store)
  ))
  failed[order(vapply(failed, requested_at, numeric(1)), decreasing = TRUE)]
}

store_list_newsletter_readers <- function(store) {
  if (identical(store$mode, "postgres")) {
    return(
      DBI::dbGetQuery(
        store$pool,
        paste(
          "SELECT reader_id FROM data_destination_settings",
          "WHERE purpose = 'newsletter' AND enabled ORDER BY reader_id"
        )
      )$reader_id
    )
  }
  settings <- store$memory$data_destination_settings$newsletter
  names(Filter(\(setting) isTRUE(setting$enabled), settings))
}

# Whether Rill has finished checking the feeds since then. Some feeds always
# fail, so a check needs only one that worked. One that was cut off says so in
# `error_class`, and gets the time of the next check as its end.
store_checked_feeds_since <- function(store, since) {
  if (identical(store$mode, "postgres")) {
    return(
      DBI::dbGetQuery(
        store$pool,
        paste(
          "SELECT EXISTS (SELECT 1 FROM feed_poll_runs",
          "WHERE completed_at >= $1 AND error_class IS NULL",
          "AND (succeeded_count > 0 OR due_count = 0)) AS checked"
        ),
        params = list(since)
      )$checked
    )
  }
  runs <- store$memory$feed_poll_runs
  completed_at <- as.numeric(as.POSIXct(runs$completed_at, tz = "UTC"))
  any(
    completed_at >= as.numeric(since) &
      is.na(runs$error_class) &
      (runs$succeeded_count > 0L | runs$due_count == 0L),
    na.rm = TRUE
  )
}

# Start -----------------------------------------------------------------------

newsletter_start_error <- function(error) {
  telemetry_log(
    "warn",
    "newsletter.start_failed",
    list("error.type" = class(error)[[1L]])
  )
  list(status = "error")
}

# Returns what `write_newsletter_async()` does, or a `status` of "error".
start_newsletter <- function(
  store,
  reader_id,
  worker_id,
  config,
  now = Sys.time()
) {
  control <- tryCatch(
    write_newsletter_async(
      store,
      reader_id,
      worker_id = worker_id,
      destination_check = \() {
        newsletter_destination_state(store, reader_id, config)
      },
      model = config$orientation_model,
      base_url = config$agent_base_url %||% "",
      run_records = config$run_records,
      now = now
    ),
    error = newsletter_start_error
  )
  if (identical(control$status, "running")) {
    span <- telemetry_start("newsletter.write")
    finish_trace <- telemetry_finalizer(span)
    promises::then(control$promise, function(ended) {
      failed <- !is.null(ended$error)
      finish_trace(
        if (failed) "error" else "ok",
        list(
          "newsletter.outcome" = ended$run$status,
          "newsletter.reason" = ended$run$terminal_reason
        )
      )
      NULL
    })
  }
  control
}

# Start an issue if one is due. Otherwise the `status` says why not: "off",
# "early" with `due_at`, "unopened", "waiting" for the feeds, or "error".
# `returning` means that the Reader has just opened Rill.
start_due_newsletter <- function(
  store,
  reader_id,
  worker_id,
  config,
  timezone = newsletter_timezone(config),
  returning = FALSE,
  now = Sys.time()
) {
  tryCatch(
    {
      state <- newsletter_destination_state(store, reader_id, config)
      if (!identical(state$status, "on")) {
        return(list(status = "off"))
      }
      due_at <- newsletter_due_at(store, reader_id, timezone, now)
      if (now < due_at) {
        return(list(status = "early", due_at = due_at))
      }
      if (isTRUE(config$always_on)) {
        if (!returning && newsletter_unopened(store, reader_id)) {
          return(list(status = "unopened"))
        }
        # A computer that was asleep on Sunday morning first collects the
        # stories, even if the issue was due weeks ago.
        since <- max(due_at, newsletter_edition(now, timezone))
        if (!store_checked_feeds_since(store, since)) {
          return(list(status = "waiting"))
        }
      }
      start_newsletter(store, reader_id, worker_id, config, now)
    },
    error = newsletter_start_error
  )
}

# Start what is due for every Reader. Returns when to look again.
start_due_newsletters <- function(store, config, worker_id, now = Sys.time()) {
  again <- now + 3600
  for (reader_id in store_list_newsletter_readers(store)) {
    if (!identical(store_resolve_reader(store, reader_id)$status, "active")) {
      next
    }
    started <- start_due_newsletter(
      store,
      reader_id,
      worker_id,
      config,
      now = now
    )
    again <- switch(
      started$status,
      early = min(again, started$due_at),
      waiting = min(again, now + 300),
      again
    )
  }
  again
}

# Look for due issues for as long as Rill runs. The timer checks the clock every
# minute, because a timer set for hours ahead can be late after the computer
# sleeps. It leaves the database alone until there's something to look for.
schedule_newsletters <- function(store, config, every = 60) {
  if (isTRUE(config$demo_mode) || !isTRUE(config$always_on)) {
    return(\() NULL)
  }
  worker_id <- rill_id("newsletter-schedule", Sys.getpid(), Sys.time())
  again <- Sys.time()
  cancel <- NULL
  look <- function() {
    cancel <<- later::later(look, every)
    now <- Sys.time()
    if (now < again) {
      return(invisible(NULL))
    }
    again <<- tryCatch(
      start_due_newsletters(store, config, worker_id, now),
      error = function(error) {
        telemetry_log(
          "warn",
          "newsletter.schedule_failed",
          list("error.type" = class(error)[[1L]])
        )
        now + 3600
      }
    )
    invisible(NULL)
  }
  cancel <- later::later(look, every)
  \() cancel()
}
