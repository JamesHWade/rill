# Live Agent Runs.
#
# Every agent works inside this process (ADR 0005), so the handle for a run in
# progress lives here, outside any browser session. The ledger records how a
# run ended. It can't say whether anyone is still working on it.

# How long Rill waits for an agent to confirm that it stopped.
agent_run_confirmation_seconds <- function() {
  30
}

agent_run_retry_limit <- function() {
  4L
}

agent_run_retry_delay <- function(attempt) {
  min(0.25 * 4^(attempt - 1L), 15)
}

agent_run_ended <- function(run) {
  run$status %in% c("completed", "failed", "cancelled", "interrupted")
}

live_agent_run <- function(store, reader_id, kind) {
  for (live in as.list(store$live_runs)) {
    if (
      identical(live$run$reader_id, reader_id) &&
        identical(live$run$kind, kind)
    ) {
      return(live)
    }
  }
  NULL
}

# Record a new run and claim it for this process.
store_begin_agent_run <- function(
  store,
  reader_id,
  kind,
  request_key,
  pinned_inputs,
  worker_id,
  wall_time_seconds,
  retry_of_run_id = NULL
) {
  run_id <- rill_id("agent-run", reader_id, request_key)
  attempt <- function(phase, code) {
    tryCatch(code, error = function(error) {
      try(
        store_fail_unstarted_agent_run(
          store,
          reader_id = reader_id,
          run_id = run_id,
          worker_id = worker_id,
          phase = phase,
          terminal_reason = paste0(phase, "_error:", class(error)[[1L]])
        ),
        silent = TRUE
      )
      stop(error)
    })
  }
  attempt(
    "start",
    store_start_agent_run(
      store,
      reader_id = reader_id,
      kind = kind,
      request_key = request_key,
      pinned_inputs = pinned_inputs,
      retry_of_run_id = retry_of_run_id,
      worker_id = worker_id
    )
  )
  started_at <- Sys.time()
  attempt("claim", {
    claimed <- store_claim_agent_run(
      store,
      reader_id = reader_id,
      run_id = run_id,
      worker_id = worker_id,
      started_at = started_at,
      # The lease outlives every way a live run can end, so it only runs out
      # when this process died or lost the database.
      lease_expires_at = started_at +
        wall_time_seconds +
        2 * agent_run_confirmation_seconds()
    )
    if (is.null(claimed)) {
      cli::cli_abort(
        "Rill couldn't start that. Try again.",
        class = "rill_agent_run_claim_failed"
      )
    }
    claimed
  })
}

# What a run amounts to once its agent stops. The Reader's own Stop always
# wins. A limit never discards an answer the agent had already finished.
agent_run_outcome <- function(stop_reason, intent, finished) {
  timed_out <- identical(intent, "wall_time_limit")
  if (!is.null(intent) && !timed_out) {
    return(list(status = "cancelled", reason = intent))
  }
  if (finished) {
    return(list(status = "completed", reason = stop_reason))
  }
  list(status = "failed", reason = if (timed_out) intent else stop_reason)
}

# Watch over one claimed run until it ends, exactly once.
#
# `interrupt(reason)` asks the agent to stop. It returns TRUE when the agent
# will still report back, and FALSE when it isn't working.
#
# The result is an environment with the current `run` and `text`, and:
# * `stop(reason)` asks for an early end. The first reason wins.
# * `finish()` records how the agent ended.
# * `settle(write)` records an ending that `write()` stores and returns.
# * `say(text)` replaces the text so far.
# * `do(activity)` says what the agent is doing. NULL changes nothing, and ""
#   means nothing in particular. `steps` keeps each one in order.
# * `ended()` is TRUE once an ending is chosen, and `cancelled()` once the
#   Reader asked for one.
# * `watch(on_text, on_change, on_activity)` follows the run, and returns a
#   function that stops following it. Leaving never affects the run.
supervise_agent_run <- function(store, run, interrupt, wall_time_seconds) {
  live <- new.env(parent = emptyenv())
  live$run <- run
  live$text <- ""
  live$activity <- ""
  live$steps <- character()
  intent <- NULL
  settled <- FALSE
  timers <- list()
  watchers <- list()
  watcher_count <- 0L

  schedule <- function(name, callback, delay) {
    timers[[name]] <<- later::later(
      function() {
        timers[[name]] <<- NULL
        callback()
        NULL
      },
      delay
    )
  }
  # One closed or broken browser session can't get in the way of the others.
  tell <- function(event, value) {
    for (watcher in watchers) {
      try(watcher[[event]](value), silent = TRUE)
    }
  }

  live$watch <- function(
    on_text = \(text) NULL,
    on_change = \(run) NULL,
    on_activity = \(activity) NULL
  ) {
    watcher_count <<- watcher_count + 1L
    id <- as.character(watcher_count)
    watchers[[id]] <<- list(
      text = on_text,
      change = on_change,
      activity = on_activity
    )
    function() watchers[[id]] <<- NULL
  }

  live$say <- function(text) {
    if (!settled) {
      live$text <- text
      tell("text", text)
    }
    invisible(NULL)
  }

  live$do <- function(activity) {
    if (!settled && !is.null(activity) && activity != live$activity) {
      live$activity <- activity
      if (nzchar(activity)) {
        live$steps <- c(live$steps, activity)
      }
      tell("activity", activity)
    }
    invisible(NULL)
  }

  live$settle <- function(write) {
    if (settled) {
      return(invisible(NULL))
    }
    settled <<- TRUE
    for (cancel in timers) {
      cancel()
    }
    record <- function(attempt) {
      ended <- tryCatch(
        write() %||% store_get_agent_run(store, run$reader_id, run$run_id),
        error = \(error) error
      )
      if (inherits(ended, "error")) {
        telemetry_log(
          "warn",
          "agent_run.settle_failed",
          list(
            "agent.run_kind" = run$kind,
            "error.type" = class(ended)[[1L]],
            attempt = attempt
          )
        )
        if (attempt < agent_run_retry_limit()) {
          later::later(
            \() record(attempt + 1L),
            agent_run_retry_delay(attempt)
          )
          return(NULL)
        }
        # The lease marks the run interrupted in the ledger later on.
        ended <- live$run
        ended$status <- "interrupted"
        ended$terminal_reason <- "not_saved"
      }
      live$run <- ended
      rm(list = run$run_id, envir = store$live_runs)
      tell("change", ended)
      NULL
    }
    record(1L)
    invisible(live$run)
  }

  live$finish <- function(
    stop_reason,
    finished = identical(stop_reason, "complete"),
    usage = list(),
    deputy_run_id = NULL,
    response_text = NULL,
    evidence = NULL
  ) {
    outcome <- agent_run_outcome(stop_reason, intent, finished)
    live$settle(function() {
      store_finish_agent_run(
        store,
        reader_id = run$reader_id,
        run_id = run$run_id,
        worker_id = run$worker_id,
        status = outcome$status,
        usage = usage,
        terminal_reason = outcome$reason,
        deputy_run_id = deputy_run_id,
        response_text = response_text,
        evidence = evidence
      )
    })
  }

  give_up <- function() {
    live$settle(function() {
      store_interrupt_agent_run(
        store,
        reader_id = run$reader_id,
        run_id = run$run_id,
        worker_id = run$worker_id,
        terminal_reason = paste0("interrupt_unconfirmed:", intent)
      )
    })
  }

  ask_agent_to_stop <- function(attempt = 1L) {
    working <- tryCatch(interrupt(intent), error = \(error) NA)
    if (settled) {
      return(NULL)
    }
    if (identical(working, FALSE)) {
      live$finish(intent)
    } else if (isTRUE(working)) {
      schedule("confirm", give_up, agent_run_confirmation_seconds())
    } else if (attempt < agent_run_retry_limit()) {
      schedule(
        "retry",
        \() ask_agent_to_stop(attempt + 1L),
        agent_run_retry_delay(attempt)
      )
    } else {
      give_up()
    }
    NULL
  }

  live$stop <- function(reason) {
    if (settled || !is.null(intent)) {
      return(invisible(FALSE))
    }
    intent <<- reason
    if (!identical(reason, "wall_time_limit")) {
      cancelling <- tryCatch(
        store_request_agent_run_cancel(
          store,
          reader_id = run$reader_id,
          run_id = run$run_id
        ),
        error = \(error) NULL
      )
      if (!is.null(cancelling)) {
        live$run <- cancelling
        tell("change", cancelling)
      }
    }
    ask_agent_to_stop()
    invisible(TRUE)
  }

  live$ended <- \() settled
  live$cancelled <- \() {
    !is.null(intent) && !identical(intent, "wall_time_limit")
  }
  store$live_runs[[run$run_id]] <- live
  schedule("deadline", \() live$stop("wall_time_limit"), wall_time_seconds)
  live
}
