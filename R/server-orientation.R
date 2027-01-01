orientation_server <- function(
  input,
  session,
  config,
  store,
  actor_id,
  session_id,
  selected_id,
  refresh_tick,
  library_state_tick,
  bump_refresh
) {
  orientation_preparing <- shiny::reactiveVal(FALSE)
  orientation_failure <- shiny::reactiveVal(NULL)
  orientation_destination_tick <- shiny::reactiveVal(0L)
  orientation_destination_poll_token <- NULL
  orientation_poll_token <- NULL
  next_check <- shiny::reactiveVal(NULL)
  unwatch <- \() NULL
  # The Reader just turned Orientation on, so don't make them wait.
  reader_asked <- FALSE

  shiny::observe({
    shiny::req(next_check())
    wait <- as.numeric(difftime(next_check(), Sys.time(), units = "secs"))
    if (wait > 0) {
      return(shiny::invalidateLater(ceiling(wait * 1000), session))
    }
    next_check(NULL)
    bump_refresh()
  })

  orientation_destination_status <- shiny::reactive({
    orientation_destination_tick()
    state <- orientation_destination_state(store, actor_id, config)
    orientation_destination_poll_token <<-
      orientation_destination_state_token(state)
    state
  })

  orientation_display_failure <- shiny::reactive({
    if (isTRUE(orientation_destination_status()$enabled)) {
      orientation_failure()
    }
  })

  focus_orientation_destination <- function() {
    focus_destination_settings(session, "orientation")
  }

  cancel_active_orientation <- function() {
    live <- live_agent_run(store, actor_id, "orientation")
    if (!is.null(live)) {
      live$stop("orientation_disabled")
    }
  }

  shiny::observe({
    shiny::invalidateLater(rill_session_poll_interval_ms, session)
    state <- tryCatch(
      orientation_destination_state(store, actor_id, config),
      error = \(error) NULL
    )
    if (is.null(state)) {
      return()
    }
    token <- orientation_destination_state_token(state)
    previous <- orientation_destination_poll_token
    orientation_destination_poll_token <<- token
    if (!is.null(previous) && !identical(token, previous)) {
      if (!isTRUE(state$enabled)) {
        cancel_active_orientation()
      }
      orientation_destination_tick(
        shiny::isolate(orientation_destination_tick()) + 1L
      )
      bump_refresh()
    }
  })

  orientation_state <- shiny::reactive({
    refresh_tick()
    library_state_tick()
    polled <- store_orientation_polled_state(store, actor_id)
    orientation_poll_token <<- polled$token
    polled$state
  })

  shiny::observe({
    shiny::invalidateLater(rill_session_poll_interval_ms, session)
    token <- tryCatch(
      store_orientation_poll_token(store, actor_id),
      error = \(error) NULL
    )
    if (is.null(token)) {
      return()
    }
    previous <- orientation_poll_token
    orientation_poll_token <<- token
    if (!is.null(previous) && !identical(token, previous)) {
      bump_refresh()
    }
  })

  # Another session of the same Reader may have started this run, and it
  # finishes even when every session has gone.
  follow_orientation <- function(live) {
    unwatch()
    orientation_preparing(TRUE)
    orientation_failure(NULL)
    unwatch <<- live$watch(
      on_change = rill_session_callback(session, function(run) {
        if (!agent_run_ended(run)) {
          return(NULL)
        }
        unwatch()
        orientation_preparing(FALSE)
        if (run$status %in% c("failed", "interrupted")) {
          orientation_failure(live$error %||% orientation_failure_message(run))
        }
        bump_refresh()
      })
    )
  }

  start_orientation_maintenance <- function(
    retry_id = orientation_automatic_retry_id(),
    asked = reader_asked,
    requested = FALSE
  ) {
    destination <- tryCatch(
      orientation_destination_state(store, actor_id, config),
      error = \(error) NULL
    )
    if (
      is.null(destination) ||
        !isTRUE(destination$enabled) ||
        orientation_preparing()
    ) {
      return(invisible(NULL))
    }
    live <- live_agent_run(store, actor_id, "orientation")
    if (!is.null(live)) {
      return(invisible(follow_orientation(live)))
    }
    prepared <- tryCatch(
      prepare_orientation_documents(store, actor_id),
      error = \(error) error
    )
    if (inherits(prepared, "error")) {
      orientation_failure(prepared)
      telemetry_log(
        "warn",
        "orientation.preparation_failed",
        list("error.type" = class(prepared)[[1L]])
      )
      return(invisible(NULL))
    }
    state <- orientation_status(store, actor_id)
    if (!state$due && !(requested && length(state$candidates))) {
      orientation_failure(NULL)
      if (!is.null(state$held_until)) {
        next_check(state$held_until)
      }
      return(invisible(NULL))
    }
    wait <- if (asked) 0 else orientation_cooldown(store, actor_id)
    if (wait > 0) {
      latest <- store_get_latest_agent_run(store, actor_id, "orientation")
      if (
        identical(latest$status, "failed") && is.null(orientation_failure())
      ) {
        orientation_failure(orientation_failure_message(latest))
      }
      next_check(Sys.time() + wait)
      return(invisible(NULL))
    }
    reader_asked <<- FALSE

    orientation_failure(NULL)
    span <- telemetry_start(
      "orientation.maintain",
      list(
        "orientation.candidate_count" = state$boundary$candidate_count,
        "orientation.explicit_retry" = !identical(
          retry_id,
          orientation_automatic_retry_id()
        )
      )
    )
    finish_trace <- telemetry_finalizer(span)
    diagnostics <- orientation_diagnostics()
    control <- tryCatch(
      maintain_orientation_async(
        store = store,
        reader_id = actor_id,
        worker_id = session_id,
        model = config$orientation_model,
        base_url = config$agent_base_url %||% "",
        destination_check = \() {
          orientation_destination_state(store, actor_id, config)
        },
        retry_id = retry_id,
        requested = requested,
        asked = asked,
        diagnostics = diagnostics,
        run_records = config$run_records
      ),
      error = \(error) error
    )
    if (inherits(control, "error")) {
      orientation_failure(diagnostics$error() %||% control)
      finish_trace(
        "error",
        c(
          list("orientation.outcome" = "start_failed"),
          diagnostics$attributes(control)
        )
      )
      telemetry_log(
        "warn",
        "orientation.start_failed",
        diagnostics$attributes(control)
      )
      return(invisible(NULL))
    }
    if (is.null(control$promise)) {
      if (control$status %in% c("failed", "cancelled", "interrupted")) {
        orientation_failure(orientation_failure_message(control$run))
      } else if (identical(control$status, "busy")) {
        next_check(Sys.time() + 60)
      }
      finish_trace(
        attributes = list(
          "orientation.outcome" = control$status,
          "orientation.execution_started" = FALSE
        )
      )
      return(invisible(control))
    }

    follow_orientation(control$live)
    promises::then(control$promise, function(ended) {
      failed <- !is.null(ended$error)
      if (failed) {
        telemetry_log(
          "warn",
          "orientation.maintenance_failed",
          diagnostics$attributes(ended$error)
        )
      }
      finish_trace(
        status = if (failed) "error" else "ok",
        attributes = c(
          list(
            "orientation.outcome" = if (is.null(ended$orientation)) {
              ended$run$status
            } else {
              "published"
            },
            "orientation.execution_started" = TRUE,
            "orientation.card_count" = if (!is.null(ended$orientation)) {
              length(ended$orientation$cards)
            }
          ),
          diagnostics$attributes(ended$error)
        )
      )
      NULL
    })
    invisible(control)
  }

  ask_for_orientation <- function(requested = FALSE) {
    start_orientation_maintenance(
      retry_id = rill_id(
        "orientation-reader-retry",
        session_id,
        utc_now(),
        stats::runif(1)
      ),
      asked = TRUE,
      requested = requested
    )
  }
  retry_orientation <- function() {
    if (!is.null(orientation_failure())) {
      # A failed Look again has nothing new to be due for.
      ask_for_orientation(requested = TRUE)
    }
  }
  shiny::observeEvent(
    input$look_again,
    ask_for_orientation(requested = TRUE),
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$retry_orientation,
    retry_orientation(),
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$retry_orientation_queue,
    retry_orientation(),
    ignoreInit = TRUE
  )

  # Returns whether the page has something else to show now.
  show_waiting <- function(revision_id) {
    shown <- tryCatch(
      store_show_waiting_orientation(store, actor_id, revision_id),
      error = function(error) {
        shiny::showNotification(
          "Rill couldn't show the new picks. Try Look again.",
          type = "warning"
        )
        telemetry_log(
          "warn",
          "orientation.waiting_failed",
          list("error.type" = class(error)[[1L]])
        )
        NULL
      }
    )
    if (!is.null(shown)) {
      bump_refresh()
    }
    !is.null(shown)
  }
  shiny::observeEvent(
    input$show_new_picks,
    show_waiting(as.character(input$show_new_picks$revision_id)),
    ignoreInit = TRUE
  )

  if (!isTRUE(config$demo_mode)) {
    shiny::observe({
      orientation_set_in_use(
        store,
        actor_id,
        session_id,
        isTRUE(input$orientation_in_use)
      )
      if (!is.null(selected_id())) {
        return()
      }
      destination <- orientation_destination_status()
      state <- orientation_state()
      # Nothing changes under a Reader who is on the page, unless they just turned
      # Orientation on. Rill catches up once they have left it.
      if (orientation_in_use(store, actor_id) && !reader_asked) {
        return()
      }
      waiting <- state$orientation$waiting
      if (
        !is.null(waiting) &&
          is.null(state$held_until) &&
          shiny::isolate(show_waiting(waiting$revision_id))
      ) {
        return()
      }
      if (isTRUE(destination$enabled)) {
        shiny::isolate(start_orientation_maintenance())
      }
    })
  }

  shiny::observeEvent(
    input$orientation_enable,
    {
      state <- shiny::isolate(orientation_destination_status())
      if (!isTRUE(state$available)) {
        shiny::showNotification(
          "Orientation is off for this installation.",
          type = "warning"
        )
        return()
      }
      if (isTRUE(state$needs_configuration)) {
        message <- if (isTRUE(state$needs_endpoint_configuration)) {
          paste(
            "Set RILL_AGENT_BASE_URL to the model's endpoint before turning",
            "on Orientation."
          )
        } else {
          paste(
            "Set RILL_AGENT_POLICY_URL to the provider's data policy before",
            "turning on Orientation."
          )
        }
        shiny::showNotification(
          message,
          type = "warning"
        )
        return()
      }
      if (isTRUE(state$needs_confirmation)) {
        shiny::showModal(orientation_destination_confirmation_ui(state))
        return()
      }
      set_orientation_enabled(
        store,
        actor_id,
        enabled = TRUE,
        config = config
      )
      reader_asked <<- TRUE
      orientation_destination_tick(orientation_destination_tick() + 1L)
      bump_refresh()
      focus_orientation_destination()
    },
    ignoreInit = TRUE
  )

  confirm_orientation <- function() {
    confirmed <- tryCatch(
      confirm_orientation_destination(store, actor_id, config),
      error = function(error) {
        shiny::showNotification(
          conditionMessage(error),
          type = "error",
          duration = 8
        )
        NULL
      }
    )
    if (is.null(confirmed)) {
      return(FALSE)
    }
    orientation_destination_tick(orientation_destination_tick() + 1L)
    reader_asked <<- TRUE
    bump_refresh()
    TRUE
  }

  shiny::observeEvent(
    input$orientation_confirm,
    {
      if (confirm_orientation()) {
        shiny::removeModal()
        focus_orientation_destination()
      }
    },
    ignoreInit = TRUE
  )

  # The Orientation page says everything the dialog does, so its button is the
  # confirmation.
  shiny::observeEvent(
    input$orientation_start,
    confirm_orientation(),
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$orientation_disable,
    {
      set_orientation_enabled(
        store,
        actor_id,
        enabled = FALSE,
        config = config
      )
      orientation_destination_tick(orientation_destination_tick() + 1L)
      cancel_active_orientation()
      bump_refresh()
      focus_orientation_destination()
    },
    ignoreInit = TRUE
  )

  list(
    state = orientation_state,
    destination = orientation_destination_status,
    preparing = orientation_preparing,
    display_failure = orientation_display_failure,
    failure = orientation_failure,
    close = function() {
      unwatch()
      orientation_set_in_use(store, actor_id, session_id, FALSE)
    }
  )
}
