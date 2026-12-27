# The newsletter for one browser session. `selected_id` is the story on screen,
# which covers the page.
newsletter_server <- function(
  input,
  output,
  session,
  config,
  store,
  actor_id,
  session_id,
  selected_id
) {
  tick <- shiny::reactiveVal(0L)
  bump <- function() tick(shiny::isolate(tick()) + 1L)
  on_page <- shiny::reactiveVal(FALSE)
  issue_id <- shiny::reactiveVal(NULL)
  reconsidering <- shiny::reactiveVal(FALSE)
  # What Rill is doing for the next issue, or NULL.
  step <- shiny::reactiveVal(NULL)
  unwatch <- \() NULL
  timezone <- shiny::reactive(normalize_reader_timezone(input$reader_timezone))

  state <- shiny::reactive({
    tick()
    newsletter_page_state(store, actor_id, config, issue_id())
  })

  # The run belongs to the Reader, not to this session, and goes on without it.
  follow <- function(live) {
    unwatch()
    step(if (nzchar(live$text)) live$text else "start")
    unwatch <<- live$watch(
      on_text = rill_session_callback(session, \(text) step(text)),
      on_change = rill_session_callback(session, function(run) {
        if (agent_run_ended(run)) {
          unwatch()
          step(NULL)
          # A new issue takes the place of the one on screen.
          issue_id(NULL)
          bump()
        }
      })
    )
  }

  write <- function() {
    control <- tryCatch(
      write_newsletter_async(
        store,
        actor_id,
        worker_id = session_id,
        destination_check = \() {
          newsletter_destination_state(store, actor_id, config)
        },
        model = config$orientation_model,
        base_url = config$agent_base_url %||% "",
        run_records = config$run_records
      ),
      error = \(error) error
    )
    if (inherits(control, "error")) {
      telemetry_log(
        "warn",
        "newsletter.start_failed",
        list("error.type" = class(control)[[1L]])
      )
      return(control)
    }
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
      follow(control$live)
    }
    bump()
    control
  }

  # Write now if the Reader asked or an edition is due.
  check <- function(asked = FALSE) {
    if (!is.null(step())) {
      return(invisible(NULL))
    }
    live <- live_agent_run(store, actor_id, "newsletter")
    if (!is.null(live)) {
      return(invisible(follow(live)))
    }
    ready <- tryCatch(
      identical(
        newsletter_destination_state(store, actor_id, config)$status,
        "on"
      ) &&
        (asked || Sys.time() >= newsletter_due_at(store, actor_id, timezone())),
      error = \(error) FALSE
    )
    if (ready) {
      started <- write()
      if (asked && inherits(started, "error")) {
        shiny::showNotification(
          "Rill couldn't start the newsletter. Try again.",
          type = "error"
        )
      }
    }
    invisible(NULL)
  }

  if (!isTRUE(config$demo_mode)) {
    # Another session of this Reader may have started an issue, finished one, or
    # changed the choice.
    seen <- NULL
    shiny::observe({
      shiny::invalidateLater(60 * 1000, session)
      shiny::req(input$reader_timezone)
      shiny::isolate({
        latest <- tryCatch(
          list(
            store_list_newsletter_issues(store, actor_id, limit = 1L),
            newsletter_destination_state(store, actor_id, config)$status
          ),
          error = \(error) NULL
        )
        if (!is.null(latest)) {
          if (!is.null(seen) && !identical(latest, seen)) {
            bump()
          }
          seen <<- latest
          check()
        }
      })
    })
  }

  set_enabled <- function(enabled) {
    changed <- tryCatch(
      set_newsletter_enabled(store, actor_id, enabled, config),
      error = function(error) {
        shiny::showNotification(conditionMessage(error), type = "error")
        NULL
      }
    )
    bump()
    !is.null(changed)
  }

  # The page says what will be sent and where, so its button is the
  # confirmation.
  shiny::observeEvent(
    input$newsletter_start,
    {
      if (set_enabled(TRUE)) {
        reconsidering(FALSE)
        state <- newsletter_page_state(store, actor_id, config)
        # Turning it on again doesn't bring the next issue forward.
        check(asked = newsletter_can_ask(state))
      }
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$newsletter_reconsider,
    reconsidering(TRUE),
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$newsletter_write,
    check(asked = newsletter_can_ask(state())),
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$newsletter_disable,
    {
      if (set_enabled(FALSE)) {
        live <- live_agent_run(store, actor_id, "newsletter")
        if (!is.null(live)) {
          live$stop("newsletter_disabled")
        }
        focus_destination_settings(session, "newsletter")
      }
    },
    ignoreInit = TRUE
  )

  # The browser says when an issue comes on screen. It can also finish behind the
  # queue on a phone, or in a background tab. If this can't be saved, the next
  # time it comes on screen tries again.
  shiny::observeEvent(
    input$newsletter_issue_shown,
    {
      issue <- state()$issue
      if (
        !identical(issue$issue_id, input$newsletter_issue_shown) ||
          !is.null(issue$opened_at)
      ) {
        return()
      }
      tryCatch(
        {
          store_open_newsletter_issue(store, actor_id, issue$issue_id)
          bump()
        },
        error = \(error) {
          telemetry_log(
            "warn",
            "newsletter.open_failed",
            list("error.type" = class(error)[[1L]])
          )
        }
      )
    },
    ignoreInit = TRUE
  )

  output$newsletter_badge <- shiny::renderUI({
    issues <- state()$issues
    if (length(issues) && is.null(issues[[1L]]$opened_at)) {
      shiny::tagList(
        shiny::tags$span(class = "newsletter-badge"),
        shiny::tags$span(class = "visually-hidden", "New issue")
      )
    }
  })
  shiny::outputOptions(output, "newsletter_badge", suspendWhenHidden = FALSE)

  output$newsletter_destination_settings <- shiny::renderUI({
    newsletter_destination_settings_ui(state()$destination)
  })

  list(
    on_page = on_page,
    # Coming back from a story keeps the issue it was in.
    show = function(issue = NULL) {
      if (store_scalar_string(issue)) {
        issue_id(issue)
      }
      reconsidering(FALSE)
      on_page(TRUE)
    },
    hide = function() {
      issue_id(NULL)
      on_page(FALSE)
    },
    ui = function() {
      state <- state()
      entry_ids <- vapply(
        state$issue$sources %||% list(),
        \(source) source$entry_id %||% "",
        ""
      )
      newsletter_ui(
        state,
        step = step(),
        available = newsletter_available_entries(store, actor_id, entry_ids),
        timezone = timezone(),
        next_at = if (
          identical(state$destination$status, "on") && length(state$issues)
        ) {
          newsletter_due_at(store, actor_id, timezone())
        },
        reconsidering = reconsidering()
      )
    },
    close = \() unwatch()
  )
}

# The copy an issue was written from, when the Reader would otherwise see
# another one. The Reader must still have access to it.
newsletter_pinned_copy <- function(store, reader_id, entry_id, document_id) {
  recorded <- if (store_scalar_string(document_id)) {
    store_get_document_by_id(store, reader_id, document_id)
  }
  entry <- store_get_entry(store, reader_id, entry_id)
  if (is.null(entry) || !identical(recorded$entry_id, entry_id)) {
    return(NULL)
  }
  current <- reading_document(store, reader_id, entry)
  if (!identical(current$document_id, document_id)) document_id
}

# Which of these stories the Reader can still open in Rill.
newsletter_available_entries <- function(store, reader_id, entry_ids) {
  entry_ids <- unique(entry_ids[nzchar(entry_ids)])
  if (!length(entry_ids)) {
    return(character())
  }
  store_list_entries(
    store,
    reader_id,
    view = "all",
    limit = length(entry_ids),
    include_content = FALSE,
    entry_ids = entry_ids
  )$entry_id
}
