feed_search_server <- function(
  input,
  session,
  store,
  actor_id,
  status_kind,
  status_text,
  record_event,
  bump_refresh
) {
  job <- NULL
  # What the Reader typed stays until its Feed is added, so that the dialog can
  # show it again. `status` is "idle", "looking", or "choosing".
  typed <- shiny::reactiveVal("")
  added <- shiny::reactiveVal(NULL)
  search <- shiny::reactiveVal(list(status = "idle"))

  session$output$feed_search <- shiny::renderUI(feed_search_ui(search()))
  # One notice at a time, so an old problem never outlasts a new search.
  notice_id <- "feed-search-notice"
  notify <- function(type) {
    shiny::showNotification(
      status_text(),
      id = notice_id,
      type = type,
      duration = 8
    )
  }
  dialog_open <- function() {
    isFALSE(shiny::isolate(session$clientData$output_feed_search_hidden))
  }
  shiny::observe({
    input$manage_feeds
    bslib::update_task_button(
      "add_feed",
      state = if (identical(search()$status, "looking")) "busy" else "ready",
      session = session
    )
  })

  mark_address <- function(problem = NULL) {
    session$sendCustomMessage(
      "rill-input-validity",
      list(
        id = "new_feed_url",
        invalid = !is.null(problem),
        message = problem
      )
    )
  }

  fail <- function(error) {
    telemetry_log(
      "warn",
      "feed.add_failed",
      list("error.type" = class(error)[[1L]])
    )
    search(list(status = "idle"))
    status_kind("error")
    status_text(conditionMessage(error))
    mark_address(conditionMessage(error))
    notify("error")
  }

  finish <- function(found) {
    if (inherits(found, "rill_feed_choice")) {
      search(list(status = "choosing", feeds = found$feeds))
      status_kind("info")
      if (dialog_open()) {
        status_text("Choose which of the site's feeds to add.")
      } else {
        status_text(paste(
          typed(),
          "offers several feeds. Choose one in Manage feeds."
        ))
        notify("default")
      }
      return(NULL)
    }
    if (inherits(found, "error")) {
      return(fail(found))
    }
    search(list(status = "idle"))
    if (identical(trimws(input$new_feed_url %||% ""), typed())) {
      shiny::updateTextInput(session, "new_feed_url", value = "")
    }
    added(typed())
    typed("")
    status_kind("success")
    status_text(paste(
      "Added",
      found$feed$title,
      "\u00b7",
      found$added,
      if (identical(as.integer(found$added), 1L)) "story" else "stories"
    ))
    notify("message")
    record_event(
      "feed_added",
      surface = "sidebar",
      payload = list(feed_id = found$feed$feed_id)
    )
    bump_refresh(feeds_changed = TRUE)
  }

  # The Reader asked for this Feed, so it's added even if they have left.
  poll <- function(current) {
    if (!identical(current, job)) {
      return(NULL)
    }
    found <- tryCatch(poll_feed_search(job), error = identity)
    if (is.null(found)) {
      shiny::withReactiveDomain(
        NULL,
        later::later(\() poll(current), 0.25)
      )
      return(NULL)
    }
    job <<- NULL
    if (!inherits(found, "error")) {
      found <- tryCatch(
        add_found_feed(store, actor_id, found),
        error = identity
      )
    }
    if (!session$isClosed()) {
      shiny::withReactiveDomain(session, shiny::isolate(finish(found)))
    }
    NULL
  }

  look <- function(address) {
    started <- tryCatch(start_feed_search(address), error = identity)
    if (inherits(started, "error")) {
      return(fail(started))
    }
    job <<- started
    shiny::removeNotification(notice_id)
    search(list(status = "looking", address = address))
    shiny::withReactiveDomain(NULL, later::later(\() poll(started), 0.25))
    NULL
  }

  shiny::observeEvent(
    input$add_feed,
    {
      shiny::req(is.null(job))
      address <- trimws(input$new_feed_url %||% "")
      if (!nzchar(address)) {
        status_kind("error")
        status_text("Enter a feed or website URL.")
        mark_address(status_text())
        notify("warning")
        return()
      }
      mark_address()
      typed(address)
      look(address)
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$add_feed_choice,
    {
      shiny::req(is.null(job))
      look(input$add_feed_choice)
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$cancel_feed_search,
    {
      shiny::req(job)
      close_feed_search(job)
      job <<- NULL
      search(list(status = "idle"))
      status_kind("info")
      status_text(paste("Stopped looking for a feed at", typed()))
    },
    ignoreInit = TRUE
  )

  # For a site Rill suggested. The address field shows what it's looking for.
  look_for <- function(address) {
    if (!is.null(job)) {
      status_kind("info")
      status_text(paste("Rill is still looking for a feed at", typed()))
      return(notify("default"))
    }
    shiny::updateTextInput(session, "new_feed_url", value = address)
    mark_address()
    typed(address)
    look(address)
  }

  list(typed = typed, look = look_for, added = added)
}
