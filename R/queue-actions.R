queue_read_timestamp <- function() {
  format(Sys.time(), "%Y-%m-%d %H:%M:%OS6 UTC", tz = "UTC")
}

store_queue_mark_read <- function(store, reader_id, entry_id) {
  marked_at <- queue_read_timestamp()
  if (identical(store$mode, "postgres")) {
    result <- DBI::dbGetQuery(
      store$pool,
      paste(
        "WITH authorized AS (",
        library_entry_sql(),
        "),",
        "changed AS (INSERT INTO entry_state",
        "(reader_id, entry_id, feed_id, read_at, read_reason)",
        "SELECT $1, entry_id, feed_id, $3, 'manual_queue' FROM authorized",
        "ON CONFLICT (reader_id, entry_id) DO UPDATE SET",
        "read_at = EXCLUDED.read_at, read_reason = EXCLUDED.read_reason",
        "WHERE entry_state.read_at IS NULL",
        "RETURNING read_at::text AS read_at,",
        "last_opened_at::text AS last_opened_at)",
        "SELECT EXISTS (SELECT 1 FROM authorized) AS authorized,",
        "EXISTS (SELECT 1 FROM changed) AS changed,",
        "(SELECT read_at FROM changed) AS read_at,",
        "(SELECT last_opened_at FROM changed) AS last_opened_at"
      ),
      params = list(reader_id, entry_id, marked_at)
    )
    if (!isTRUE(result$authorized[[1L]])) {
      store_abort_entry_forbidden()
    }
    if (!isTRUE(result$changed[[1L]])) {
      return(NULL)
    }
    return(list(
      entry_id = entry_id,
      read_at = result$read_at[[1L]],
      last_opened_at = result$last_opened_at[[1L]]
    ))
  }
  feed_id <- store_entry_feed_for_reader(store, reader_id, entry_id)
  index <- memory_state_index(store, reader_id, entry_id, feed_id)
  if (!is.na(store$memory$state$read_at[[index]])) {
    return(NULL)
  }
  store$memory$state$read_at[[index]] <- marked_at
  store$memory$state$read_reason[[index]] <- "manual_queue"
  list(
    entry_id = entry_id,
    read_at = marked_at,
    last_opened_at = store$memory$state$last_opened_at[[index]]
  )
}

store_queue_undo_read <- function(store, reader_id, receipt) {
  if (identical(store$mode, "postgres")) {
    result <- DBI::dbGetQuery(
      store$pool,
      paste(
        "WITH authorized AS (",
        library_entry_sql(),
        "),",
        "changed AS (UPDATE entry_state state SET read_at = NULL,",
        "read_reason = NULL FROM authorized",
        "WHERE state.reader_id = $1 AND state.entry_id = authorized.entry_id",
        "AND state.read_reason = 'manual_queue' AND state.read_at = $3",
        "AND state.last_opened_at IS NOT DISTINCT FROM $4::timestamptz",
        "RETURNING state.entry_id)",
        "SELECT EXISTS (SELECT 1 FROM authorized) AS authorized,",
        "EXISTS (SELECT 1 FROM changed) AS changed"
      ),
      params = list(
        reader_id,
        receipt$entry_id,
        receipt$read_at,
        receipt$last_opened_at
      )
    )
    if (!isTRUE(result$authorized[[1L]])) {
      store_abort_entry_forbidden()
    }
    return(isTRUE(result$changed[[1L]]))
  }
  feed_id <- store_entry_feed_for_reader(store, reader_id, receipt$entry_id)
  index <- memory_state_index(store, reader_id, receipt$entry_id, feed_id)
  state <- store$memory$state[index, , drop = FALSE]
  if (
    !identical(state$read_reason[[1L]], "manual_queue") ||
      !identical(state$read_at[[1L]], receipt$read_at) ||
      !identical(state$last_opened_at[[1L]], receipt$last_opened_at)
  ) {
    return(FALSE)
  }
  store$memory$state$read_at[[index]] <- NA_character_
  store$memory$state$read_reason[[index]] <- NA_character_
  TRUE
}

reader_queue_server <- function(
  store,
  reader_id,
  refresh,
  record_event,
  session = shiny::getDefaultReactiveDomain(),
  telemetry_enabled = FALSE,
  report_save_failure = FALSE
) {
  input <- session$input
  receipts <- list()
  completed <- list()
  action_traces <- list()
  begin_action <- function(request, action) {
    timing <- view_telemetry(
      telemetry_enabled,
      "queue.action",
      "queue_action",
      "visible_ms"
    )
    timing$begin(request$telemetry_id, action)
    id <- timing$id()
    if (!is.null(id)) {
      if (!is.null(action_traces[[id]])) {
        action_traces[[id]]$finish("superseded")
      }
      action_traces[[id]] <<- timing
      if (length(action_traces) > 20L) {
        action_traces[[1L]]$finish("superseded")
        action_traces[[1L]] <<- NULL
      }
    }
    timing
  }
  reply <- function(result, timing) {
    timing$annotate(list("queue_action.ok" = isTRUE(result$ok)))
    if (!is.null(timing$id())) {
      result$telemetry_id <- timing$id()
    }
    session$onFlushed(
      function() {
        timing$flushed(timing$id())
        session$sendCustomMessage("rill-queue-action-result", result)
      },
      once = TRUE
    )
  }
  # `undo` takes back a change and returns a message with whether it did.
  keep_receipt <- function(id, undo, entry_id = NULL) {
    receipts[[id]] <<- list(undo = undo, entry_id = entry_id)
    receipts <<- utils::tail(receipts, 20L)
  }
  undo_mark_read <- function(receipt) {
    undone <- store_queue_undo_read(store, reader_id, receipt)
    if (undone) {
      record_event(
        "read_state_changed",
        receipt$entry_id,
        surface = "story_list",
        payload = list(read = FALSE, reason = "undo_queue")
      )
    }
    refresh(receipt$entry_id)
    list(
      ok = undone,
      message = if (undone) {
        "Marked unread"
      } else {
        "This story changed since that action. Its current state was kept."
      }
    )
  }
  shiny::observeEvent(input$queue_action_visible, {
    report <- input$queue_action_visible
    if (!is.list(report) || !store_scalar_string(report$id)) {
      return()
    }
    timing <- action_traces[[report$id]]
    if (is.null(timing)) {
      return()
    }
    if (
      isTRUE(timing$complete(report$id, report$elapsed_ms, report$dom_ready_ms))
    ) {
      action_traces[[report$id]] <<- NULL
    }
  })
  session$onSessionEnded(function() {
    lapply(action_traces, \(timing) timing$finish("disconnected"))
    action_traces <<- list()
  })
  shiny::observeEvent(
    input$queue_action,
    {
      request <- input$queue_action
      if (
        !is.list(request) ||
          !store_scalar_string(request$id) ||
          nchar(request$id) > 100L ||
          !store_scalar_string(request$entry_id) ||
          !store_scalar_string(request$action) ||
          !request$action %in% c("mark_read", "mark_unread", "save", "unsave")
      ) {
        return()
      }
      timing <- begin_action(request, request$action)
      timing$activate()
      if (!is.null(completed[[request$id]])) {
        reply(completed[[request$id]], timing)
        return()
      }
      changed <- NULL
      result <- tryCatch(
        {
          changed <- telemetry_span(
            "queue.action.persist",
            switch(
              request$action,
              mark_read = {
                receipt <- store_queue_mark_read(
                  store,
                  reader_id,
                  request$entry_id
                )
                if (!is.null(receipt)) {
                  keep_receipt(
                    request$id,
                    \() undo_mark_read(receipt),
                    entry_id = receipt$entry_id
                  )
                }
                !is.null(receipt)
              },
              mark_unread = store_mark_unread(
                store,
                reader_id,
                request$entry_id
              ),
              store_set_entry_flag(
                store,
                reader_id,
                request$entry_id,
                "saved",
                request$action == "save"
              )
            )
          )
          reading <- request$action %in% c("mark_read", "mark_unread")
          if (changed) {
            record_event(
              if (reading) "read_state_changed" else "save_changed",
              request$entry_id,
              surface = "story_list",
              payload = if (reading) {
                list(
                  read = request$action == "mark_read",
                  reason = "manual_queue"
                )
              } else {
                list(value = request$action == "save")
              }
            )
          }
          refresh(
            request$entry_id,
            counts = reading ||
              (changed &&
                store_flag_moves_unread(store, reader_id, request$entry_id))
          )
          list(
            id = request$id,
            entry_id = request$entry_id,
            action = request$action,
            ok = TRUE,
            undo = if (!is.null(receipts[[request$id]])) request$id else NULL,
            message = switch(
              request$action,
              mark_read = "Marked read",
              mark_unread = "Marked unread",
              save = "Saved for later",
              unsave = "Removed from saved"
            )
          )
        },
        error = function(error) {
          if (
            report_save_failure &&
              is.null(changed) &&
              request$action %in% c("save", "unsave")
          ) {
            record_event("save_failed", surface = "story_list")
          }
          list(
            id = request$id,
            entry_id = request$entry_id,
            ok = FALSE,
            message = "Couldn't update this story. Please try again."
          )
        }
      )
      if (isTRUE(result$ok)) {
        completed[[request$id]] <<- result
        completed <<- utils::tail(completed, 50L)
      }
      reply(result, timing)
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$queue_undo,
    {
      request <- input$queue_undo
      if (!is.list(request) || !store_scalar_string(request$id)) {
        return()
      }
      timing <- begin_action(request, "undo")
      timing$activate()
      receipt <- receipts[[request$id]]
      if (is.null(receipt)) {
        reply(
          list(
            id = request$id,
            ok = FALSE,
            message = "This action can no longer be undone."
          ),
          timing
        )
        return()
      }
      undone <- tryCatch(
        telemetry_span(
          "queue.action.persist",
          receipt$undo()
        ),
        error = \(error) NULL
      )
      if (is.null(undone)) {
        reply(
          list(
            id = request$id,
            entry_id = receipt$entry_id,
            action = "undo",
            ok = FALSE,
            undo = request$id,
            message = "Couldn't undo this action. Please try again."
          ),
          timing
        )
        return()
      }
      receipts[[request$id]] <<- NULL
      if (!is.null(completed[[request$id]])) {
        completed[[request$id]]$undo <<- NULL
      }
      reply(
        c(
          list(
            id = request$id,
            entry_id = receipt$entry_id,
            action = "undo"
          ),
          undone
        ),
        timing
      )
    },
    ignoreInit = TRUE
  )

  list(
    # Tells the Reader about a change that covers many stories. The message
    # stays until they dismiss it or act on another story, so there's time to
    # notice a mistake.
    announce = function(message, undo = NULL) {
      id <- rill_id("queue-change", session$token, stats::runif(1))
      if (!is.null(undo)) {
        keep_receipt(id, undo)
      }
      session$sendCustomMessage(
        "rill-queue-action-result",
        list(
          id = id,
          ok = TRUE,
          undo = if (!is.null(undo)) id,
          stays = !is.null(undo),
          message = message
        )
      )
    }
  )
}
