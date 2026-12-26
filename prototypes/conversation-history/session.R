history_display <- function(store, reader, session) {
  display <- ellmer::chat_openai(
    model = "display-only",
    credentials = \() "credential-marker"
  )
  backend <- history_backend(store, reader, conflict = function(action) {
    if (session$isClosed()) {
      return(invisible(NULL))
    }
    shiny::showNotification(
      paste(
        if (identical(action, "delete")) {
          "Conversation not deleted."
        } else {
          "Changes not saved."
        },
        "This conversation changed or is unavailable. Reopen history before trying again."
      ),
      id = "history-conflict",
      type = "warning",
      duration = NULL,
      session = session
    )
  })
  state <- new.env(parent = emptyenv())
  shiny::withReactiveDomain(session, {
    shinychat::chat_enable_history(
      "reader_chat",
      display,
      session = session,
      on_save = function(...) list(run_ids = state$active),
      on_restore = function(values, ...) {
        state$active <- values$run_ids
      },
      options = shinychat::history_options(
        store = backend,
        scope = reader,
        title = NULL,
        max_store_mb = NULL,
        restore_mode = "none"
      )
    )
  })
  list(display = display, backend = backend, state = state)
}

history_session <- function(store, reader, env = parent.frame()) {
  session <- shiny::MockShinySession$new()
  withr::defer(if (!session$isClosed()) session$close(), envir = env)
  notices <- new.env(parent = emptyenv())
  session$sendNotification <- function(type, message) {
    if (identical(type, "show") && identical(message$id, "history-conflict")) {
      notices$conflicts <- c(notices$conflicts, as.character(message$html))
    }
  }
  registered <- history_display(store, reader, session)
  session$flushReact()
  display <- registered$display
  state <- registered$state

  accept <- function(run) {
    prior <- if (length(display$get_turns())) state$active else character()
    ids <- c(prior, run$run_id)
    turns <- history_turns(store, reader, ids)
    stopifnot(length(turns) == 2L * length(ids))
    state$active <- ids
    display$set_turns(turns)
    turns[[length(turns)]]@text
  }
  wait_for_append <- function(appended) {
    state$done <- FALSE
    state$error <- NULL
    promises::then(
      appended,
      function(value) {
        state$done <- TRUE
      },
      function(reason) {
        state$error <- reason
        state$done <- TRUE
      }
    )
    wait_until(\() state$done, session)
    if (!is.null(state$error)) {
      stop(state$error)
    }
    session$flushReact()
  }
  list(
    session = session,
    display = display,
    conflicts = \() notices$conflicts,
    backend = registered$backend,
    save = function(run) {
      shiny::withReactiveDomain(session, {
        text <- accept(run)
        wait_for_append(shinychat::chat_append(
          "reader_chat",
          text,
          session = session
        ))
      })
    },
    stream = function(run) {
      shiny::withReactiveDomain(session, {
        # chat_append() owns the message boundary and history callback.
        # Hold it open while Rill replaces the unchecked text in place.
        gate <- new.env(parent = emptyenv())
        pending <- promises::promise(function(resolve, reject) {
          gate$finish <- resolve
        })
        appended <- shinychat::chat_append(
          "reader_chat",
          coro::gen(yield(pending)),
          session = session
        )
        append_chat_message(session, "draft-marker", TRUE)
        # An interrupted reply never changes the display client's turns.
        text <- if (is.null(run)) {
          "Partial answer. Passages unchecked. interrupted-marker"
        } else {
          accept(run)
        }
        append_chat_message(session, text, TRUE, "replace")
        gate$finish(coro::exhausted())
        wait_for_append(appended)
        text
      })
    },
    select = function(id) {
      session$setInputs(reader_chat_history_select = list(id = id))
      display$get_turns()
    }
  )
}
