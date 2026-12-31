# The stories around the open one, sent to the browser before the Reader gets to
# them. Moving on then shows the text at once, and the server records the opening
# afterward. Getting a story ready doesn't count as opening it.
ready_stories_limit <- 6L

# A phone shouldn't download megabytes for a story that may never be opened.
ready_story_bytes <- 400000L

# `render(entry_id)` gives a story's toolbar, header, and body, or NULL.
ready_stories_server <- function(
  input,
  session,
  render,
  soon = \(run) later::later(run, 0)
) {
  waiting <- character()
  cancel <- NULL

  # One story at a time, so that a Reader who moves on never waits for the rest.
  send_next <- function() {
    cancel <<- NULL
    if (session$isClosed() || !length(waiting)) {
      return(invisible(NULL))
    }
    entry_id <- waiting[[1L]]
    waiting <<- waiting[-1L]
    story <- tryCatch(
      shiny::withReactiveDomain(session, shiny::isolate(render(entry_id))),
      error = function(error) {
        telemetry_log(
          "warn",
          "reader.ready_story_failed",
          list("error.type" = class(error)[[1L]])
        )
        NULL
      }
    )
    session$sendCustomMessage(
      "rill-ready-story",
      c(list(entry_id = entry_id), ready_story_message(story))
    )
    schedule()
  }

  schedule <- function() {
    if (is.null(cancel) && length(waiting)) {
      cancel <<- soon(send_next)
    }
  }

  shiny::observeEvent(input$ready_stories, {
    ids <- unlist(input$ready_stories$ids, use.names = FALSE)
    if (!is.character(ids)) {
      return()
    }
    ids <- unique(ids[!is.na(ids) & nzchar(ids)])
    # The latest request says what is still wanted.
    waiting <<- utils::head(ids, ready_stories_limit)
    schedule()
  })

  session$onSessionEnded(function() {
    if (is.function(cancel)) cancel()
  })
  invisible(NULL)
}

# A story that can't be ready opens the usual way.
ready_story_message <- function(story) {
  if (is.null(story)) {
    return(NULL)
  }
  parts <- lapply(story[c("toolbar", "header", "body")], as.character)
  if (sum(nchar(unlist(parts), "bytes")) > ready_story_bytes) {
    return(NULL)
  }
  c(list(document_id = story$document_id), parts)
}
