# The Reader's highlights for one browser session, in the open story and on their
# own page. `document` is the copy on screen, or NULL. `older` says that the
# Reader asked for a copy other than the story's current one. `uses` says who
# else sees the highlights, for the page.
highlights_server <- function(
  input,
  output,
  session,
  store,
  reader_id,
  document,
  older,
  uses = \() NULL
) {
  tick <- shiny::reactiveVal(0L)
  # What would take back each recent change, by the request that made it.
  undos <- list()

  story <- shiny::reactive({
    tick()
    document <- document()
    if (is.null(document)) {
      return(NULL)
    }
    highlights <- tryCatch(
      highlights_in_copy(
        store_list_highlights(store, reader_id, entry_id = document$entry_id),
        document
      ),
      error = function(error) {
        log_highlight_failure("list", error)
        shiny::showNotification(
          "Rill couldn't get your highlights. Open the story again to try once more.",
          type = "error"
        )
        list(here = list(), missing = list())
      }
    )
    c(highlights, list(document = document))
  })

  output$story_highlights <- shiny::renderUI({
    story <- story()
    if (!is.null(story)) {
      story_highlights_ui(story$document$document_id, story$here, reader_id)
    }
  })
  shiny::outputOptions(output, "story_highlights", suspendWhenHidden = FALSE)

  output$changed_highlights <- shiny::renderUI({
    story <- story()
    if (!is.null(story) && !older()) {
      changed_highlights_ui(
        story$document$entry_id,
        story$missing,
        length(story$here) + length(story$missing)
      )
    }
  })

  change <- function(request) {
    switch(
      request$action,
      save = highlight_save(
        store,
        reader_id,
        request$highlight_id,
        request$document_id,
        request$passage,
        request$occurrence %||% 1L,
        request$note,
        was = request$was
      ),
      note = highlight_set_note(
        store,
        reader_id,
        request$highlight_id,
        request$note,
        was = request$was
      ),
      remove = highlight_remove(store, reader_id, request$highlight_id),
      undo = highlight_undo(store, reader_id, undos[[request$undo]])
    )
  }

  # The browser shows a change at once and waits for this answer to keep it.
  shiny::observeEvent(input$highlight_action, {
    request <- input$highlight_action
    if (
      !is.list(request) ||
        !store_scalar_string(request$request) ||
        !isTRUE(request$action %in% c("save", "note", "remove", "undo")) ||
        (identical(request$action, "undo") &&
          !isTRUE(request$undo %in% names(undos)))
    ) {
      return()
    }
    result <- tryCatch(change(request), error = identity)
    answer <- list(request = request$request)
    if (inherits(result, "error")) {
      answer$ok <- FALSE
      answer$gone <- inherits(result, "rill_highlight_not_found")
      answer$message <- highlight_problem(result, request$action)
      if (is.null(answer$message)) {
        log_highlight_failure(request$action, result)
      } else {
        # What the Reader sees may be out of date.
        tick(shiny::isolate(tick()) + 1L)
      }
    } else {
      answer$ok <- TRUE
      if (!is.null(result$undo)) {
        undos[[request$request]] <<- result$undo
        undos <<- utils::tail(undos, 20L)
        answer$undo <- request$request
      }
      tick(shiny::isolate(tick()) + 1L)
    }
    session$sendCustomMessage("rill-highlight-result", answer)
  })

  c(
    list(changed = tick),
    highlights_page_server(input, output, store, reader_id, tick, uses)
  )
}

# The Highlights page, which a story covers. `tick` changes with the highlights.
highlights_page_server <- function(
  input,
  output,
  store,
  reader_id,
  tick,
  uses
) {
  on_page <- shiny::reactiveVal(FALSE)
  query <- shiny::reactiveVal("")
  # The page is only drawn again when it has something else to show. Drawing it
  # for each change would take the Reader out of the search.
  kind <- shiny::reactiveVal("none")
  timezone <- shiny::reactive(normalize_reader_timezone(input$reader_timezone))

  stories <- shiny::reactive({
    tick()
    if (!on_page()) {
      return(list())
    }
    tryCatch(
      highlighted_stories(store, reader_id),
      error = function(error) {
        log_highlight_failure("list", error)
        NULL
      }
    )
  })
  listed <- shiny::reactive(search_highlighted_stories(stories(), query()))

  shiny::observe(
    if (on_page()) {
      stories <- stories()
      kind(
        if (is.null(stories)) {
          "problem"
        } else if (length(stories)) {
          "some"
        } else {
          "none"
        }
      )
    },
    priority = 100
  )
  shiny::observeEvent(input$highlight_search, {
    query(trimws(input$highlight_search))
  })
  shiny::observeEvent(input$retry_highlights, {
    tick(shiny::isolate(tick()) + 1L)
  })

  output$highlights_count <- shiny::renderText({
    highlights_count_text(listed(), stories(), query())
  })
  output$highlights_uses <- shiny::renderText({
    tick()
    uses()
  })
  output$highlights_list <- shiny::renderUI({
    highlights_list_ui(listed(), timezone())
  })
  output$download_highlights <- shiny::downloadHandler(
    filename = function() {
      paste0(
        "rill-highlights-",
        format(Sys.time(), "%Y-%m-%d", tz = timezone()),
        ".md"
      )
    },
    content = function(file) {
      text <- highlights_markdown(listed(), query(), timezone())
      writeLines(enc2utf8(text), file, sep = "", useBytes = TRUE)
    },
    contentType = "text/markdown"
  )

  list(
    on_page = on_page,
    # The Reader may have marked something on another device.
    show = function() {
      tick(shiny::isolate(tick()) + 1L)
      on_page(TRUE)
    },
    hide = function() {
      query("")
      on_page(FALSE)
    },
    # What to open for a passage on the page, or NULL when it has gone.
    select = function(highlight_id) {
      tryCatch(
        highlight_selection(store, reader_id, highlight_id),
        rill_highlight_not_found = function(error) {
          shiny::showNotification(
            highlight_problem(error, "open"),
            type = "warning"
          )
          tick(shiny::isolate(tick()) + 1L)
          NULL
        }
      )
    },
    ui = \() highlights_page_ui(kind(), reader_id, shiny::isolate(query()))
  )
}

# What to tell the Reader about a change that trying again won't fix.
highlight_problem <- function(error, action) {
  if (inherits(error, "rill_highlight_note_too_long")) {
    return(paste("Not saved.", conditionMessage(error)))
  }
  if (inherits(error, "rill_highlight_changed")) {
    return("Not undone, because that highlight has changed since.")
  }
  if (!inherits(error, "rill_highlight_not_found")) {
    return(NULL)
  }
  if (action %in% c("save", "undo")) {
    "Rill couldn't find that passage in its copy of this story."
  } else {
    "You removed that highlight somewhere else."
  }
}

# The type is enough to look into it. A message could quote the Reader.
log_highlight_failure <- function(action, error) {
  telemetry_log(
    "warn",
    "highlights.failed",
    list(
      "highlights.action" = action,
      "error.type" = class(error)[[1L]]
    )
  )
}
