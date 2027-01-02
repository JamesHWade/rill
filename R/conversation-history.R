# Older questions shared one thread per copy. New chats use the first
# attempt's ID, including when the first attempt needs a Retry.
conversation_id <- function(run) {
  run$pinned_inputs$conversation_id %||% run$pinned_inputs$document_id
}

latest_question <- function(store, reader, document_id) {
  recent <- store_list_question_agent_runs(
    store,
    reader,
    document_id,
    limit = 1L,
    history = TRUE
  )
  if (length(recent)) recent[[1L]]
}

# Build the list from completed exchanges, even when the last browser
# disconnected before completion. No extra transcript or orphaned index.
# The conversation with the newest question comes first.
conversation_index <- function(store, reader, document_id) {
  if (!identical(store_resolve_reader(store, reader)$status, "active")) {
    return(list())
  }
  document <- store_get_document_by_id(store, reader, document_id)
  if (
    is.null(document) ||
      !identical(
        document$content_hash,
        rill_id("document-content", document$markdown)
      )
  ) {
    return(list())
  }
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT a.run_id, a.requested_at, a.pinned_inputs->>'conversation_id' AS id,",
        "x.display_inputs->>'conversation_title' AS title,",
        "x.display_inputs->>'question' AS question,",
        "a.pinned_inputs->>'document_record_hash' AS record_hash,",
        "a.pinned_inputs->>'document_content_hash' AS content_hash",
        "FROM reader_question_history a LEFT JOIN conversation_exchanges x",
        "USING (reader_id, run_id) WHERE a.reader_id = $1",
        "AND a.pinned_inputs->>'document_id' = $2",
        "ORDER BY a.requested_at, a.run_id DESC"
      ),
      params = list(reader, document_id)
    )
  } else {
    attempts <- store_list_question_agent_runs(
      store,
      reader,
      document_id,
      limit = .Machine$integer.max,
      history = TRUE
    )
    if (!length(attempts)) {
      return(list())
    }
    rows <- do.call(
      rbind,
      lapply(attempts, function(run) {
        saved <- store$memory$exchanges[[run$run_id]]$pinned_inputs
        data.frame(
          run_id = run$run_id,
          requested_at = run$requested_at,
          id = conversation_id(run),
          title = saved$conversation_title %||% NA_character_,
          question = saved$question %||% NA_character_,
          record_hash = run$pinned_inputs$document_record_hash %||%
            NA_character_,
          content_hash = run$pinned_inputs$document_content_hash %||%
            NA_character_
        )
      })
    )
  }
  rows$id[is.na(rows$id)] <- document_id
  groups <- split(rows, rows$id)
  items <- lapply(groups, function(group) {
    saved <- group[!is.na(group$question), , drop = FALSE]
    if (
      !nrow(saved) ||
        !isTRUE(all(
          saved$record_hash == document$record_hash &
            saved$content_hash == document$content_hash
        ))
    ) {
      return(NULL)
    }
    title <- saved$title[[1L]]
    if (is.na(title)) {
      asked <- passage_question_parts(saved$question[[1L]])$question
      title <- substr(gsub("\\s+", " ", asked), 1L, 80L)
    }
    list(
      id = saved$id[[1L]],
      title = title,
      run_ids = saved$run_id,
      attempts = group$run_id,
      asked_at = saved$requested_at[[nrow(saved)]]
    )
  })
  items <- Filter(Negate(is.null), items)
  items[order(
    vapply(items, \(item) as.numeric(item$asked_at), 0),
    decreasing = TRUE
  )]
}

# Rename a conversation, or delete it when there is no `title`. `seen` is the
# conversation as the Reader's list showed it. If that isn't how it is now,
# nothing changes and the result is FALSE.
edit_conversation <- function(store, reader, document_id, seen, title = NULL) {
  edited <- tryCatch(
    store_with_agent_run_reader_lock(store, reader, function(tx) {
      if (
        !identical(
          store_resolve_reader(tx, reader, lock = TRUE)$status,
          "active"
        )
      ) {
        return(FALSE)
      }
      current <- conversation_index(tx, reader, document_id)[[seen$id]]
      if (!identical(seen, current)) {
        return(FALSE)
      }
      if (is.null(title)) {
        store_delete_questions(
          tx,
          reader,
          document_id,
          current$attempts,
          entire_copy = FALSE
        )
      } else {
        first <- current$run_ids[[1L]]
        if (identical(tx$mode, "postgres")) {
          DBI::dbExecute(
            tx$pool,
            paste(
              "UPDATE conversation_exchanges SET display_inputs =",
              "jsonb_set(display_inputs, '{conversation_title}', to_jsonb($3::text))",
              "WHERE reader_id = $1 AND run_id = $2"
            ),
            params = list(reader, first, title)
          )
        } else {
          tx$memory$exchanges[[
            first
          ]]$pinned_inputs$conversation_title <- title
        }
      }
      TRUE
    }),
    rill_agent_history_changed = \(error) FALSE
  )
  # PostgreSQL's transaction handle does not own the session registry.
  if (edited && is.null(title) && identical(store$mode, "postgres")) {
    notify_history_change(store, reader)
  }
  edited
}

warn_about_conversation <- function(text) {
  shiny::showNotification(text, type = "warning")
}

# The list of past conversations about the open Document, which the panel shows
# in place of the chat. `document()` is that Document and `shown()` the ID of the
# conversation in the chat. Both can be NULL. `open(run_id)` shows the
# conversation that a Run belongs to.
#
# The page sends these inputs:
# * `conversations_open`, TRUE while the list is on screen. Rill reads the
#   conversations only then.
# * `open_conversation` and `delete_conversation`, the ID of one in the list.
# * `rename_conversation`, a list of `id` and `title`.
#
# The result is a function that draws the list again.
reader_conversations <- function(
  input,
  output,
  store,
  reader,
  document,
  shown,
  open
) {
  revision <- shiny::reactiveVal(0)
  refresh <- function() revision(shiny::isolate(revision()) + 1)
  # What the Reader sees, to compare with before a change.
  listed <- list()
  log_failure <- function(event, error) {
    telemetry_log("warn", event, list("error.type" = class(error)[[1L]]))
    NULL
  }
  read_index <- function() {
    document_id <- document()$document_id
    if (is.null(document_id)) {
      return(list())
    }
    tryCatch(
      conversation_index(store, reader, document_id),
      error = \(error) log_failure("conversations.read_failed", error)
    )
  }
  # NULL after saying that the list has moved on.
  current <- function(items, id) {
    item <- if (store_scalar_string(id)) items[[id]]
    if (is.null(item)) {
      warn_about_conversation(
        "That conversation has changed or is gone. Check the list again."
      )
      refresh()
    }
    item
  }
  edit <- function(id, title = NULL) {
    document_id <- document()$document_id
    item <- current(listed, id)
    if (is.null(item) || identical(item$title, title)) {
      return(invisible(NULL))
    }
    answering <- \() {
      active <- store_get_active_agent_run(store, reader, "question")
      identical(active$pinned_inputs$document_id, document_id)
    }
    tryCatch(
      if (is.null(title) && answering()) {
        warn_about_conversation(paste(
          "Rill is still answering a question about this story.",
          "Delete the conversation once it has finished."
        ))
      } else if (edit_conversation(store, reader, document_id, item, title)) {
        refresh()
      } else {
        current(list(), id)
      },
      error = function(error) {
        log_failure("conversations.edit_failed", error)
        warn_about_conversation(
          "Rill couldn\u2019t change that conversation. Try again."
        )
      }
    )
    invisible(NULL)
  }

  output$conversations <- shiny::renderUI({
    shiny::req(isTRUE(input$conversations_open))
    revision()
    items <- read_index()
    listed <<- items
    conversation_list_ui(items, shown())
  })
  shiny::outputOptions(output, "conversations", suspendWhenHidden = FALSE)
  shiny::observeEvent(input$open_conversation, {
    item <- current(read_index(), input$open_conversation)
    if (!is.null(item)) open(item$run_ids[[1L]])
  })
  shiny::observeEvent(input$rename_conversation, {
    title <- input$rename_conversation$title
    shiny::req(store_scalar_string(title), nzchar(trimws(title)))
    edit(input$rename_conversation$id, substr(trimws(title), 1L, 80L))
  })
  shiny::observeEvent(
    input$delete_conversation,
    edit(input$delete_conversation)
  )
  refresh
}
