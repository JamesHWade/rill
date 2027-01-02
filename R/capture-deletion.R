# Deleting a Capture removes every copy of a story that the Reader captured, with
# what they made from those copies (ADR 0025). A story that a Feed brought stays,
# in its public copy.

abort_capture_deletion <- function(message, class) {
  cli::cli_abort(message, class = c(class, "rill_capture_deletion"))
}

# What deleting would take, or NULL when the Reader has no Capture of the story
# and didn't send it as a link. The Reader agrees to exactly this, so it names
# each thing.
capture_deletion <- function(store, reader_id, entry_id) {
  found <- if (identical(store$mode, "postgres")) {
    postgres_capture_deletion(store, reader_id, entry_id)
  } else {
    memory_capture_deletion(store, reader_id, entry_id)
  }
  found$sent_link <- !is.null(store_get_sent_link(store, reader_id, entry_id))
  if (!length(found$document_ids) && !found$sent_link) {
    return(NULL)
  }
  questions <- lapply(
    found$document_ids,
    \(document_id) question_ids(store, reader_id, document_id, quoting = TRUE)
  )
  c(
    list(entry_id = entry_id),
    found,
    list(question_ids = sort(unique(as.character(unlist(questions)))))
  )
}

postgres_capture_deletion <- function(store, reader_id, entry_id) {
  own <- "(SELECT document_id FROM documents WHERE reader_id = $1 AND entry_id = $2)"
  column <- function(...) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(...),
      params = list(reader_id, entry_id)
    )
    as.character(rows[[1L]])
  }
  list(
    document_ids = column(own, "ORDER BY 1"),
    highlight_ids = column(
      "SELECT highlight_id FROM highlights WHERE reader_id = $1",
      "AND document_id IN",
      own,
      "ORDER BY 1"
    ),
    noted_ids = column(
      "SELECT highlight_id FROM highlights WHERE reader_id = $1",
      "AND note IS NOT NULL AND document_id IN",
      own,
      "ORDER BY 1"
    ),
    passage_ids = column(
      "SELECT passage_id FROM passage_links WHERE reader_id = $1",
      "AND document_id IN",
      own,
      "ORDER BY 1"
    ),
    stays = length(column(
      "SELECT e.entry_id",
      library_from_sql(),
      "WHERE e.entry_id = $2 AND (",
      library_followed_sql(),
      "OR",
      library_kept_sql(),
      ")"
    )) ==
      1L
  )
}

memory_capture_deletion <- function(store, reader_id, entry_id) {
  memory <- store$memory
  ids <- sort(as.character(unlist(lapply(memory$documents, function(document) {
    if (
      identical(document$reader_id, reader_id) &&
        identical(document$entry_id, entry_id)
    ) {
      document$document_id
    }
  }))))
  named <- function(records, id) {
    records <- Filter(\(record) record$document_id %in% ids, records)
    sort(as.character(unlist(lapply(records, `[[`, id))))
  }
  highlights <- memory$highlights[[reader_id]]
  list(
    document_ids = ids,
    highlight_ids = named(highlights, "highlight_id"),
    noted_ids = named(
      Filter(\(highlight) store_scalar_string(highlight$note), highlights),
      "highlight_id"
    ),
    passage_ids = named(memory$passage_links[[reader_id]], "passage_id"),
    stays = !memory_captured_only(memory, entry_id) &&
      memory_shares_entry(store, reader_id, entry_id)
  )
}

# Whether no Feed brought the story.
memory_captured_only <- function(memory, entry_id) {
  feed_id <- memory$entries$feed_id[match(entry_id, memory$entries$entry_id)]
  identical(
    memory$feeds$source_kind[match(feed_id, memory$feeds$feed_id)],
    "capture"
  )
}

# `expected` is the `capture_deletion()` that the Reader agreed to. A Highlight,
# question, or copy that arrived since then stops it.
store_delete_capture <- function(store, reader_id, expected) {
  entry_id <- expected$entry_id
  store_with_agent_run_reader_lock(store, reader_id, function(tx) {
    lock_highlights(tx, reader_id)
    lock_captures(tx, reader_id)
    if (identical(tx$mode, "postgres")) {
      # Saving a copy locks the story, and linking to a passage locks its copy.
      DBI::dbGetQuery(
        tx$pool,
        "SELECT entry_id FROM entries WHERE entry_id = $1 FOR UPDATE",
        params = list(entry_id)
      )
      DBI::dbGetQuery(
        tx$pool,
        paste(
          "SELECT document_id FROM documents",
          "WHERE reader_id = $1 AND entry_id = $2 FOR UPDATE"
        ),
        params = list(reader_id, entry_id)
      )
    }
    # A question about any story can have led Rill to this page.
    if (!is.null(store_get_active_agent_run(tx, reader_id, "question"))) {
      abort_capture_deletion(
        "Rill is still answering a question.",
        "rill_capture_deletion_busy"
      )
    }
    if (
      !identical(
        store_resolve_reader(tx, reader_id, lock = TRUE)$status,
        "active"
      ) ||
        !identical(capture_deletion(tx, reader_id, entry_id), expected)
    ) {
      abort_capture_deletion(
        "This page changed after the Reader agreed to delete it.",
        "rill_capture_deletion_changed"
      )
    }
    if (length(expected$question_ids)) {
      delete_question_records(tx, reader_id, expected$question_ids)
    }
    store_clear_sent_link(tx, reader_id, entry_id)
    if (identical(tx$mode, "postgres")) {
      postgres_delete_capture(tx, reader_id, entry_id)
    } else {
      memory_delete_capture(tx, reader_id, expected)
    }
  })
  notify_history_change(store, reader_id)
  invisible(expected)
}

# Highlights and passage links go with their copy. The story goes too when only
# the Capture brought it here. Events keep its ID and nothing it said.
postgres_delete_capture <- function(tx, reader_id, entry_id) {
  run <- function(..., params = list(reader_id, entry_id)) {
    DBI::dbExecute(tx$pool, paste(...), params = params)
  }
  run(
    "DELETE FROM reader_document_selections WHERE reader_id = $1",
    "AND document_id IN (SELECT document_id FROM documents",
    "WHERE reader_id = $1 AND entry_id = $2)"
  )
  run("DELETE FROM documents WHERE reader_id = $1 AND entry_id = $2")
  postgres_delete_captured_entry(tx, reader_id, entry_id)
}

# The story and its reading state, when no Feed brought it.
postgres_delete_captured_entry <- function(tx, reader_id, entry_id) {
  run <- function(..., params = list(reader_id, entry_id)) {
    DBI::dbExecute(tx$pool, paste(...), params = params)
  }
  run(
    "DELETE FROM entry_state s USING feeds f WHERE f.feed_id = s.feed_id",
    "AND f.source_kind = 'capture' AND s.reader_id = $1 AND s.entry_id = $2"
  )
  run(
    "DELETE FROM entries e USING feeds f WHERE f.feed_id = e.feed_id",
    "AND f.source_kind = 'capture' AND e.entry_id = $1",
    "AND NOT EXISTS (SELECT 1 FROM documents d WHERE d.entry_id = e.entry_id)",
    "AND NOT EXISTS (SELECT 1 FROM entry_state s WHERE s.entry_id = e.entry_id)",
    params = list(entry_id)
  )
}

memory_delete_capture <- function(tx, reader_id, expected) {
  memory <- tx$memory
  entry_id <- expected$entry_id
  memory$documents[expected$document_ids] <- NULL
  memory$highlights[[reader_id]][expected$highlight_ids] <- NULL
  memory$passage_links[[reader_id]][expected$passage_ids] <- NULL
  selections <- memory$document_selections
  memory$document_selections <- selections[
    !(selections$reader_id == reader_id &
      selections$document_id %in% expected$document_ids),
    ,
    drop = FALSE
  ]
  memory_delete_captured_entry(tx, entry_id)
}

memory_delete_captured_entry <- function(tx, entry_id) {
  memory <- tx$memory
  if (memory_captured_only(memory, entry_id)) {
    memory$state <- memory$state[
      memory$state$entry_id != entry_id,
      ,
      drop = FALSE
    ]
    memory$entries <- memory$entries[
      memory$entries$entry_id != entry_id,
      ,
      drop = FALSE
    ]
  }
}

capture_deletion_ui <- function(plan, title, feed_title = NULL) {
  count <- function(ids, one, many = paste0(one, "s")) {
    paste(length(ids), if (length(ids) == 1L) one else many)
  }
  notes <- length(plan$noted_ids)
  made <- list(
    if (length(plan$highlight_ids)) {
      paste0(
        count(plan$highlight_ids, "highlight"),
        if (notes) {
          paste0(
            ", with ",
            if (length(plan$highlight_ids) == 1L) {
              "its note"
            } else {
              count(plan$noted_ids, "note")
            }
          )
        }
      )
    },
    if (length(plan$question_ids)) {
      paste0(
        count(plan$question_ids, "question"),
        " to Ask Rill about this page or answered with it"
      )
    },
    if (length(plan$passage_ids)) {
      paste0(
        count(plan$passage_ids, "passage link"),
        ". Citations in your notes won't open here any more."
      )
    }
  )
  made <- Filter(Negate(is.null), made)
  copies <- length(plan$document_ids)
  shiny::modalDialog(
    title = if (plan$stays) {
      "Delete your copy?"
    } else if (isTRUE(plan$sent_link)) {
      "Delete this link?"
    } else {
      "Delete this page?"
    },
    shiny::tags$p(shiny::tags$strong(title)),
    shiny::tags$p(
      if (plan$stays) {
        paste0(
          if (copies > 1L) {
            paste("Rill deletes the", copies, "copies you saved. ")
          },
          "The story stays in ",
          feed_title %||% "its feed",
          ", and you'll read Rill's copy instead."
        )
      } else if (isTRUE(plan$sent_link)) {
        "It leaves your Library."
      } else if (copies > 1L) {
        paste(
          "It leaves your Library, with the",
          copies,
          "copies you saved."
        )
      } else {
        "It leaves your Library, with the text you saved."
      }
    ),
    if (length(made)) {
      shiny::tagList(
        shiny::tags$p("This goes too:"),
        shiny::tags$ul(lapply(made, shiny::tags$li))
      )
    },
    shiny::tags$p("You can't undo this."),
    footer = shiny::tagList(
      shiny::actionButton("cancel_delete_capture", "Cancel"),
      shiny::actionButton(
        "confirm_delete_capture",
        if (plan$stays) {
          "Delete copy"
        } else if (isTRUE(plan$sent_link)) {
          "Delete link"
        } else {
          "Delete page"
        },
        class = "btn-danger"
      )
    )
  )
}

# `story` gives the open story's Entry. `attempt` runs a store action and reports
# a failure. `on_deleted` brings the page up to date once the copy has gone, which
# may have happened in another tab.
capture_deletion_server <- function(
  input,
  store,
  reader_id,
  story,
  attempt,
  on_deleted
) {
  agreed <- shiny::reactiveVal(NULL)

  shiny::observeEvent(
    input$delete_capture,
    {
      entry <- story()
      shiny::req(entry)
      found <- attempt(
        \() list(plan = capture_deletion(store, reader_id, entry$entry_id)),
        "Rill couldn't check what goes with this page. Try again."
      )
      if (is.null(found)) {
        return()
      }
      plan <- found$plan
      if (is.null(plan)) {
        on_deleted(entry$entry_id)
        shiny::showNotification("You already deleted this.", type = "message")
        return()
      }
      agreed(plan)
      shiny::showModal(capture_deletion_ui(
        plan,
        entry$title,
        entry$feed_title
      ))
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$cancel_delete_capture,
    {
      agreed(NULL)
      shiny::removeModal()
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$confirm_delete_capture,
    {
      plan <- agreed()
      agreed(NULL)
      shiny::removeModal()
      shiny::req(plan)
      deleted <- attempt(
        function() {
          tryCatch(
            store_delete_capture(store, reader_id, plan),
            rill_capture_deletion = function(condition) {
              shiny::showNotification(
                if (inherits(condition, "rill_capture_deletion_busy")) {
                  "Rill is still answering a question. Delete this page when the answer is done."
                } else {
                  "Something changed on this page. Choose Delete again to see what goes with it now."
                },
                type = "warning"
              )
              NULL
            }
          )
        },
        "Rill couldn't delete this page. Nothing changed. Try again."
      )
      if (!is.null(deleted)) {
        on_deleted(plan$entry_id)
        shiny::showNotification(
          if (plan$stays) {
            "Deleted your copy"
          } else if (isTRUE(plan$sent_link)) {
            "Deleted the link"
          } else {
            "Deleted the page"
          },
          type = "message"
        )
      }
    },
    ignoreInit = TRUE
  )
}
