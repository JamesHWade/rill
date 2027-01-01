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

# Build the menu from completed exchanges, even when the last browser
# disconnected before completion. No extra transcript or orphaned index.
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
  stamp <- function(value) format(value, "%Y-%m-%dT%H:%M:%OS3Z", tz = "UTC")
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
      title <- substr(gsub("\\s+", " ", saved$question[[1L]]), 1L, 80L)
    }
    list(
      id = saved$id[[1L]],
      title = title,
      run_ids = saved$run_id,
      attempts = group$run_id,
      created_at = stamp(saved$requested_at[[1L]]),
      updated_at = stamp(saved$requested_at[[nrow(saved)]])
    )
  })
  Filter(Negate(is.null), items)
}

# Rebuild shinychat's linear display nodes on demand. No stored markup,
# Deputy turns, provider credentials, tool results or private context.
conversation_record <- function(store, reader, document_id, item) {
  if (is.null(item)) {
    return(NULL)
  }
  document <- store_get_document_by_id(store, reader, document_id)
  runs <- store_list_question_agent_runs(
    store,
    reader,
    document_id,
    limit = .Machine$integer.max,
    history = TRUE,
    conversation = item$id
  )
  runs <- Filter(\(run) run$run_id %in% item$run_ids, runs)
  if (!identical(vapply(runs, \(run) run$run_id, ""), item$run_ids)) {
    return(NULL)
  }
  if (
    !all(vapply(
      runs,
      \(run) answer_copy_matches(run$pinned_inputs, document),
      TRUE
    ))
  ) {
    return(NULL)
  }
  turns <- unlist(
    lapply(runs, function(run) {
      list(
        ellmer::UserTurn(run$pinned_inputs$question),
        ellmer::AssistantTurn(answer_with_actions(run, document))
      )
    }),
    recursive = FALSE
  )
  node <- function(turn, parent = NULL, child = NULL) {
    list(
      parent = parent,
      children = as.list(child),
      selected_child = child,
      turns = list(ellmer::contents_record(turn)),
      ui = NULL
    )
  }
  keys <- sprintf("n_%04d", seq_along(turns))
  nodes <- lapply(seq_along(turns), function(i) {
    node(
      turns[[i]],
      if (i > 1L) keys[[i - 1L]],
      if (i < length(keys)) keys[[i + 1L]]
    )
  })
  list(
    schema_version = 1L,
    id = item$id,
    title = item$title,
    response_count = length(item$run_ids),
    created_at = item$created_at,
    updated_at = item$updated_at,
    nodes = stats::setNames(nodes, keys),
    current_leaf = utils::tail(keys, 1L),
    values = list(run_ids = item$run_ids)
  )
}

# Only an explicit title edit can write through shinychat. New exchanges
# are committed by store_record_exchange() with Run completion. In
# particular, saving the outgoing chat can never recreate deleted text.
conversation_backend <- function(store, reader, document_id, conflict) {
  seen <- new.env(parent = emptyenv())
  authorized <- function(partition) identical(partition$scope, reader)
  edit <- function(id, title = NULL) {
    prior <- seen[[id]]
    if (is.null(prior)) {
      return(conflict())
    }
    if (identical(prior$title, title)) {
      return(invisible(NULL))
    }
    updated <- tryCatch(
      store_with_agent_run_reader_lock(store, reader, function(tx) {
        if (
          !identical(
            store_resolve_reader(tx, reader, lock = TRUE)$status,
            "active"
          )
        ) {
          return(FALSE)
        }
        current <- conversation_index(tx, reader, document_id)[[id]]
        if (!identical(prior, current)) {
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
    if (!updated) {
      return(conflict())
    }
    if (is.null(title)) {
      # PostgreSQL's transaction handle does not own the session registry.
      if (identical(store$mode, "postgres")) {
        notify_history_change(store, reader)
      }
    } else {
      seen[[id]]$title <- title
    }
    invisible(NULL)
  }

  R6::R6Class(
    inherit = shinychat::ConversationStore,
    public = list(
      list = function(partition) {
        if (!authorized(partition)) {
          return(list())
        }
        items <- conversation_index(store, reader, document_id)
        unname(lapply(items, function(item) {
          seen[[item$id]] <- item
          list(
            id = item$id,
            title = item$title,
            created_at = item$created_at,
            updated_at = item$updated_at,
            response_count = length(item$run_ids)
          )
        }))
      },
      get = function(partition, id) {
        if (!authorized(partition)) {
          return(NULL)
        }
        item <- conversation_index(store, reader, document_id)[[id]]
        if (!identical(seen[[id]], item)) {
          return(NULL)
        }
        conversation_record(store, reader, document_id, item)
      },
      put = function(partition, record) {
        if (
          authorized(partition) &&
            identical(record$title_source, "user") &&
            store_scalar_string(record$title) &&
            store_scalar_string(record$id)
        ) {
          edit(record$id, record$title)
        }
        invisible(NULL)
      },
      delete = function(partition, id) {
        if (authorized(partition) && store_scalar_string(id)) {
          edit(id)
        }
        invisible(NULL)
      }
    )
  )$new()
}

# The public history hook lists its store once at registration. Refresh it
# after changing copies or committing an exchange. Don't replay a previous
# menu click in the new observers, particularly a previous delete.
reader_history <- function(session, store, reader, document, restore) {
  revision <- shiny::reactiveVal(0)
  controller <- new.env(parent = emptyenv())
  refresh <- function() revision(shiny::isolate(revision()) + 1)
  shiny::observe(
    {
      revision()
      id <- document()$document_id
      shiny::isolate({
        if (!is.null(controller$cancel)) {
          controller$cancel()
          controller$cancel <- NULL
        }
        if (!is.null(id)) {
          for (action in c(
            "history_select",
            "history_new",
            "history_rename",
            "history_delete",
            "message_edit",
            "message_navigate"
          )) {
            key <- paste0("reader_chat_", action)
            if (!is.null(session$input[[key]])) {
              shiny::freezeReactiveValue(session$input, key)
            }
          }
          backend <- conversation_backend(store, reader, id, function() {
            shiny::showNotification(
              "Conversation changed or unavailable. Reopen history and try again.",
              type = "warning",
              session = session
            )
            refresh()
          })
          controller$cancel <- shinychat::chat_enable_history(
            "reader_chat",
            ellmer::Chat$new(
              ellmer::Provider(name = "display", base_url = ""),
              model = ellmer::Model(name = "display-only")
            ),
            session = session,
            on_restore = function(values, ...) restore(id, values$run_ids),
            options = shinychat::history_options(
              store = backend,
              scope = reader,
              title = NULL,
              max_store_mb = NULL,
              restore_mode = "none"
            )
          )
        }
      })
    },
    priority = -10
  )
  refresh
}
