# A single completed exchange per Conversation. The index never receives a
# Deputy client. It holds a reference to an existing Run, not another transcript.
history_exchange <- function(store, reader, run_id) {
  if (!identical(store_resolve_reader(store, reader)$status, "active")) {
    return(NULL)
  }
  run <- store_get_agent_run(store, reader, run_id)
  if (
    !identical(run$kind, "question") ||
      !identical(run$status, "completed") ||
      !identical(run$terminal_reason, "complete") ||
      !store_scalar_string(run$pinned_inputs$question) ||
      !store_scalar_string(run$response_text)
  ) {
    return(NULL)
  }
  document <- store_get_document_by_id(
    store,
    reader,
    run$pinned_inputs$document_id
  )
  if (!answer_copy_matches(run$pinned_inputs, document)) {
    return(NULL)
  }
  list(
    ellmer::UserTurn(run$pinned_inputs$question),
    ellmer::AssistantTurn(answer_message(run, document))
  )
}

# Only the disposable test schema has this table. Keep a unique key for both
# the tab's Conversation ID and the Run so a delayed completion under a new
# ID cannot revive it. Explicit deletion clears the Reader's title.
history_index_init <- function(store) {
  if (store$mode == "postgres") {
    DBI::dbExecute(
      store$pool,
      paste(
        "CREATE TABLE prototype_history (",
        "reader_id text NOT NULL, id text NOT NULL, run_id text NOT NULL,",
        "title text, created_at text NOT NULL, updated_at text NOT NULL,",
        "PRIMARY KEY (reader_id, id), UNIQUE (reader_id, run_id))"
      )
    )
  } else {
    store$memory$history <- list()
  }
}

history_index <- function(store, reader) {
  if (store$mode == "memory") {
    return(store$memory$history[[reader]] %||% list())
  }
  rows <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT id, run_id, title, created_at, updated_at FROM prototype_history",
      "WHERE reader_id = $1 ORDER BY created_at DESC"
    ),
    params = list(reader)
  )
  stats::setNames(lapply(seq_len(nrow(rows)), \(i) as.list(rows[i, ])), rows$id)
}

history_index_put <- function(store, reader, item, previous = NULL) {
  if (store$mode == "memory") {
    old <- history_index(store, reader)
    if (is.null(previous)) {
      if (
        !is.null(old[[item$id]]) ||
          item$run_id %in% vapply(old, `[[`, "", "run_id")
      ) {
        return(FALSE)
      }
    } else if (
      !identical(old[[item$id]]$title, previous) ||
        !identical(old[[item$id]]$run_id, item$run_id)
    ) {
      return(FALSE)
    }
    store$memory$history[[reader]][[item$id]] <- item
    return(TRUE)
  }
  # An implicit save can only insert. A rename must still see the title
  # that this tab opened. A deleted title cannot match.
  params <- list(reader, item$id, item$run_id, item$title, item$updated_at)
  if (is.null(previous)) {
    return(
      DBI::dbExecute(
        store$pool,
        paste(
          "INSERT INTO prototype_history",
          "(reader_id, id, run_id, title, updated_at, created_at)",
          "VALUES ($1,$2,$3,$4,$5,$6) ON CONFLICT DO NOTHING"
        ),
        params = c(params, list(item$created_at))
      ) ==
        1L
    )
  }
  DBI::dbExecute(
    store$pool,
    paste(
      "UPDATE prototype_history SET title = $4, updated_at = $5",
      "WHERE reader_id = $1 AND id = $2 AND run_id = $3 AND title = $6"
    ),
    params = c(params, list(previous))
  ) ==
    1L
}

history_index_delete <- function(store, reader, id) {
  if (store$mode == "postgres") {
    DBI::dbExecute(
      store$pool,
      "UPDATE prototype_history SET title = NULL WHERE reader_id = $1 AND id = $2",
      params = list(reader, id)
    )
  } else if (!is.null(store$memory$history[[reader]][[id]])) {
    store$memory$history[[reader]][[id]]$title <- NA_character_
  }
}

# Rebuild the two shinychat 0.5.1 nodes from authorized, visible text only.
# Never replay an arbitrary serialized turn or saved UI payload.
history_record <- function(store, reader, item) {
  if (is.null(item) || is.na(item$title)) {
    return(NULL)
  }
  turns <- history_exchange(store, reader, item$run_id)
  if (is.null(turns)) {
    return(NULL)
  }
  node <- function(turn, parent = NULL, child = NULL) {
    list(
      parent = parent,
      children = as.list(child),
      selected_child = child,
      turns = list(ellmer::contents_record(turn)),
      ui = NULL
    )
  }
  list(
    schema_version = 1L,
    id = item$id,
    title = item$title,
    response_count = 1L,
    created_at = item$created_at,
    updated_at = item$updated_at,
    nodes = list(
      n_0001 = node(turns[[1L]], child = "n_0002"),
      n_0002 = node(turns[[2L]], parent = "n_0001")
    ),
    current_leaf = "n_0002",
    values = list(run_id = item$run_id)
  )
}

history_backend <- function(store, reader) {
  stopifnot(store_scalar_string(reader))
  authorized <- function(partition) identical(partition$scope, reader)
  # Each session gets its own backend. Listing titles does not reopen them.
  seen <- new.env(parent = emptyenv())
  R6::R6Class(
    inherit = shinychat::ConversationStore,
    public = list(
      list = function(partition) {
        if (!authorized(partition)) {
          return(list())
        }
        items <- Filter(
          function(item) {
            !is.na(item$title) &&
              !is.null(history_exchange(store, reader, item$run_id))
          },
          history_index(store, reader)
        )
        unname(lapply(items, function(item) {
          list(
            id = item$id,
            title = item$title,
            created_at = item$created_at,
            updated_at = item$updated_at,
            response_count = 1L,
            size_bytes = as.double(nchar(canonical_json(item), type = "bytes"))
          )
        }))
      },
      get = function(partition, id) {
        if (authorized(partition)) {
          record <- history_record(
            store,
            reader,
            history_index(store, reader)[[id]]
          )
          if (!is.null(record)) {
            seen[[id]] <- record$title
          }
          record
        }
      },
      put = function(partition, record) {
        run_id <- record$values$run_id
        if (
          !authorized(partition) ||
            !identical(record$schema_version, 1L) ||
            !store_scalar_string(run_id) ||
            !store_scalar_string(record$id) ||
            !store_scalar_string(record$title)
        ) {
          return(invisible(NULL))
        }
        previous <- seen[[record$id]]
        if (
          !is.null(previous) &&
            (!identical(record$title_source, "user") ||
              identical(previous, record$title))
        ) {
          return(invisible(NULL))
        }
        saved <- store_with_agent_run_reader_lock(store, reader, function(tx) {
          turns <- history_exchange(tx, reader, run_id)
          actual <- unlist(
            lapply(record$nodes, `[[`, "turns"),
            recursive = FALSE
          )
          if (
            length(turns) == 2L &&
              identical(unname(actual), lapply(turns, ellmer::contents_record))
          ) {
            history_index_put(
              tx,
              reader,
              list(
                id = record$id,
                run_id = run_id,
                title = record$title,
                created_at = record$created_at,
                updated_at = record$updated_at
              ),
              previous
            )
          }
        })
        if (isTRUE(saved)) {
          seen[[record$id]] <- record$title
        }
        invisible(NULL)
      },
      delete = function(partition, id) {
        if (authorized(partition)) {
          history_index_delete(store, reader, id)
        }
        invisible(NULL)
      }
    )
  )$new()
}
