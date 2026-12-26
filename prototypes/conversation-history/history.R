# The index holds ordered Run IDs. Rebuild the entire visible sequence or
# refuse it. Never drop an inaccessible exchange and join the two sides.
history_turns <- function(store, reader, ids, indexed = FALSE) {
  if (
    !is.character(ids) ||
      !length(ids) ||
      anyNA(ids) ||
      anyDuplicated(ids) > 0L ||
      !identical(store_resolve_reader(store, reader)$status, "active")
  ) {
    return(NULL)
  }
  document <- NULL
  turns <- list()
  previous <- list()
  for (id in ids) {
    run <- store_get_agent_run(store, reader, id, history = indexed)
    pinned <- run$pinned_inputs
    if (
      !identical(run$kind, "question") ||
        !identical(run$status, "completed") ||
        !identical(run$terminal_reason, "complete") ||
        !store_scalar_string(pinned$question) ||
        !store_scalar_string(run$response_text) ||
        !store_scalar_string(pinned$document_id) ||
        (!isTRUE(run$archived) && !is.list(pinned$history_run_ids))
    ) {
      return(NULL)
    }
    if (is.null(document)) {
      document <- store_get_document_by_id(store, reader, pinned$document_id)
    }
    # A long question can pin only a suffix. It must lead up to the
    # previous answer, on this copy, with the same destination and memory.
    prior <- as.character(unlist(pinned$history_run_ids))
    # Only replay the already validated index when the execution context has
    # expired. Never accept an archived ID as a new exchange or continuation.
    stored <- isTRUE(run$archived)
    expected <- if (
      indexed && any(vapply(previous, \(x) isTRUE(x$archived), TRUE))
    ) {
      previous
    } else {
      question_history(previous, pinned)
    }
    if (
      !answer_copy_matches(pinned, document) ||
        (!stored &&
          ((length(previous) > 0L && !length(prior)) ||
            length(prior) > length(expected) ||
            !identical(
              prior,
              utils::tail(vapply(expected, `[[`, "", "run_id"), length(prior))
            )))
    ) {
      return(NULL)
    }
    turns <- c(
      turns,
      list(
        ellmer::UserTurn(pinned$question),
        ellmer::AssistantTurn(answer_message(run, document))
      )
    )
    previous <- c(previous, list(run))
  }
  turns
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
        "reader_id text NOT NULL, id text NOT NULL, run_ids jsonb NOT NULL,",
        "root_id text GENERATED ALWAYS AS (run_ids->>0) STORED NOT NULL,",
        "title text, created_at text NOT NULL, updated_at text NOT NULL,",
        "PRIMARY KEY (reader_id, id), UNIQUE (reader_id, root_id))"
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
      "SELECT id, run_ids::text, title, created_at, updated_at FROM prototype_history",
      "WHERE reader_id = $1 ORDER BY created_at DESC"
    ),
    params = list(reader)
  )
  stats::setNames(
    lapply(seq_len(nrow(rows)), function(i) {
      item <- as.list(rows[i, ])
      item$run_ids <- jsonlite::fromJSON(item$run_ids)
      item
    }),
    rows$id
  )
}

history_index_put <- function(store, reader, item, previous = NULL) {
  if (store$mode == "memory") {
    old <- history_index(store, reader)
    if (is.null(previous)) {
      if (
        !is.null(old[[item$id]]) ||
          item$run_ids[[1L]] %in% vapply(old, \(x) x$run_ids[[1L]], "")
      ) {
        return(FALSE)
      }
    } else if (
      !identical(old[[item$id]]$title, previous$title) ||
        !identical(old[[item$id]]$run_ids, previous$run_ids)
    ) {
      return(FALSE)
    }
    store$memory$history[[reader]][[item$id]] <- item
    return(TRUE)
  }
  # Both the title and the ordered IDs must still match this tab's view.
  params <- list(
    reader,
    item$id,
    agent_run_json(as.list(item$run_ids)),
    item$title,
    item$updated_at
  )
  if (is.null(previous)) {
    return(
      DBI::dbExecute(
        store$pool,
        paste(
          "INSERT INTO prototype_history",
          "(reader_id, id, run_ids, title, updated_at, created_at)",
          "VALUES ($1,$2,$3::jsonb,$4,$5,$6) ON CONFLICT DO NOTHING"
        ),
        params = c(params, list(item$created_at))
      ) ==
        1L
    )
  }
  DBI::dbExecute(
    store$pool,
    paste(
      "UPDATE prototype_history SET run_ids = $3::jsonb, title = $4, updated_at = $5",
      "WHERE reader_id = $1 AND id = $2 AND run_ids = $6::jsonb AND title = $7"
    ),
    params = c(
      params,
      list(agent_run_json(as.list(previous$run_ids)), previous$title)
    )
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

# Rebuild linear shinychat 0.5.1 nodes from authorized, visible text only.
# Never replay an arbitrary serialized turn or saved UI payload.
history_record <- function(store, reader, item) {
  if (is.null(item) || is.na(item$title)) {
    return(NULL)
  }
  turns <- history_turns(store, reader, item$run_ids, indexed = TRUE)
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

history_backend <- function(store, reader, conflict) {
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
              !is.null(history_turns(
                store,
                reader,
                item$run_ids,
                indexed = TRUE
              ))
          },
          history_index(store, reader)
        )
        unname(lapply(items, function(item) {
          list(
            id = item$id,
            title = item$title,
            created_at = item$created_at,
            updated_at = item$updated_at,
            response_count = length(item$run_ids),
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
            seen[[id]] <- list(
              title = record$title,
              run_ids = record$values$run_ids
            )
          }
          record
        }
      },
      put = function(partition, record) {
        ids <- record$values$run_ids
        if (
          !authorized(partition) ||
            !identical(record$schema_version, 1L) ||
            !is.character(ids) ||
            !length(ids) ||
            !store_scalar_string(record$id) ||
            !store_scalar_string(record$title)
        ) {
          return(invisible(NULL))
        }
        previous <- seen[[record$id]]
        adding <- length(ids) == length(previous$run_ids) + 1L &&
          identical(utils::head(ids, -1L), previous$run_ids %||% character()) &&
          (is.null(previous) || identical(record$title, previous$title))
        renaming <- identical(record$title_source, "user") &&
          identical(previous$run_ids, ids) &&
          !identical(previous$title, record$title)
        if (!adding && !renaming) {
          return(invisible(NULL))
        }
        saved <- store_with_agent_run_reader_lock(store, reader, function(tx) {
          if (!is.null(previous)) {
            current <- history_index(tx, reader)[[record$id]]
            if (
              !identical(current$title, previous$title) ||
                !identical(current$run_ids, previous$run_ids)
            ) {
              return(FALSE)
            }
          }
          turns <- history_turns(tx, reader, ids, indexed = renaming)
          actual <- unlist(
            lapply(record$nodes, `[[`, "turns"),
            recursive = FALSE
          )
          if (
            length(turns) == 2L * length(ids) &&
              identical(unname(actual), lapply(turns, ellmer::contents_record))
          ) {
            history_index_put(
              tx,
              reader,
              list(
                id = record$id,
                run_ids = ids,
                title = record$title,
                created_at = record$created_at,
                updated_at = record$updated_at
              ),
              previous
            )
          }
        })
        if (isTRUE(saved)) {
          seen[[record$id]] <- list(title = record$title, run_ids = ids)
        } else if (
          isFALSE(saved) && !identical(previous$rejected, record$title)
        ) {
          # Switching chats can replay a rejected rename automatically.
          if (!is.null(previous)) {
            seen[[record$id]]$rejected <- record$title
          }
          conflict("save")
        }
        invisible(NULL)
      },
      delete = function(partition, id) {
        if (authorized(partition)) {
          removed <- store_with_agent_run_reader_lock(
            store,
            reader,
            function(tx) {
              item <- history_index(tx, reader)[[id]]
              previous <- seen[[id]]
              if (
                is.null(previous) ||
                  !identical(item$title, previous$title) ||
                  !identical(item$run_ids, previous$run_ids) ||
                  is.null(history_turns(
                    tx,
                    reader,
                    item$run_ids,
                    indexed = TRUE
                  ))
              ) {
                return(FALSE)
              }
              first <- store_get_agent_run(
                tx,
                reader,
                item$run_ids[[1L]],
                history = TRUE
              )
              store_delete_questions(
                tx,
                reader,
                first$pinned_inputs$document_id,
                item$run_ids,
                entire_copy = FALSE
              )
              history_index_delete(tx, reader, id)
              TRUE
            }
          )
          if (isFALSE(removed)) conflict("delete")
        }
        invisible(NULL)
      }
    )
  )$new()
}
