store_abort_entry_forbidden <- function() {
  cli::cli_abort(
    "That Feed Entry is not available in this Reader's Library.",
    class = "rill_entry_forbidden"
  )
}

store_entry_feed_for_reader <- function(store, reader_id, entry_id) {
  if (identical(store$mode, "postgres")) {
    feed_id <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT e.feed_id",
        library_from_sql(),
        "WHERE e.entry_id = $2 AND",
        library_visible_sql()
      ),
      params = list(reader_id, entry_id)
    )$feed_id
  } else {
    entries <- memory_library_entries(store, reader_id)
    feed_id <- entries$feed_id[entries$entry_id == entry_id]
  }
  if (!length(feed_id)) {
    store_abort_entry_forbidden()
  }
  feed_id[[1L]]
}

memory_state_index <- function(store, reader_id, entry_id, feed_id) {
  state <- store$memory$state
  index <- which(state$reader_id == reader_id & state$entry_id == entry_id)
  if (length(index)) {
    return(index[[1L]])
  }
  store$memory$state <- rbind(
    state,
    data.frame(
      reader_id = reader_id,
      entry_id = entry_id,
      feed_id = feed_id,
      read_at = NA_character_,
      read_reason = NA_character_,
      starred = FALSE,
      saved = FALSE,
      last_opened_at = NA_character_
    )
  )
  nrow(store$memory$state)
}

# Runs one change to a Reader's state for one Entry, given as a `changed` CTE.
postgres_change_entry_state <- function(store, params, changed) {
  result <- DBI::dbGetQuery(
    store$pool,
    paste(
      "WITH authorized AS (",
      library_entry_sql(),
      "), changed AS (",
      changed,
      ") SELECT EXISTS (SELECT 1 FROM authorized) AS authorized,",
      "EXISTS (SELECT 1 FROM changed) AS changed"
    ),
    params = params
  )
  if (!isTRUE(result$authorized[[1L]])) {
    store_abort_entry_forbidden()
  }
  isTRUE(result$changed[[1L]])
}

bulk_read_reasons <- c("bulk_all", "bulk_older_than_day")

# Reports whether the story was unread. The first reason for reading a story is
# kept, except that opening one replaces a reason that Undo could still reverse.
store_mark_opened <- function(
  store,
  reader_id,
  entry_id,
  opened_at = utc_now()
) {
  undoable <- c("manual_queue", bulk_read_reasons)
  if (identical(store$mode, "postgres")) {
    opened <- DBI::dbGetQuery(
      store$pool,
      paste(
        "WITH authorized AS (",
        library_entry_sql(),
        "), before AS (SELECT read_at FROM entry_state",
        "WHERE reader_id = $1 AND entry_id = $2)",
        "INSERT INTO entry_state",
        "(reader_id, entry_id, feed_id, read_at, read_reason, last_opened_at)",
        "SELECT $1, entry_id, feed_id, $3, 'opened', $3 FROM authorized",
        "ON CONFLICT (reader_id, entry_id) DO UPDATE SET",
        "read_at = COALESCE(entry_state.read_at, EXCLUDED.read_at),",
        "read_reason = CASE WHEN entry_state.read_at IS NULL",
        "OR entry_state.read_reason IN (",
        paste0("'", undoable, "'", collapse = ", "),
        ") THEN 'opened' ELSE entry_state.read_reason END,",
        "last_opened_at = EXCLUDED.last_opened_at",
        "RETURNING (SELECT read_at FROM before) IS NULL AS was_unread"
      ),
      params = list(reader_id, entry_id, opened_at)
    )
    if (!nrow(opened)) {
      store_abort_entry_forbidden()
    }
    return(invisible(opened$was_unread[[1L]]))
  }

  feed_id <- store_entry_feed_for_reader(store, reader_id, entry_id)
  index <- memory_state_index(store, reader_id, entry_id, feed_id)
  was_unread <- is.na(store$memory$state$read_at[[index]])
  if (was_unread) {
    store$memory$state$read_at[[index]] <- opened_at
  }
  if (was_unread || store$memory$state$read_reason[[index]] %in% undoable) {
    store$memory$state$read_reason[[index]] <- "opened"
  }
  store$memory$state$last_opened_at[[index]] <- opened_at
  invisible(was_unread)
}

store_mark_unread <- function(store, reader_id, entry_id) {
  if (identical(store$mode, "postgres")) {
    return(postgres_change_entry_state(
      store,
      list(reader_id, entry_id),
      paste(
        "UPDATE entry_state state SET read_at = NULL, read_reason = NULL",
        "FROM authorized WHERE state.reader_id = $1",
        "AND state.entry_id = authorized.entry_id",
        "AND state.read_at IS NOT NULL RETURNING state.entry_id"
      )
    ))
  }

  feed_id <- store_entry_feed_for_reader(store, reader_id, entry_id)
  index <- memory_state_index(store, reader_id, entry_id, feed_id)
  was_read <- !is.na(store$memory$state$read_at[[index]])
  store$memory$state$read_at[[index]] <- NA_character_
  store$memory$state$read_reason[[index]] <- NA_character_
  was_read
}

# Marks every unread story in a scope and returns the IDs that changed, which
# `store_restore_unread()` accepts together with `marked_at`. `as_of` comes from
# `store_library_as_of()` and leaves out stories that arrived after the Reader's
# list was read.
store_mark_entries_read <- function(
  store,
  reader_id,
  feed_id = NULL,
  before = NULL,
  reason,
  folder = NULL,
  group_ids = NULL,
  group_match = "any",
  ungrouped = FALSE,
  as_of = NULL,
  marked_at = queue_read_timestamp()
) {
  group_match <- match.arg(group_match, c("any", "all"))
  if (!rlang::is_string(reason) || !reason %in% bulk_read_reasons) {
    cli::cli_abort(
      "{.arg reason} must describe a supported bulk read action."
    )
  }

  if (identical(store$mode, "postgres")) {
    scope <- library_scope_sql(
      list(reader_id, marked_at, reason),
      feed_id = feed_id,
      folder = folder,
      group_ids = group_ids,
      group_match = group_match,
      ungrouped = ungrouped,
      before = before,
      as_of = as_of
    )
    marked <- DBI::dbGetQuery(
      store$pool,
      paste(
        "WITH authorized AS (SELECT e.entry_id, e.feed_id",
        library_from_sql(state = TRUE),
        "WHERE",
        scope$sql,
        "AND",
        library_unread_sql(),
        "FOR SHARE OF sub)",
        "INSERT INTO entry_state",
        "(reader_id, entry_id, feed_id, read_at, read_reason)",
        "SELECT $1, entry_id, feed_id, $2, $3 FROM authorized",
        "ON CONFLICT (reader_id, entry_id) DO UPDATE SET",
        "read_at = EXCLUDED.read_at, read_reason = EXCLUDED.read_reason",
        "WHERE entry_state.read_at IS NULL",
        "RETURNING entry_id"
      ),
      params = scope$parameters
    )
    return(as.character(marked$entry_id))
  }

  entries <- memory_library_entries(
    store,
    reader_id,
    feed_id = feed_id,
    folder = folder,
    group_ids = group_ids,
    group_match = group_match,
    ungrouped = ungrouped,
    before = before,
    as_of = as_of
  )
  entries <- entries[
    !entries$entry_id %in% memory_read_entry_ids(store, reader_id),
    ,
    drop = FALSE
  ]
  for (row in seq_len(nrow(entries))) {
    index <- memory_state_index(
      store,
      reader_id,
      entries$entry_id[[row]],
      entries$feed_id[[row]]
    )
    store$memory$state$read_at[[index]] <- marked_at
    store$memory$state$read_reason[[index]] <- reason
  }
  as.character(entries$entry_id)
}

# Undoes a bulk read for exactly these stories and returns the IDs it restored.
# A story that was opened, marked unread, or marked read again since then keeps
# its current state.
store_restore_unread <- function(store, reader_id, entry_ids, marked_at) {
  if (identical(store$mode, "postgres")) {
    # One JSON parameter, because a bulk change can pass PostgreSQL's limit.
    restored <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE entry_state SET read_at = NULL, read_reason = NULL",
        "WHERE reader_id = $1 AND read_at = $3 AND read_reason IN (",
        paste0("'", bulk_read_reasons, "'", collapse = ", "),
        ") AND entry_id IN (SELECT jsonb_array_elements_text($2::jsonb))",
        "RETURNING entry_id"
      ),
      params = list(
        reader_id,
        as.character(jsonlite::toJSON(as.character(entry_ids))),
        marked_at
      )
    )
    return(as.character(restored$entry_id))
  }

  state <- store$memory$state
  index <- which(
    state$reader_id == reader_id &
      state$entry_id %in% entry_ids &
      state$read_at %in% marked_at &
      state$read_reason %in% bulk_read_reasons
  )
  store$memory$state$read_at[index] <- NA_character_
  store$memory$state$read_reason[index] <- NA_character_
  as.character(state$entry_id[index])
}

# Stars or saves a story, or takes that back, and reports whether it changed.
# Callers say what they want, so repeating a request can't reverse it.
store_set_entry_flag <- function(store, reader_id, entry_id, field, value) {
  if (!field %in% c("starred", "saved")) {
    cli::cli_abort(
      "{.arg field} must be one of {.val starred} or {.val saved}, not {.val {field}}."
    )
  }

  if (identical(store$mode, "postgres")) {
    return(postgres_change_entry_state(
      store,
      list(reader_id, entry_id, value),
      paste(
        "INSERT INTO entry_state (reader_id, entry_id, feed_id,",
        field,
        ") SELECT $1, a.entry_id, a.feed_id, $3 FROM authorized a",
        "LEFT JOIN entry_state s",
        "ON s.reader_id = $1 AND s.entry_id = a.entry_id",
        paste0("WHERE COALESCE(s.", field, ", false) <> $3"),
        "ON CONFLICT (reader_id, entry_id) DO UPDATE SET",
        paste0(field, " = EXCLUDED.", field),
        paste0("WHERE entry_state.", field, " <> EXCLUDED.", field),
        "RETURNING entry_id"
      )
    ))
  }

  feed_id <- store_entry_feed_for_reader(store, reader_id, entry_id)
  index <- memory_state_index(store, reader_id, entry_id, feed_id)
  changed <- store$memory$state[[field]][[index]] != value
  store$memory$state[[field]][[index]] <- value
  changed
}

store_record_event <- function(store, event, require_new = FALSE) {
  reader_id <- event$reader_id %||% event$actor_id
  if (!store_scalar_string(reader_id)) {
    cli::cli_abort(
      "Reading History events require a Reader.",
      class = "rill_event_reader_invalid"
    )
  }
  if (identical(event$event_type, "dwell_heartbeat")) {
    return(store_add_reading_time(store, reader_id, event))
  }
  payload <- jsonlite::toJSON(
    event$payload %||% list(),
    auto_unbox = TRUE,
    null = "null"
  )

  if (identical(store$mode, "postgres")) {
    if (is.null(event$entry_id)) {
      inserted <- DBI::dbExecute(
        store$pool,
        paste(
          "INSERT INTO events",
          paste(
            "(event_id, reader_id, entry_id, feed_id, session_id, event_type,",
            "happened_at, surface, position, payload)"
          ),
          "VALUES ($1, $2, NULL, NULL, $3, $4, $5, $6, $7, $8::jsonb)",
          "ON CONFLICT (event_id) DO NOTHING"
        ),
        params = list(
          event$event_id,
          reader_id,
          event$session_id,
          event$event_type,
          event$happened_at,
          event$surface,
          as.integer(event$position %||% NA_integer_),
          payload
        )
      )
    } else {
      result <- DBI::dbGetQuery(
        store$pool,
        paste(
          paste(
            "WITH existing AS (SELECT event_id FROM events",
            "WHERE event_id = $1 AND reader_id = $2 AND entry_id = $3),"
          ),
          "authorized AS (",
          library_entry_sql("$2", "$3"),
          "),",
          "inserted AS (INSERT INTO events",
          paste(
            "(event_id, reader_id, entry_id, feed_id, session_id, event_type,",
            "happened_at, surface, position, payload)"
          ),
          paste(
            "SELECT $1, $2, entry_id, feed_id, $4, $5, $6, $7, $8, $9::jsonb",
            "FROM authorized WHERE NOT EXISTS (SELECT 1 FROM existing)"
          ),
          "ON CONFLICT (event_id) DO NOTHING RETURNING event_id)",
          paste(
            "SELECT EXISTS (SELECT 1 FROM existing) AS existing,",
            "EXISTS (SELECT 1 FROM authorized) AS authorized,",
            "EXISTS (SELECT 1 FROM inserted) AS inserted"
          )
        ),
        params = list(
          event$event_id,
          reader_id,
          event$entry_id,
          event$session_id,
          event$event_type,
          event$happened_at,
          event$surface,
          as.integer(event$position %||% NA_integer_),
          payload
        )
      )
      if (
        !isTRUE(result$existing[[1L]]) &&
          !isTRUE(result$authorized[[1L]])
      ) {
        store_abort_entry_forbidden()
      }
      inserted <- as.integer(isTRUE(result$inserted[[1L]]))
    }
    if (isTRUE(require_new) && !identical(inserted, 1L)) {
      cli::cli_abort(
        "The Reading History event ID is already in use.",
        class = "rill_event_id_conflict"
      )
    }
  } else {
    existing_index <- match(event$event_id, store$memory$events$event_id)
    existing_matches <- !is.na(existing_index) &&
      identical(
        store$memory$events$reader_id[[existing_index]],
        reader_id
      ) &&
      identical(
        store$memory$events$entry_id[[existing_index]],
        event$entry_id %||% NA_character_
      )
    if (existing_matches) {
      if (isTRUE(require_new)) {
        cli::cli_abort(
          "The Reading History event ID is already in use.",
          class = "rill_event_id_conflict"
        )
      }
      return(invisible(event))
    }
    feed_id <- if (is.null(event$entry_id)) {
      NA_character_
    } else {
      store_entry_feed_for_reader(store, reader_id, event$entry_id)
    }
    if (!is.na(existing_index)) {
      if (isTRUE(require_new)) {
        cli::cli_abort(
          "The Reading History event ID is already in use.",
          class = "rill_event_id_conflict"
        )
      }
      return(invisible(event))
    }
    row <- data.frame(
      event_id = event$event_id,
      reader_id = reader_id,
      entry_id = event$entry_id %||% NA_character_,
      feed_id = feed_id,
      session_id = event$session_id,
      event_type = event$event_type,
      happened_at = event$happened_at,
      surface = event$surface %||% NA_character_,
      position = as.integer(event$position %||% NA_integer_),
      payload = payload,
      stringsAsFactors = FALSE
    )
    store$memory$events <- rbind(store$memory$events, row)
  }
  invisible(event)
}

# Reading time is one event for each session and story. The browser reports it
# every few seconds, and a row for each report would soon outnumber the Library.
store_add_reading_time <- function(store, reader_id, event) {
  seconds <- as.integer(event$payload$dwell_seconds %||% NA_integer_)
  seconds <- if (is.na(seconds)) 0L else max(0L, seconds)
  row <- list(
    event_id = rill_id(
      "reading-time",
      reader_id,
      event$session_id,
      event$entry_id
    ),
    reader_id = reader_id,
    entry_id = event$entry_id %||% NA_character_,
    session_id = event$session_id,
    event_type = "reading_time",
    happened_at = event$happened_at,
    surface = event$surface %||% NA_character_,
    position = as.integer(event$position %||% NA_integer_)
  )

  if (identical(store$mode, "postgres")) {
    changed <- DBI::dbExecute(
      store$pool,
      paste(
        "WITH authorized AS (",
        library_entry_sql("$2", "$3"),
        ") INSERT INTO events",
        "(event_id, reader_id, entry_id, feed_id, session_id, event_type,",
        "happened_at, surface, position, payload)",
        "SELECT $1, $2, entry_id, feed_id, $4, $5, $6, $7, $8,",
        "jsonb_build_object('dwell_seconds', $9::integer) FROM authorized",
        "ON CONFLICT (event_id) DO UPDATE SET payload = jsonb_build_object(",
        "'dwell_seconds', (events.payload ->> 'dwell_seconds')::integer",
        "+ $9::integer)"
      ),
      params = c(unname(row), seconds)
    )
    if (!changed) {
      store_abort_entry_forbidden()
    }
    return(invisible(event))
  }

  row$feed_id <- store_entry_feed_for_reader(store, reader_id, row$entry_id)
  events <- store$memory$events
  index <- match(row$event_id, events$event_id)
  if (is.na(index)) {
    row$payload <- as.character(jsonlite::toJSON(
      list(dwell_seconds = seconds),
      auto_unbox = TRUE
    ))
    store$memory$events <- rbind(events, as.data.frame(row)[names(events)])
  } else {
    total <- jsonlite::fromJSON(events$payload[[index]])$dwell_seconds + seconds
    events$payload[[index]] <- as.character(jsonlite::toJSON(
      list(dwell_seconds = total),
      auto_unbox = TRUE
    ))
    store$memory$events <- events
  }
  invisible(event)
}
