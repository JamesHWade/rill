# A Reader who has opened or turned down a pick has started that Orientation. It
# then stays, so the picks don't change halfway through them. New picks made in
# the meantime wait.

# With picks left, a day's gap is as long as anyone comes back to them. Once
# they're finished, an hour covers the last story and what the Reader says about
# them.
orientation_hold_seconds <- function(open_picks) {
  if (open_picks) 18 * 3600 else 3600
}

# When the Reader last opened or turned down one of these picks, or NULL.
# Opening the same story from the queue doesn't count, and neither does a pick
# they took back.
store_orientation_touched_at <- function(store, reader_id, orientation) {
  opened_at <- if (identical(store$mode, "postgres")) {
    DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT max(happened_at) AS opened_at FROM events",
        "WHERE reader_id = $1 AND happened_at >= $2",
        "AND event_type = 'entry_opened' AND surface = 'orientation'",
        "AND payload ->> 'revision_id' = $3"
      ),
      params = list(
        reader_id,
        orientation$evaluated_at,
        orientation$revision_id
      )
    )$opened_at
  } else {
    events <- store$memory$events
    events <- events[
      events$reader_id == reader_id &
        events$event_type == "entry_opened" &
        events$surface %in% "orientation",
      ,
      drop = FALSE
    ]
    revisions <- vapply(
      events$payload,
      \(payload) jsonlite::fromJSON(payload)$revision_id %||% "",
      character(1)
    )
    events$happened_at[revisions == orientation$revision_id]
  }
  dismissed_at <- lapply(
    Filter(
      \(dismissal) identical(dismissal$revision_id, orientation$revision_id),
      orientation$dismissals %||% list()
    ),
    `[[`,
    "dismissed_at"
  )
  touched <- c(
    as.numeric(as.POSIXct(opened_at, tz = "UTC")),
    vapply(dismissed_at, as.numeric, numeric(1))
  )
  touched <- touched[!is.na(touched)]
  if (length(touched)) {
    as.POSIXct(max(touched), origin = "1970-01-01", tz = "UTC")
  }
}

# Until when this Orientation stays, or NULL.
orientation_held_until <- function(touched_at, picks, now = Sys.time()) {
  if (is.null(touched_at)) {
    return(NULL)
  }
  until <- touched_at +
    orientation_hold_seconds(length(orientation_open_picks(picks)) > 0L)
  if (until > now) until
}

# The new picks that are waiting, as far as they can still be read: one the
# Reader has read in the meantime isn't new. What they turned down is what the
# current Orientation says now, because they may have taken it back.
orientation_waiting_picks <- function(store, reader_id, orientation) {
  waiting <- orientation$waiting
  waiting$dismissals <- orientation$dismissals
  orientation_open_picks(orientation_picks(store, reader_id, waiting))
}

orientation_merged_dismissals <- function(dismissals, more) {
  bases <- \(items) vapply(items, `[[`, character(1), "basis_hash")
  c(
    dismissals,
    Filter(\(item) !item$basis_hash %in% bases(dismissals), more)
  )
}

# The sessions with the Reader on the Orientation page right now. New picks wait
# for all of them, wherever the check was started, and every session learns when
# the last one leaves.
orientation_sessions <- function(store, reader_id) {
  readers <- store$orientation_readers
  if (is.null(readers[[reader_id]])) {
    readers[[reader_id]] <- shiny::reactiveVal(character())
  }
  readers[[reader_id]]
}

orientation_set_in_use <- function(store, reader_id, session_id, in_use) {
  sessions <- orientation_sessions(store, reader_id)
  # The order stays the same, or two sessions would keep waking each other.
  change <- if (in_use) union else setdiff
  sessions(change(shiny::isolate(sessions()), session_id))
  invisible(in_use)
}

orientation_in_use <- function(store, reader_id) {
  length(orientation_sessions(store, reader_id)()) > 0L
}

# Put the waiting Orientation in place of the one the Reader has now. Returns
# what they have then, or NULL when there was nothing to show.
store_show_waiting_orientation <- function(
  store,
  reader_id,
  revision_id,
  shown_at = Sys.time()
) {
  if (identical(store$mode, "postgres") && inherits(store$pool, "Pool")) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      store_show_waiting_orientation(
        structure(
          list(mode = "postgres", pool = connection),
          class = "rill_store"
        ),
        reader_id,
        revision_id,
        shown_at = shown_at
      )
    }))
  }

  current <- store_get_orientation(store, reader_id, lock = TRUE)
  waiting <- current$waiting
  if (!identical(waiting$revision_id, revision_id)) {
    return(NULL)
  }
  picks <- orientation_waiting_picks(store, reader_id, current)
  shown <- if (length(picks) || !length(waiting$cards)) {
    waiting$cards <- lapply(picks, orientation_card)
    waiting$dismissals <- current$dismissals
    waiting
  } else {
    # Every new pick has been read or replaced since.
    current["waiting"] <- list(NULL)
    current
  }
  shown$updated_at <- as.POSIXct(shown_at, tz = "UTC")
  store_save_orientation(store, shown)
}
