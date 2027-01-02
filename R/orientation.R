# The Reader's unread stories, newest first. Few Readers have more than this, and
# the page says how many weren't checked when they do.
orientation_candidate_limit <- function() {
  150L
}

# Stories given a Reading Copy in one go, so that a page never waits on hundreds.
orientation_preparation_limit <- function() {
  36L
}

orientation_card_limit <- function() {
  3L
}

orientation_theme_limit <- function() {
  5L
}

new_rill_orientation <- function(
  reader_id,
  boundary,
  question,
  introduction = NULL,
  cards,
  agent_run_id,
  evaluated_at = Sys.time(),
  status = NULL,
  policy_version = "orientation-v2",
  dismissals = list(),
  themes = list()
) {
  orientation_id <- rill_id("orientation", reader_id)
  revision_id <- rill_id(
    "orientation-revision",
    reader_id,
    boundary$hash,
    agent_run_id
  )
  cards <- lapply(cards, function(card) {
    basis_hash <- orientation_card_basis(
      reader_id,
      card$entry_id,
      card$document_id
    )
    card$basis_hash <- basis_hash
    card$card_id <- rill_id("orientation-card", orientation_id, basis_hash)
    card$rationale_hash <- orientation_card_rationale(card)
    card
  })
  themes <- lapply(themes, function(theme) {
    theme$entry_ids <- as.character(unlist(
      theme$entry_ids %||% list(),
      use.names = FALSE
    ))
    theme$theme_id <- rill_id(
      "orientation-theme",
      orientation_id,
      theme$name,
      theme$note,
      theme$entry_ids
    )
    theme
  })
  status <- status %||%
    if (length(cards)) {
      paste(
        length(cards),
        if (length(cards) == 1L) {
          "pick is ready."
        } else {
          "picks are ready."
        }
      )
    } else {
      "Nothing stands out right now."
    }
  structure(
    list(
      orientation_id = orientation_id,
      revision_id = revision_id,
      reader_id = reader_id,
      boundary = boundary,
      question = question,
      introduction = introduction,
      status = status,
      cards = cards,
      themes = themes,
      agent_run_id = agent_run_id,
      evaluated_at = as.POSIXct(evaluated_at, tz = "UTC"),
      updated_at = as.POSIXct(evaluated_at, tz = "UTC"),
      policy_version = policy_version,
      dismissals = dismissals,
      waiting = NULL
    ),
    class = c("rill_orientation", "list")
  )
}

orientation_card_basis <- function(reader_id, entry_id, document_id) {
  rill_id("orientation-card-basis", reader_id, entry_id, document_id)
}

# Everything the agent said about a story, so an action names exactly what the
# Reader saw. Cards from before notes keep the hash they were saved with.
orientation_card_rationale <- function(card) {
  parts <- list(
    "orientation-rationale",
    card$interpretation,
    card$why_now,
    card$evidence
  )
  if (length(card$notes)) {
    parts <- c(parts, list(canonical_json(card$notes)))
  }
  do.call(rill_id, parts)
}

prepare_orientation_documents <- function(
  store,
  reader_id,
  limit = orientation_preparation_limit()
) {
  entries <- store_list_entries(
    store,
    reader_id,
    view = "unread",
    limit = 500L,
    sort = "newest",
    include_content = FALSE
  )
  documents <- store_list_documents(
    store,
    reader_id,
    entries$entry_id,
    include_text = FALSE
  )
  # A shared copy of a link would tell other Readers about it (ADR 0033).
  pending <- setdiff(
    entries$entry_id[entries$feed_id != capture_feed()$feed_id],
    names(documents)
  )
  limit <- as.integer(limit)
  prepared <- character()
  for (entry_id in pending) {
    if (length(prepared) >= limit) {
      break
    }
    entry <- store_get_entry(store, reader_id, entry_id)
    if (is.null(entry)) {
      next
    }
    document <- tryCatch(
      document_fallback(entry, reason = "orientation-feed-copy"),
      rill_document_invalid = \(error) NULL
    )
    if (is.null(document)) {
      next
    }
    saved <- store_save_document_if_missing_head(store, reader_id, document)
    if (isTRUE(saved$created)) {
      prepared <- c(prepared, document$document_id)
    }
  }

  list(
    total = nrow(entries),
    ready = length(documents),
    prepared = length(prepared),
    document_ids = unname(prepared)
  )
}

orientation_unread_window <- function() {
  500L
}

# The Reading Copies of the newest unread stories, without dismissed ones.
orientation_candidate_documents <- function(
  store,
  reader_id,
  limit,
  dismissals,
  include_text
) {
  field <- \(name) vapply(dismissals, `[[`, character(1), name)
  if (identical(store$mode, "postgres")) {
    query <- function(recent) {
      DBI::dbGetQuery(
        store$pool,
        paste(
          "WITH unread AS MATERIALIZED (SELECT e.entry_id,",
          entry_date_sql(),
          "AS effective_at,",
          library_document_sql(),
          "AS document_id",
          library_from_sql(state = TRUE),
          library_document_joins_sql(),
          "WHERE",
          library_visible_sql(),
          "AND",
          library_unread_sql(),
          if (recent) paste("AND", library_recent_sql(entry_date_sql())),
          "ORDER BY",
          entry_sort_sql("newest", indexed = recent),
          "LIMIT",
          if (recent) 3L * limit else max(orientation_unread_window(), limit),
          "), dismissed AS (",
          "SELECT * FROM jsonb_to_recordset($2::jsonb)",
          "AS dismissed(entry_id text, document_id text))",
          "SELECT",
          document_columns_sql(include_text),
          "FROM (SELECT * FROM unread WHERE document_id IS NOT NULL",
          "AND (entry_id, document_id) NOT IN",
          "(SELECT entry_id, document_id FROM dismissed)",
          "ORDER BY effective_at DESC, entry_id LIMIT",
          limit,
          ") candidate JOIN documents d USING (document_id)",
          "ORDER BY candidate.effective_at DESC, candidate.entry_id"
        ),
        params = list(
          reader_id,
          as.character(jsonlite::toJSON(data.frame(
            entry_id = field("entry_id"),
            document_id = field("document_id")
          )))
        )
      )
    }
    rows <- query(recent = TRUE)
    if (nrow(rows) < limit) {
      rows <- query(recent = FALSE)
    }
    return(lapply(
      seq_len(nrow(rows)),
      \(index) document_from_store_row(rows[index, , drop = FALSE])
    ))
  }

  entries <- store_list_entries(
    store,
    reader_id,
    view = "unread",
    limit = max(orientation_unread_window(), limit),
    sort = "newest",
    include_content = FALSE
  )
  documents <- store_list_documents(
    store,
    reader_id,
    entries$entry_id,
    include_text = include_text
  )
  utils::head(
    Filter(
      \(document) !document$document_id %in% field("document_id"),
      unname(documents[intersect(entries$entry_id, names(documents))])
    ),
    limit
  )
}

# Everything but an Orientation run needs only identities and labels, so article
# text is left out unless `include_text` asks for it.
orientation_candidates <- function(
  store,
  reader_id,
  limit = orientation_candidate_limit(),
  dismissals = NULL,
  include_text = TRUE
) {
  dismissals <- dismissals %||%
    store_get_orientation(store, reader_id)$dismissals %||%
    list()
  documents <- orientation_candidate_documents(
    store,
    reader_id,
    limit = as.integer(limit),
    dismissals = dismissals,
    include_text = include_text
  )
  entries <- store_list_entries(
    store,
    reader_id,
    view = "all",
    limit = max(1L, length(documents)),
    include_content = FALSE,
    entry_ids = vapply(documents, `[[`, character(1), "entry_id")
  )
  candidates <- lapply(documents, function(document) {
    entry <- entries[entries$entry_id == document$entry_id, , drop = FALSE]
    list(
      entry = as.list(entry),
      document = document,
      basis_hash = orientation_card_basis(
        reader_id,
        document$entry_id,
        document$document_id
      ),
      dismissed = FALSE
    )
  })
  structure(
    rill_orientation_bounded_candidates(Filter(
      \(candidate) length(candidate$entry$entry_id) == 1L,
      candidates
    )),
    unread_total = sum(
      store_list_feeds(store, reader_id, active_only = FALSE)$unread_count
    )
  )
}

orientation_unread_total <- function(candidates) {
  as.integer(attr(candidates, "unread_total", exact = TRUE) %||% 0L)
}

orientation_boundary <- function(candidates) {
  identities <- lapply(candidates, function(candidate) {
    document <- candidate$document
    list(
      entry_id = as.character(candidate$entry$entry_id),
      document_id = document$document_id %||% NULL,
      document_content_hash = document$content_hash %||% NULL,
      document_record_hash = document$record_hash %||% NULL,
      basis_hash = candidate$basis_hash %||% NULL,
      dismissed = isTRUE(candidate$dismissed)
    )
  })
  document_ids <- vapply(
    Filter(\(candidate) !is.null(candidate$document), candidates),
    \(candidate) candidate$document$document_id,
    character(1)
  )

  list(
    hash = rill_id("orientation-boundary", canonical_json(identities)),
    document_ids = unname(document_ids),
    candidate_count = length(candidates),
    candidates = identities
  )
}

orientation_state_token <- function(state) {
  picks <- vapply(
    state$orientation$picks %||% list(),
    \(pick) paste(pick$basis_hash, pick$state, pick$document$document_id),
    character(1)
  )
  themes <- vapply(
    state$orientation$themes %||% list(),
    \(theme) paste(theme$theme_id, length(theme$entry_ids)),
    character(1)
  )
  rill_id(
    "orientation-state",
    state$orientation$revision_id %||% "",
    state$orientation$waiting$revision_id %||% "",
    state$boundary$hash,
    state$unread_total %||% 0L,
    paste(picks, collapse = "\u241f"),
    paste(themes, collapse = "\u241f")
  )
}

store_orientation_polled_state <- function(store, reader_id) {
  state <- if (!identical(store$mode, "postgres")) {
    orientation_status(store, reader_id)
  }
  # Read the hosted token first: a concurrent change must trigger another poll,
  # not be remembered as already reflected in an older state.
  token <- tryCatch(
    store_orientation_poll_token(store, reader_id, state),
    error = \(error) NA_character_
  )
  state <- state %||% orientation_status(store, reader_id)
  list(state = state, token = token)
}

store_orientation_poll_token <- function(store, reader_id, state = NULL) {
  if (!identical(store$mode, "postgres")) {
    state <- state %||% orientation_status(store, reader_id)
    return(orientation_state_token(state))
  }

  # An open session asks every few seconds, so this has to cost far less than the
  # state it guards. Read stories, arrivals, Subscriptions, the last story to grow
  # too old for Unread, and the old ones kept there stand in for the unread total.
  # Only the newest unread stories and the picks, which may be read, are watched
  # for a new copy.
  rows <- DBI::dbGetQuery(
    store$pool,
    paste(
      "SELECT md5(concat_ws('|',",
      "(SELECT concat(revision_id, extract(epoch FROM updated_at))",
      "FROM orientations WHERE reader_id = $1),",
      "(SELECT count(*) FROM entry_state",
      "WHERE reader_id = $1 AND read_at IS NOT NULL),",
      "(SELECT concat(count(*), max(updated_at)) FROM subscriptions",
      "WHERE reader_id = $1 AND status = 'active'),",
      "(SELECT e.inserted_at",
      library_from_sql(),
      "WHERE",
      library_followed_sql(),
      "ORDER BY e.inserted_at DESC LIMIT 1),",
      "(SELECT max(",
      entry_date_sql(),
      ") FROM entries e WHERE",
      entry_date_sql(),
      "<",
      unread_cutoff_sql(),
      "),",
      "(SELECT count(*) FROM entries e",
      library_state_sql(),
      "WHERE e.entry_id IN (SELECT entry_id FROM entry_state kept",
      "WHERE kept.reader_id = $1 AND kept.read_at IS NULL AND",
      kept_state_sql("kept"),
      "UNION SELECT entry_id FROM documents WHERE reader_id = $1",
      "UNION SELECT entry_id FROM sent_links WHERE reader_id = $1)",
      "AND s.read_at IS NULL AND",
      entry_date_sql(),
      "<",
      unread_cutoff_sql(),
      "),",
      "(SELECT string_agg(COALESCE(document_id, ''), ',') FROM (SELECT",
      library_document_sql(),
      "AS document_id",
      library_from_sql(state = TRUE),
      library_document_joins_sql(),
      "WHERE",
      library_visible_sql(),
      "AND",
      library_unread_sql(),
      "AND",
      library_recent_sql(entry_date_sql()),
      "ORDER BY",
      entry_sort_sql("newest"),
      "LIMIT",
      orientation_candidate_limit(),
      ") watched),",
      "(SELECT string_agg(COALESCE(document_id, ''), ',' ORDER BY entry_id)",
      "FROM (SELECT e.entry_id,",
      library_document_sql(),
      "AS document_id",
      library_from_sql(),
      library_document_joins_sql(),
      "WHERE",
      library_visible_sql(),
      "AND e.entry_id IN (SELECT card ->> 'entry_id' FROM orientations o,",
      "jsonb_array_elements(COALESCE(o.payload -> 'cards', '[]'::jsonb)) card",
      "WHERE o.reader_id = $1)) picked)",
      ")) AS poll_token"
    ),
    params = list(reader_id)
  )
  rows$poll_token[[1L]]
}

# Every pick the Reader can still see, and what became of it: `open`, `read`, or
# `dismissed`. A pick keeps its place once it is finished with, so the page
# doesn't change under the Reader. Before that, one whose story left Unread, or
# whose copy was replaced, is dropped.
orientation_picks <- function(store, reader_id, orientation) {
  cards <- orientation$cards %||% list()
  if (!length(cards)) {
    return(list())
  }
  entry_ids <- vapply(cards, `[[`, character(1), "entry_id")
  listed <- function(view) {
    store_list_entries(
      store,
      reader_id,
      view = view,
      limit = length(cards),
      include_content = FALSE,
      entry_ids = entry_ids
    )
  }
  # Unread comes first, so a story read in between counts as read, not as gone.
  unread_ids <- listed("unread")$entry_id
  entries <- listed("all")
  documents <- store_list_documents(
    store,
    reader_id,
    entry_ids,
    include_text = FALSE
  )
  dismissed <- vapply(
    orientation$dismissals %||% list(),
    `[[`,
    character(1),
    "basis_hash"
  )
  picks <- lapply(cards, function(card) {
    entry <- as.list(entries[entries$entry_id == card$entry_id, , drop = FALSE])
    document <- documents[[card$entry_id]]
    if (length(entry$entry_id) != 1L || is.null(document)) {
      return(NULL)
    }
    current <- identical(document$document_id, card$document_id)
    state <- if (card$basis_hash %in% dismissed) {
      "dismissed"
    } else if (store_scalar_string(as.character(entry$read_at))) {
      "read"
    } else if (current && card$entry_id %in% unread_ids) {
      "open"
    } else {
      return(NULL)
    }
    c(
      card,
      list(
        state = state,
        current = current,
        entry = entry,
        document = document
      )
    )
  })
  Filter(Negate(is.null), picks)
}

# The agent's part of a pick, without what Rill looked up to show it.
orientation_card <- function(pick) {
  pick[setdiff(names(pick), c("state", "current", "entry", "document"))]
}

orientation_open_picks <- function(picks) {
  Filter(\(pick) identical(pick$state, "open"), picks)
}

orientation_progress <- function(picks) {
  if (!length(picks)) {
    return("The last picks are no longer current.")
  }
  open <- length(orientation_open_picks(picks))
  if (open) {
    return(paste(open, if (open == 1L) "pick left." else "picks left."))
  }
  "You're through these picks."
}

orientation_status <- function(
  store,
  reader_id,
  limit = orientation_candidate_limit(),
  include_text = FALSE,
  now = Sys.time()
) {
  orientation <- store_get_orientation(store, reader_id)
  candidates <- orientation_candidates(
    store,
    reader_id,
    limit = limit,
    dismissals = orientation$dismissals %||% list(),
    include_text = include_text
  )
  boundary <- orientation_boundary(candidates)
  unread_total <- orientation_unread_total(candidates)
  if (is.null(orientation)) {
    return(list(
      orientation = NULL,
      candidates = candidates,
      boundary = boundary,
      unread_total = unread_total,
      due = orientation_is_due(NULL, list(), candidates),
      held_until = NULL,
      waiting = NULL,
      invalid_document_ids = character()
    ))
  }

  document_ids <- \(cards) vapply(cards, `[[`, character(1), "document_id")
  picked <- document_ids(orientation$cards)
  picks <- orientation_picks(store, reader_id, orientation)
  held_until <- orientation_held_until(
    store_orientation_touched_at(store, reader_id, orientation),
    picks,
    now = now
  )
  due <- orientation_is_due(
    orientation,
    picks,
    candidates,
    held = !is.null(held_until)
  )
  waiting <- if (!is.null(orientation$waiting)) {
    orientation_waiting_picks(store, reader_id, orientation)
  }
  orientation$picks <- picks
  orientation$cards <- lapply(orientation_open_picks(picks), orientation_card)
  if (length(orientation$cards) < length(picked)) {
    orientation$status <- orientation_progress(picks)
  }
  orientation$themes <- orientation_live_themes(
    orientation$themes %||% list(),
    candidates,
    orientation$cards
  )

  list(
    orientation = orientation,
    candidates = candidates,
    boundary = boundary,
    unread_total = unread_total,
    due = due,
    held_until = held_until,
    waiting = waiting,
    invalid_document_ids = unname(setdiff(
      picked,
      document_ids(orientation$cards)
    ))
  )
}

# Each check costs the Reader money, so it takes more than a different set of
# unread stories: reading one changes that set too. Finishing the picks isn't a
# reason either, because the Reader can ask for more. Rill checks again when
# enough stories have arrived, or when none of its picks can be shown. A `held`
# Orientation is one the Reader has started (see `orientation_held_until()`).
orientation_is_due <- function(orientation, picks, candidates, held = FALSE) {
  if (!length(candidates)) {
    return(FALSE)
  }
  if (is.null(orientation) || (length(orientation$cards) && !length(picks))) {
    return(TRUE)
  }
  if (held) {
    return(FALSE)
  }
  arrived <- length(orientation_arrivals(orientation, candidates))
  arrived >= if (length(picks)) orientation_arrival_limit() else 1L
}

# Stories that came in since Rill last checked.
orientation_arrivals <- function(orientation, candidates) {
  checked <- vapply(
    orientation$boundary$candidates,
    \(candidate) as.character(candidate$entry_id),
    character(1)
  )
  # Stories that arrived while Rill was still checking count as well.
  since <- orientation$evaluated_at - rill_orientation_wall_time_seconds()
  Filter(
    function(candidate) {
      !as.character(candidate$entry$entry_id) %in% checked &&
        as.POSIXct(candidate$entry$inserted_at, tz = "UTC") > since
    },
    candidates
  )
}

orientation_arrival_limit <- function() {
  3L
}

# Seconds until Rill may check again without being asked.
orientation_cooldown <- function(store, reader_id, now = Sys.time()) {
  latest <- store_get_latest_agent_run(store, reader_id, "orientation")
  if (is.null(latest) || !latest$status %in% c("completed", "failed")) {
    return(0)
  }
  ended_at <- as.POSIXct(latest$terminal_at, tz = "UTC")
  max(0, 30 * 60 - as.numeric(difftime(now, ended_at, units = "secs")))
}

orientation_live_themes <- function(themes, candidates, cards) {
  active_entry_ids <- vapply(
    candidates,
    \(candidate) as.character(candidate$entry$entry_id %||% ""),
    character(1)
  )
  card_entry_ids <- vapply(cards, \(card) card$entry_id %||% "", character(1))
  eligible <- setdiff(active_entry_ids, card_entry_ids)
  themes <- lapply(themes, function(theme) {
    theme$entry_ids <- intersect(as.character(theme$entry_ids), eligible)
    theme
  })
  Filter(\(theme) length(theme$entry_ids) > 0L, themes)
}

orientation_processing_note <- function(
  store,
  orientation,
  config,
  destination_state = NULL,
  preparing = FALSE
) {
  if (isTRUE(config$demo_mode)) {
    return(
      "Demo sample \u00b7 no story text was sent to a model."
    )
  }

  destination <- rill_agent_data_destination(
    config$agent_model,
    config$agent_base_url %||% ""
  )
  if (isTRUE(preparing)) {
    return(paste0("Checking your unread stories with ", destination, "."))
  }
  if (!is.null(orientation)) {
    run <- store_get_agent_run(
      store,
      orientation$reader_id,
      orientation$agent_run_id
    )
    produced_by <- run$pinned_inputs$data_destination
    if (!is.null(produced_by)) {
      model <- run$pinned_inputs$model
      return(paste0(
        "Picked by ",
        if (store_scalar_string(model)) paste(model, "through "),
        produced_by,
        "."
      ))
    }
  }
  destination_state <- destination_state %||%
    orientation_destination_state(store, config$actor_id, config)
  if (isTRUE(destination_state$enabled)) {
    return(paste0("Orientation is on for ", destination, "."))
  }
  if (!isTRUE(destination_state$available)) {
    return("Orientation is off for this installation.")
  }
  if (isTRUE(destination_state$needs_confirmation)) {
    return(paste0(
      "Orientation is off until you confirm ",
      destination,
      " in the sidebar."
    ))
  }
  paste0("Orientation is off for ", destination, ".")
}

store_save_orientation <- function(store, orientation) {
  validate_orientation(store, orientation)
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "INSERT INTO orientations (",
        paste(
          "reader_id, orientation_id, revision_id, boundary_hash,",
          "evaluation_run_id, evaluated_at, updated_at, payload"
        ),
        ") VALUES ($1, $2, $3, $4, $5, $6, $7, $8::jsonb)",
        "ON CONFLICT (reader_id) DO UPDATE SET",
        paste(
          "orientation_id = EXCLUDED.orientation_id,",
          "revision_id = EXCLUDED.revision_id,",
          "boundary_hash = EXCLUDED.boundary_hash,",
          "evaluation_run_id = EXCLUDED.evaluation_run_id,",
          "evaluated_at = EXCLUDED.evaluated_at,",
          "updated_at = EXCLUDED.updated_at,",
          "payload = EXCLUDED.payload"
        )
      ),
      params = list(
        orientation$reader_id,
        orientation$orientation_id,
        orientation$revision_id,
        orientation$boundary$hash,
        orientation$agent_run_id,
        orientation$evaluated_at,
        orientation$updated_at,
        orientation_json(orientation_payload(orientation))
      )
    )
    return(orientation)
  }

  store$memory$orientations[[orientation$reader_id]] <- orientation
  orientation
}

store_get_orientation <- function(store, reader_id, lock = FALSE) {
  if (identical(store$mode, "postgres")) {
    suffix <- if (isTRUE(lock)) " FOR UPDATE" else ""
    rows <- DBI::dbGetQuery(
      store$pool,
      paste0("SELECT * FROM orientations WHERE reader_id = $1", suffix),
      params = list(reader_id)
    )
    if (!nrow(rows)) {
      return(NULL)
    }
    return(orientation_from_row(rows[1L, , drop = FALSE]))
  }

  store$memory$orientations[[reader_id]] %||% NULL
}

orientation_payload <- function(orientation) {
  waiting <- orientation$waiting
  list(
    boundary = orientation$boundary,
    question = orientation$question,
    introduction = orientation$introduction,
    status = orientation$status,
    cards = orientation$cards,
    themes = orientation$themes %||% list(),
    policy_version = orientation$policy_version,
    dismissals = lapply(orientation$dismissals, function(dismissal) {
      dismissal$dismissed_at <- orientation_exact_time(dismissal$dismissed_at)
      dismissal
    }),
    waiting = if (!is.null(waiting)) {
      c(
        list(
          revision_id = waiting$revision_id,
          agent_run_id = waiting$agent_run_id,
          evaluated_at = orientation_exact_time(waiting$evaluated_at)
        ),
        orientation_payload(waiting)
      )
    }
  )
}

# JSON would drop the fraction of a second, which tells what came first when the
# Reader acts just after a check starts.
orientation_exact_time <- function(time) {
  format(time, "%Y-%m-%d %H:%M:%OS6", tz = "UTC")
}

orientation_json <- function(value) {
  as.character(jsonlite::toJSON(
    value,
    auto_unbox = TRUE,
    null = "null",
    digits = NA
  ))
}

orientation_records <- function(records, identity_field) {
  if (is.null(records) || !length(records)) {
    return(list())
  }
  if (!is.list(records)) {
    orientation_abort("Orientation JSON contains an invalid record collection.")
  }
  if (!is.null(names(records)) && identity_field %in% names(records)) {
    return(list(records))
  }
  records
}

orientation_from_row <- function(row) {
  payload <- jsonlite::fromJSON(
    as.character(row$payload[[1L]]),
    simplifyVector = FALSE
  )
  identity <- list(
    orientation_id = row$orientation_id[[1L]],
    revision_id = row$revision_id[[1L]],
    reader_id = row$reader_id[[1L]],
    agent_run_id = row$evaluation_run_id[[1L]],
    evaluated_at = row$evaluated_at[[1L]],
    updated_at = row$updated_at[[1L]]
  )
  orientation <- orientation_from_payload(payload, identity)
  waiting <- payload$waiting
  if (!is.null(waiting)) {
    identity$revision_id <- waiting$revision_id
    identity$agent_run_id <- waiting$agent_run_id
    identity$evaluated_at <- as.POSIXct(waiting$evaluated_at, tz = "UTC")
    identity$updated_at <- identity$evaluated_at
    orientation$waiting <- orientation_from_payload(waiting, identity)
  }
  orientation
}

orientation_from_payload <- function(payload, identity) {
  payload$boundary$document_ids <- as.character(unlist(
    payload$boundary$document_ids %||% list(),
    use.names = FALSE
  ))
  payload$boundary$candidate_count <- as.integer(
    payload$boundary$candidate_count %||% 0L
  )
  payload$boundary$candidates <- orientation_records(
    payload$boundary$candidates,
    "entry_id"
  )
  cards <- orientation_records(payload$cards, "document_id")
  themes <- lapply(
    orientation_records(payload$themes, "theme_id"),
    function(theme) {
      theme$entry_ids <- as.character(unlist(
        theme$entry_ids %||% list(),
        use.names = FALSE
      ))
      theme
    }
  )
  dismissals <- orientation_records(payload$dismissals, "basis_hash")

  structure(
    list(
      orientation_id = identity$orientation_id,
      revision_id = identity$revision_id,
      reader_id = identity$reader_id,
      boundary = payload$boundary,
      question = payload$question,
      introduction = payload$introduction,
      status = payload$status,
      cards = cards,
      themes = themes,
      agent_run_id = identity$agent_run_id,
      evaluated_at = identity$evaluated_at,
      updated_at = identity$updated_at,
      policy_version = payload$policy_version,
      dismissals = lapply(dismissals, function(dismissal) {
        dismissal$dismissed_at <- as.POSIXct(
          as.character(dismissal$dismissed_at),
          tz = "UTC"
        )
        dismissal
      }),
      waiting = NULL
    ),
    class = c("rill_orientation", "list")
  )
}

store_select_orientation_card <- function(
  store,
  reader_id,
  orientation_id,
  revision_id,
  card_id,
  entry_id,
  document_id,
  basis_hash,
  rationale_hash,
  event_id,
  session_id,
  selected_at = Sys.time(),
  lock = FALSE
) {
  if (
    identical(store$mode, "postgres") &&
      inherits(store$pool, "Pool") &&
      !isTRUE(lock)
  ) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      DBI::dbExecute(
        connection,
        "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE"
      )
      transaction_store <- structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      )
      store_select_orientation_card(
        transaction_store,
        reader_id = reader_id,
        orientation_id = orientation_id,
        revision_id = revision_id,
        card_id = card_id,
        entry_id = entry_id,
        document_id = document_id,
        basis_hash = basis_hash,
        rationale_hash = rationale_hash,
        event_id = event_id,
        session_id = session_id,
        selected_at = selected_at,
        lock = TRUE
      )
    }))
  }

  orientation <- store_get_orientation(store, reader_id, lock = lock)
  if (is.null(orientation)) {
    orientation_abort("There is no current Orientation for this Reader.")
  }
  if (
    !identical(orientation$orientation_id, orientation_id) ||
      !identical(orientation$revision_id, revision_id)
  ) {
    orientation_abort("That Orientation revision is no longer current.")
  }
  stored_cards <- Filter(
    function(card) {
      identical(card$card_id, card_id) &&
        identical(card$entry_id, entry_id) &&
        identical(card$document_id, document_id) &&
        identical(card$basis_hash, basis_hash) &&
        identical(card$rationale_hash, rationale_hash)
    },
    orientation$cards
  )
  if (length(stored_cards) != 1L) {
    orientation_abort("That Orientation card is no longer current.")
  }
  card <- stored_cards[[1L]]

  if (identical(store$mode, "postgres")) {
    entry <- DBI::dbGetQuery(
      store$pool,
      "SELECT entry_id FROM entries WHERE entry_id = $1 FOR UPDATE",
      params = list(card$entry_id)
    )
    if (nrow(entry) != 1L) {
      orientation_abort("That Orientation card is no longer current.")
    }
    head <- DBI::dbGetQuery(
      store$pool,
      paste(
        paste(
          "SELECT COALESCE(selected.document_id, public.document_id)",
          "AS document_id FROM entries e"
        ),
        paste(
          "LEFT JOIN reader_document_selections selected",
          "ON selected.reader_id = $1 AND selected.entry_id = e.entry_id"
        ),
        paste(
          "LEFT JOIN public_document_heads public",
          "ON public.entry_id = e.entry_id"
        ),
        "WHERE e.entry_id = $2"
      ),
      params = list(reader_id, card$entry_id)
    )
    if (
      nrow(head) != 1L ||
        !identical(as.character(head$document_id[[1L]]), card$document_id)
    ) {
      orientation_abort("That Orientation card is no longer current.")
    }
    DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT entry_id FROM entry_state",
        "WHERE reader_id = $1 AND entry_id = $2 FOR UPDATE"
      ),
      params = list(reader_id, card$entry_id)
    )
  }

  # A finished pick can be opened again; a dismissed one has to be restored.
  picks <- Filter(
    \(pick) identical(pick$card_id, card_id),
    orientation_picks(store, reader_id, orientation)
  )
  if (
    length(picks) != 1L ||
      !isTRUE(picks[[1L]]$current) ||
      !picks[[1L]]$state %in% c("open", "read")
  ) {
    orientation_abort("That Orientation card is no longer current.")
  }

  position <- match(
    card$card_id,
    vapply(orientation$cards, `[[`, character(1), "card_id")
  )
  provenance <- list(
    orientation_id = orientation$orientation_id,
    revision_id = orientation$revision_id,
    card_id = card$card_id,
    entry_id = card$entry_id,
    document_id = card$document_id,
    basis_hash = card$basis_hash,
    rationale_hash = card$rationale_hash,
    agent_run_id = orientation$agent_run_id,
    role = card$role %||% NULL,
    frame = card$frame %||% NULL,
    interpretation = card$interpretation,
    why_now = card$why_now,
    evidence = card$evidence,
    notes = card$notes %||% list(),
    boundary_hash = orientation$boundary$hash,
    evaluated_at = format(
      orientation$evaluated_at,
      tz = "UTC",
      usetz = TRUE
    ),
    policy_version = orientation$policy_version
  )
  event <- list(
    event_id = orientation_string(event_id, "event_id"),
    reader_id = reader_id,
    entry_id = card$entry_id,
    session_id = orientation_string(session_id, "session_id"),
    event_type = "entry_opened",
    happened_at = selected_at,
    surface = "orientation",
    position = as.integer(position),
    payload = provenance
  )
  previous_state <- if (identical(store$mode, "memory")) {
    store$memory$state
  } else {
    NULL
  }
  previous_events <- if (identical(store$mode, "memory")) {
    store$memory$events
  } else {
    NULL
  }
  tryCatch(
    {
      store_mark_opened(
        store,
        reader_id,
        card$entry_id,
        opened_at = selected_at
      )
      store_record_event(store, event, require_new = TRUE)
    },
    error = function(error) {
      if (identical(store$mode, "memory")) {
        store$memory$state <- previous_state
        store$memory$events <- previous_events
      }
      stop(error)
    }
  )

  list(
    entry_id = card$entry_id,
    document_id = card$document_id,
    position = as.integer(position),
    provenance = provenance,
    event = event
  )
}

store_dismiss_orientation_card <- function(
  store,
  reader_id,
  card_id,
  revision_id,
  rationale_hash,
  dismissed_at = Sys.time(),
  event = NULL,
  lock = FALSE
) {
  if (
    identical(store$mode, "postgres") &&
      inherits(store$pool, "Pool") &&
      !isTRUE(lock)
  ) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      transaction_store <- structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      )
      store_dismiss_orientation_card(
        transaction_store,
        reader_id,
        card_id,
        revision_id,
        rationale_hash,
        dismissed_at = dismissed_at,
        event = event,
        lock = TRUE
      )
    }))
  }

  orientation <- store_get_orientation(store, reader_id, lock = lock)
  if (is.null(orientation)) {
    orientation_abort("There is no current Orientation for this Reader.")
  }
  if (!identical(orientation$revision_id, revision_id)) {
    orientation_abort("That Orientation revision is no longer current.")
  }
  cards <- Filter(\(card) identical(card$card_id, card_id), orientation$cards)
  if (length(cards) != 1L) {
    orientation_abort("That Orientation card is no longer current.")
  }
  card <- cards[[1L]]
  if (!identical(card$rationale_hash, rationale_hash)) {
    orientation_abort("That Orientation rationale is no longer current.")
  }
  existing <- Filter(
    \(dismissal) identical(dismissal$basis_hash, card$basis_hash),
    orientation$dismissals
  )
  if (length(existing)) {
    return(existing[[1L]])
  }

  open <- orientation_open_picks(orientation_picks(
    store,
    reader_id,
    orientation
  ))
  if (!card$basis_hash %in% vapply(open, `[[`, character(1), "basis_hash")) {
    orientation_abort("That Orientation card is no longer current.")
  }

  dismissal <- list(
    orientation_id = orientation$orientation_id,
    revision_id = orientation$revision_id,
    card_id = card$card_id,
    basis_hash = card$basis_hash,
    entry_id = card$entry_id,
    document_id = card$document_id,
    why_now = card$why_now,
    rationale_hash = card$rationale_hash,
    dismissed_at = as.POSIXct(dismissed_at, tz = "UTC")
  )
  orientation$dismissals <- c(orientation$dismissals, list(dismissal))
  orientation$updated_at <- as.POSIXct(dismissed_at, tz = "UTC")
  previous <- store_get_orientation(store, reader_id)
  previous_events <- if (identical(store$mode, "memory")) {
    store$memory$events
  } else {
    NULL
  }
  tryCatch(
    {
      store_save_orientation(store, orientation)
      if (!is.null(event)) {
        store_record_event(
          store,
          orientation_dismissal_event(event, dismissal)
        )
      }
    },
    error = function(error) {
      if (identical(store$mode, "memory")) {
        store$memory$orientations[[reader_id]] <- previous
        store$memory$events <- previous_events
      }
      stop(error)
    }
  )
  dismissal
}

# Take back a dismissal from the current Orientation.
store_restore_orientation_card <- function(
  store,
  reader_id,
  card_id,
  revision_id,
  restored_at = Sys.time(),
  event = NULL
) {
  if (identical(store$mode, "postgres") && inherits(store$pool, "Pool")) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      store_restore_orientation_card(
        structure(
          list(mode = "postgres", pool = connection),
          class = "rill_store"
        ),
        reader_id,
        card_id,
        revision_id,
        restored_at = restored_at,
        event = event
      )
    }))
  }

  orientation <- store_get_orientation(store, reader_id, lock = TRUE)
  if (!identical(orientation$revision_id, revision_id)) {
    orientation_abort("That Orientation revision is no longer current.")
  }
  card <- Filter(\(card) identical(card$card_id, card_id), orientation$cards)
  if (length(card) != 1L) {
    orientation_abort("That Orientation card is no longer current.")
  }
  restored <- vapply(
    orientation$dismissals,
    \(dismissal) identical(dismissal$basis_hash, card[[1L]]$basis_hash),
    logical(1)
  )
  if (!any(restored)) {
    return(invisible(NULL))
  }
  dismissal <- orientation$dismissals[restored][[1L]]
  previous <- orientation
  previous_events <- store$memory$events
  orientation$dismissals <- orientation$dismissals[!restored]
  orientation$updated_at <- as.POSIXct(restored_at, tz = "UTC")
  tryCatch(
    {
      store_save_orientation(store, orientation)
      if (!is.null(event)) {
        dismissal$dismissed_at <- orientation$updated_at
        store_record_event(store, orientation_dismissal_event(event, dismissal))
      }
    },
    error = function(error) {
      if (identical(store$mode, "memory")) {
        store$memory$orientations[[reader_id]] <- previous
        store$memory$events <- previous_events
      }
      stop(error)
    }
  )
  invisible(dismissal)
}

orientation_dismissal_event <- function(event, dismissal) {
  event$entry_id <- dismissal$entry_id
  event$happened_at <- dismissal$dismissed_at
  event$payload <- list(
    card_id = dismissal$card_id,
    orientation_id = dismissal$orientation_id,
    revision_id = dismissal$revision_id,
    document_id = dismissal$document_id,
    basis_hash = dismissal$basis_hash,
    rationale_hash = dismissal$rationale_hash,
    why_now = dismissal$why_now
  )
  event
}

# Publish against the stories the run looked at. One that the Reader opened in
# the meantime shows as read (see `orientation_picks()`).
store_complete_orientation_run <- function(
  store,
  orientation,
  worker_id,
  usage = list(),
  terminal_reason = "complete",
  deputy_run_id = NULL,
  finished_at = Sys.time(),
  in_use = FALSE
) {
  complete <- function(target_store) {
    owned_run <- store_get_agent_run(
      target_store,
      orientation$reader_id,
      orientation$agent_run_id
    )
    if (
      is.null(owned_run) ||
        !identical(owned_run$kind, "orientation") ||
        !identical(owned_run$status, "running") ||
        !identical(owned_run$worker_id, worker_id) ||
        !identical(
          owned_run$pinned_inputs$boundary_hash,
          orientation$boundary$hash
        )
    ) {
      return(NULL)
    }
    # The Reader can turn Orientation off or change destinations after the
    # last browser closes. Serialize that choice with publication.
    destination <- owned_run$pinned_inputs$data_destination_id
    if (!is.null(destination)) {
      assert_orientation_reader_active(
        target_store,
        orientation$reader_id,
        lock = TRUE
      )
      setting <- data_destination_record(
        target_store,
        orientation$reader_id,
        "orientation",
        lock = TRUE
      )
      if (
        !isTRUE(setting$enabled) ||
          !identical(setting$destination_id, destination)
      ) {
        cli::cli_abort(
          "Orientation was turned off or its destination changed during the check.",
          class = "rill_orientation_destination_disabled"
        )
      }
    }
    current <- store_get_orientation(
      target_store,
      orientation$reader_id,
      lock = identical(target_store$mode, "postgres")
    )
    orientation$dismissals <- orientation_merged_dismissals(
      orientation$dismissals,
      current$dismissals
    )
    # A Reader who picked up the last Orientation while Rill was looking keeps
    # it, and so does one who is on its page (`in_use`). Whoever asked for new
    # picks and then left the old ones gets them.
    touched_at <- if (!is.null(current)) {
      store_orientation_touched_at(target_store, orientation$reader_id, current)
    }
    waits <- (in_use && !is.null(current)) ||
      (!is.null(touched_at) &&
        touched_at > as.POSIXct(owned_run$started_at, tz = "UTC"))
    orientation$evaluated_at <- as.POSIXct(finished_at, tz = "UTC")
    orientation$updated_at <- orientation$evaluated_at
    validate_orientation(target_store, orientation)

    completed_run <- store_finish_agent_run(
      target_store,
      reader_id = orientation$reader_id,
      run_id = orientation$agent_run_id,
      worker_id = worker_id,
      status = "completed",
      usage = usage,
      terminal_reason = terminal_reason,
      deputy_run_id = deputy_run_id,
      finished_at = finished_at
    )
    if (is.null(completed_run)) {
      return(NULL)
    }
    if (waits) {
      current$waiting <- orientation
      current$updated_at <- orientation$updated_at
      store_save_orientation(target_store, current)
    } else {
      store_save_orientation(target_store, orientation)
    }
    list(run = completed_run, orientation = orientation)
  }

  if (identical(store$mode, "postgres")) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      complete(structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      ))
    }))
  }

  complete(store)
}

orientation_abort <- function(message) {
  cli::cli_abort(
    message,
    class = "rill_orientation_invalid",
    .envir = parent.frame()
  )
}

orientation_string <- function(value, field) {
  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(trimws(value))
  ) {
    orientation_abort(
      "Orientation {.field {field}} must be a non-empty string."
    )
  }
  value
}

validate_orientation_content <- function(orientation) {
  orientation_string(orientation$status, "status")
  if (
    !is.list(orientation$cards) ||
      length(orientation$cards) > orientation_card_limit()
  ) {
    orientation_abort("Orientation must contain zero to three cards.")
  }
  if (length(orientation$cards)) {
    orientation_string(orientation$question, "question")
  }

  document_ids <- character()
  for (card in orientation$cards) {
    if (!is.list(card)) {
      orientation_abort("Each Orientation card must be a list.")
    }
    document_id <- orientation_string(card$document_id, "card.document_id")
    orientation_string(card$interpretation, "card.interpretation")
    orientation_string(card$why_now, "card.why_now")
    orientation_string(card$evidence, "card.evidence")
    document_ids <- c(document_ids, document_id)
  }
  if (anyDuplicated(document_ids)) {
    orientation_abort("Orientation cards must identify distinct Documents.")
  }
  invisible(orientation)
}

validate_orientation_themes <- function(themes, eligible_entry_ids) {
  themes <- themes %||% list()
  if (!is.list(themes) || length(themes) > orientation_theme_limit()) {
    orientation_abort("Orientation must contain zero to five themes.")
  }
  seen <- character()
  for (theme in themes) {
    if (!is.list(theme)) {
      orientation_abort("Each Orientation theme must be a list.")
    }
    orientation_string(theme$name, "theme.name")
    orientation_string(theme$note, "theme.note")
    entry_ids <- as.character(unlist(theme$entry_ids, use.names = FALSE))
    if (!length(entry_ids) || anyNA(entry_ids) || any(!nzchar(entry_ids))) {
      orientation_abort("Each Orientation theme must list its unread entries.")
    }
    if (!all(entry_ids %in% eligible_entry_ids)) {
      orientation_abort(
        "An Orientation theme names an entry it may not cover."
      )
    }
    if (anyDuplicated(entry_ids) || any(entry_ids %in% seen)) {
      orientation_abort("Orientation themes must not share entries.")
    }
    seen <- c(seen, entry_ids)
  }
  invisible(themes)
}

validate_orientation <- function(store, orientation) {
  if (!inherits(orientation, "rill_orientation")) {
    orientation_abort("Orientation must be a {.cls rill_orientation} object.")
  }
  orientation_string(orientation$orientation_id, "orientation_id")
  orientation_string(orientation$revision_id, "revision_id")
  orientation_string(orientation$reader_id, "reader_id")
  orientation_string(orientation$agent_run_id, "agent_run_id")
  orientation_string(orientation$policy_version, "policy_version")
  if (!is.list(orientation$dismissals)) {
    orientation_abort("Orientation {.field dismissals} must be a list.")
  }
  if (!is.list(orientation$boundary)) {
    orientation_abort("Orientation {.field boundary} must be a list.")
  }
  orientation_string(orientation$boundary$hash, "boundary.hash")
  validate_orientation_content(orientation)
  card_entry_ids <- vapply(orientation$cards, `[[`, character(1), "entry_id")
  boundary_entry_ids <- vapply(
    orientation$boundary$candidates %||% list(),
    \(candidate) as.character(candidate$entry_id %||% ""),
    character(1)
  )
  validate_orientation_themes(
    orientation$themes,
    setdiff(boundary_entry_ids, card_entry_ids)
  )
  for (theme in orientation$themes %||% list()) {
    orientation_string(theme$theme_id, "theme.theme_id")
  }
  for (card in orientation$cards) {
    document_id <- orientation_string(card$document_id, "card.document_id")
    entry_id <- orientation_string(card$entry_id, "card.entry_id")
    orientation_string(card$basis_hash, "card.basis_hash")
    orientation_string(card$card_id, "card.card_id")
    rationale_hash <- orientation_string(
      card$rationale_hash,
      "card.rationale_hash"
    )
    evidence <- orientation_string(card$evidence, "card.evidence")
    if (!identical(rationale_hash, orientation_card_rationale(card))) {
      orientation_abort("An Orientation card has an invalid rationale hash.")
    }
    document <- store_get_document_by_id(
      store,
      orientation$reader_id,
      document_id
    )
    if (is.null(document) || !identical(document$entry_id, entry_id)) {
      orientation_abort(
        "An Orientation card does not identify its immutable Document."
      )
    }
    story <- evidence_text(document$markdown)
    if (is.null(evidence_passage(evidence, story))) {
      orientation_abort(
        "Orientation Source Evidence must appear in its Document."
      )
    }
    validate_orientation_notes(card$notes %||% list(), story)
    if (!document_id %in% orientation$boundary$document_ids) {
      orientation_abort(
        "An Orientation card is outside the evaluated Library boundary."
      )
    }
  }
  producing_run <- store_get_agent_run(
    store,
    orientation$reader_id,
    orientation$agent_run_id
  )
  if (
    is.null(producing_run) ||
      !identical(producing_run$kind, "orientation")
  ) {
    orientation_abort(
      "Orientation must identify its Reader's producing Orientation Agent Run."
    )
  }

  invisible(orientation)
}
