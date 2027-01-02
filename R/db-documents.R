document_columns_sql <- function(include_text = TRUE) {
  paste(
    "d.document_id, d.entry_id, d.reader_id, d.source_url,",
    "d.canonical_url,",
    "d.acquisition_method, d.producer, d.producer_version,",
    "d.producer_record_id, d.captured_at, d.received_at, d.title,",
    "d.author, d.site, d.published_at,",
    if (include_text) "d.markdown,",
    "d.word_count, d.content_hash, d.record_hash,",
    "d.provenance::text AS provenance, d.schema_version"
  )
}

document_select_sql <- function() {
  paste("SELECT", document_columns_sql(), "FROM documents d")
}

store_get_document_record <- function(store, document_id) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        document_select_sql(),
        "WHERE d.document_id = $1"
      ),
      params = list(document_id)
    )
    if (!nrow(rows)) {
      return(NULL)
    }
    return(document_from_store_row(rows))
  }

  store$memory$documents[[document_id]] %||% NULL
}

# An issue keeps the copies it was written from, whatever the Reader follows now.
newsletter_pin_sql <- function() {
  paste(
    "OR EXISTS (SELECT 1 FROM newsletter_issues n WHERE n.reader_id = $1",
    "AND n.sources @> jsonb_build_array(",
    "jsonb_build_object('document_id', d.document_id)))"
  )
}

# A highlight keeps the copy it was made in, too.
highlight_pin_sql <- function() {
  paste(
    "OR EXISTS (SELECT 1 FROM highlights h WHERE h.reader_id = $1",
    "AND h.document_id = d.document_id)",
    "OR EXISTS (SELECT 1 FROM passage_links p WHERE p.reader_id = $1",
    "AND p.document_id = d.document_id)"
  )
}

# So does an answer, for each story it quotes.
quoted_pin_sql <- function() {
  paste(
    "OR EXISTS (SELECT 1 FROM reader_question_history q WHERE q.reader_id = $1",
    "AND q.evidence @> jsonb_build_array(jsonb_build_object('source',",
    "jsonb_build_object('document_id', d.document_id))))"
  )
}

memory_document_is_pinned <- function(store, reader_id, document_id) {
  agent_run_pin <- any(vapply(
    store$memory$agent_runs,
    function(run) {
      if (!identical(run$reader_id, reader_id)) {
        return(FALSE)
      }
      identical(run$pinned_inputs$document_id %||% NULL, document_id) ||
        document_id %in% (run$pinned_inputs$document_ids %||% character())
    },
    logical(1)
  ))
  orientation_pin <- any(vapply(
    store$memory$orientations,
    function(orientation) {
      if (!identical(orientation$reader_id, reader_id)) {
        return(FALSE)
      }
      document_id %in%
        vapply(
          orientation$cards %||% list(),
          `[[`,
          character(1),
          "document_id"
        )
    },
    logical(1)
  ))
  newsletter_pin <- any(vapply(
    store$memory$newsletter_issues[[reader_id]],
    \(issue) {
      any(vapply(
        issue$sources,
        \(source) identical(source$document_id, document_id),
        logical(1)
      ))
    },
    logical(1)
  ))
  highlight_pin <- any(vapply(
    store$memory$highlights[[reader_id]],
    \(highlight) identical(highlight$document_id, document_id),
    logical(1)
  ))
  quoted_pin <- document_id %in%
    unlist(lapply(
      memory_run_outputs(store, history = TRUE),
      function(run) {
        if (identical(run$reader_id, reader_id)) {
          lapply(run$evidence, \(passage) passage$source$document_id)
        }
      }
    ))
  agent_run_pin ||
    quoted_pin ||
    orientation_pin ||
    newsletter_pin ||
    highlight_pin ||
    any(vapply(
      store$memory$passage_links[[reader_id]],
      \(p) identical(p$document_id, document_id),
      logical(1)
    )) ||
    any(vapply(
      store$memory$exchanges,
      function(x) {
        identical(x$reader_id, reader_id) &&
          identical(x$pinned_inputs$document_id, document_id)
      },
      logical(1)
    ))
}

document_kept_sql <- function() {
  paste(
    "EXISTS (SELECT 1 FROM entry_state kept WHERE kept.reader_id = $1",
    "AND kept.entry_id = d.entry_id AND",
    kept_state_sql("kept"),
    ")"
  )
}

# Whether the shared copies of an Entry are open to this Reader.
memory_shares_entry <- function(store, reader_id, entry_id) {
  entries <- store$memory$entries
  entries$feed_id[match(entry_id, entries$entry_id)] %in%
    memory_followed_feed_ids(store, reader_id) ||
    entry_id %in% memory_kept_entry_ids(store, reader_id)
}

store_get_document_by_id <- function(store, reader_id, document_id) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        document_select_sql(),
        "WHERE d.document_id = $2 AND (d.reader_id = $1 OR (",
        "d.reader_id IS NULL AND (EXISTS (SELECT 1 FROM entries e",
        "JOIN subscriptions s ON s.feed_id = e.feed_id",
        paste(
          "WHERE e.entry_id = d.entry_id AND s.reader_id = $1",
          "AND s.status = 'active')"
        ),
        "OR",
        document_kept_sql(),
        "OR EXISTS (SELECT 1 FROM agent_runs ar WHERE ar.reader_id = $1",
        "AND (ar.pinned_inputs ->> 'document_id' = d.document_id",
        paste(
          "OR COALESCE(ar.pinned_inputs -> 'document_ids', '[]'::jsonb)",
          "? d.document_id))"
        ),
        "OR EXISTS (SELECT 1 FROM conversation_exchanges x WHERE x.reader_id = $1",
        "AND x.display_inputs->>'document_id' = d.document_id)",
        "OR EXISTS (SELECT 1 FROM orientations o WHERE o.reader_id = $1",
        paste(
          "AND o.payload -> 'cards' @> jsonb_build_array(",
          "jsonb_build_object('document_id', d.document_id)))"
        ),
        newsletter_pin_sql(),
        highlight_pin_sql(),
        quoted_pin_sql(),
        ")))"
      ),
      params = list(reader_id, document_id)
    )
    if (!nrow(rows)) {
      return(NULL)
    }
    return(document_from_store_row(rows))
  }

  document <- store_get_document_record(store, document_id)
  if (is.null(document)) {
    return(NULL)
  }
  if (identical(document$reader_id, reader_id)) {
    return(document)
  }
  if (!is.na(document$reader_id)) {
    return(NULL)
  }
  if (
    memory_shares_entry(store, reader_id, document$entry_id) ||
      memory_document_is_pinned(store, reader_id, document_id)
  ) {
    return(document)
  }
  NULL
}

store_list_documents <- function(
  store,
  reader_id,
  entry_ids = NULL,
  include_text = TRUE
) {
  if (identical(store$mode, "postgres")) {
    query <- paste(
      "SELECT",
      document_columns_sql(include_text),
      library_from_sql(),
      library_document_joins_sql(),
      "JOIN documents d ON d.document_id =",
      library_document_sql(),
      "WHERE",
      library_visible_sql()
    )
    params <- list(reader_id)
    if (!is.null(entry_ids)) {
      entry_ids <- unique(as.character(entry_ids))
      if (!length(entry_ids)) {
        return(list())
      }
      placeholders <- paste0(
        "$",
        seq_along(entry_ids) + 1L,
        collapse = ", "
      )
      query <- paste(query, "AND e.entry_id IN (", placeholders, ")")
      params <- c(params, as.list(entry_ids))
    }
    query <- paste(
      query,
      paste(
        "ORDER BY COALESCE(selected.selected_at, public.selected_at) DESC,",
        "e.entry_id"
      )
    )
    rows <- DBI::dbGetQuery(store$pool, query, params = params)
    if (!nrow(rows)) {
      return(list())
    }
    documents <- lapply(seq_len(nrow(rows)), function(index) {
      document_from_store_row(rows[index, , drop = FALSE])
    })
    return(stats::setNames(
      documents,
      vapply(documents, `[[`, character(1), "entry_id")
    ))
  }

  visible <- memory_library_entries(store, reader_id)
  if (!is.null(entry_ids)) {
    visible <- visible[visible$entry_id %in% entry_ids, , drop = FALSE]
  }
  selections <- store$memory$document_selections
  selections <- selections[selections$reader_id == reader_id, , drop = FALSE]
  documents <- Map(
    function(entry_id) {
      selected <- selections$document_id[selections$entry_id == entry_id]
      ids <- if (memory_shares_entry(store, reader_id, entry_id)) {
        c(selected, unname(store$memory$document_heads[entry_id]))
      } else {
        own <- Filter(
          \(document) {
            identical(document$reader_id, reader_id) &&
              identical(document$entry_id, entry_id)
          },
          store$memory$documents
        )
        own_ids <- vapply(own, `[[`, character(1), "document_id")
        received <- vapply(own, `[[`, character(1), "received_at")
        c(
          intersect(selected, own_ids),
          own_ids[order(received, decreasing = TRUE)]
        )
      }
      ids <- ids[!is.na(ids)]
      document <- if (length(ids)) store$memory$documents[[ids[[1L]]]]
      if (!include_text) {
        document$markdown <- NULL
      }
      document
    },
    visible$entry_id
  )
  Filter(Negate(is.null), documents)
}

store_get_document <- function(store, reader_id, entry_id) {
  documents <- store_list_documents(
    store,
    reader_id,
    entry_ids = entry_id
  )
  if (!length(documents)) NULL else documents[[1]]
}

store_insert_document <- function(connection, document) {
  DBI::dbExecute(
    connection,
    paste(
      "INSERT INTO documents",
      "(document_id, entry_id, reader_id, source_url, canonical_url,",
      "acquisition_method, producer, producer_version, producer_record_id,",
      "title, author, site, published_at, markdown, word_count,",
      "content_hash, record_hash, captured_at, received_at, provenance,",
      "schema_version)",
      "VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10, $11, $12,",
      "$13, $14, $15, $16, $17, $18, $19, $20::jsonb, $21)",
      "ON CONFLICT (document_id) DO NOTHING"
    ),
    params = list(
      document$document_id,
      document$entry_id,
      document$reader_id,
      document$source_url,
      document$canonical_url,
      document$acquisition_method,
      document$producer,
      document$producer_version,
      document$producer_record_id,
      document$title,
      document$author,
      document$site,
      document$published_at,
      document$markdown,
      as.integer(document$word_count),
      document$content_hash,
      document$record_hash,
      document$captured_at,
      document$received_at,
      document_provenance_json(document),
      as.integer(document$schema_version)
    )
  )
}

store_select_document <- function(
  store,
  reader_id,
  document_id,
  selected_at = utc_now()
) {
  if (identical(store$mode, "postgres")) {
    selected <- DBI::dbGetQuery(
      store$pool,
      paste(
        "INSERT INTO reader_document_selections",
        paste(
          "(reader_id, feed_id, entry_id, document_id, ownership_key,",
          "selected_at)"
        ),
        "SELECT $1, e.feed_id, d.entry_id, d.document_id, d.ownership_key, $3",
        "FROM documents d JOIN entries e ON e.entry_id = d.entry_id",
        "WHERE d.document_id = $2 AND (d.reader_id = $1 OR (",
        "d.reader_id IS NULL AND (EXISTS (SELECT 1 FROM subscriptions s",
        paste(
          "WHERE s.reader_id = $1 AND s.feed_id = e.feed_id",
          "AND s.status = 'active') OR"
        ),
        document_kept_sql(),
        ")))",
        "ON CONFLICT (reader_id, entry_id) DO UPDATE SET",
        "feed_id = EXCLUDED.feed_id, document_id = EXCLUDED.document_id,",
        paste(
          "ownership_key = EXCLUDED.ownership_key,",
          "selected_at = EXCLUDED.selected_at"
        ),
        "RETURNING entry_id"
      ),
      params = list(reader_id, document_id, selected_at)
    )
    if (nrow(selected) != 1L) {
      cli::cli_abort(
        "That Document is not available to this Reader.",
        class = "rill_document_forbidden"
      )
    }
    return(invisible(document_id))
  }

  document <- store_get_document_record(store, document_id)
  if (is.null(document)) {
    cli::cli_abort(
      "That Document is not available to this Reader.",
      class = "rill_document_forbidden"
    )
  }
  public_access <- is.na(document$reader_id) &&
    memory_shares_entry(store, reader_id, document$entry_id)
  if (!identical(document$reader_id, reader_id) && !public_access) {
    cli::cli_abort(
      "That Document is not available to this Reader.",
      class = "rill_document_forbidden"
    )
  }
  entry_index <- match(document$entry_id, store$memory$entries$entry_id)
  selection <- data.frame(
    reader_id = reader_id,
    feed_id = store$memory$entries$feed_id[[entry_index]],
    entry_id = document$entry_id,
    document_id = document_id,
    ownership_key = if (is.na(document$reader_id)) {
      "public"
    } else {
      paste0("reader:", reader_id)
    },
    selected_at = selected_at,
    stringsAsFactors = FALSE
  )
  selections <- store$memory$document_selections
  index <- which(
    selections$reader_id == reader_id &
      selections$entry_id == document$entry_id
  )
  if (length(index)) {
    selections[index[[1L]], ] <- selection
    store$memory$document_selections <- selections
  } else {
    store$memory$document_selections <- rbind(selections, selection)
  }
  invisible(document_id)
}

store_replace_selected_document <- function(
  store,
  reader_id,
  expected_document_id,
  replacement_document_id,
  selected_at = utc_now()
) {
  if (identical(store$mode, "postgres")) {
    updated <- DBI::dbGetQuery(
      store$pool,
      paste(
        "UPDATE reader_document_selections selected SET",
        "document_id = replacement.document_id,",
        "ownership_key = replacement.ownership_key, selected_at = $4",
        "FROM documents replacement",
        "WHERE selected.reader_id = $1",
        "AND selected.document_id = $2",
        "AND replacement.document_id = $3",
        "AND replacement.entry_id = selected.entry_id",
        "AND (replacement.reader_id IS NULL OR replacement.reader_id = $1)",
        "RETURNING selected.entry_id"
      ),
      params = list(
        reader_id,
        expected_document_id,
        replacement_document_id,
        selected_at
      )
    )
    return(nrow(updated) == 1L)
  }

  selections <- store$memory$document_selections
  index <- which(
    selections$reader_id == reader_id &
      selections$document_id == expected_document_id
  )
  replacement <- store_get_document_by_id(
    store,
    reader_id,
    replacement_document_id
  )
  if (
    length(index) != 1L ||
      is.null(replacement) ||
      !identical(replacement$entry_id, selections$entry_id[[index]])
  ) {
    return(FALSE)
  }
  selections$document_id[[index]] <- replacement_document_id
  selections$ownership_key[[index]] <- if (is.na(replacement$reader_id)) {
    "public"
  } else {
    paste0("reader:", reader_id)
  }
  selections$selected_at[[index]] <- selected_at
  store$memory$document_selections <- selections
  TRUE
}

store_save_document <- function(store, document) {
  existing <- store_get_document_record(store, document$document_id)
  if (!is.null(existing)) {
    legacy_replay <- identical(
      existing$acquisition_method,
      "browser_capture"
    ) &&
      identical(existing$reader_id, document$reader_id) &&
      identical(
        existing$record_hash,
        document_record_hash(document, include_reader = FALSE)
      )
    if (
      !identical(existing$record_hash, document$record_hash) &&
        !legacy_replay
    ) {
      document_conflict_abort(
        paste(
          "The producer record ID was already used for different content.",
          "Create a new capture ID and retry."
        )
      )
    }
    return(invisible(list(created = FALSE, document = existing)))
  }

  if (identical(store$mode, "postgres")) {
    created <- pool::poolWithTransaction(store$pool, function(connection) {
      DBI::dbGetQuery(
        connection,
        "SELECT entry_id FROM entries WHERE entry_id = $1 FOR UPDATE",
        params = list(document$entry_id)
      )
      inserted <- store_insert_document(connection, document)
      transaction_store <- structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      )
      if (identical(inserted, 1L) && is.na(document$reader_id)) {
        DBI::dbExecute(
          connection,
          paste(
            "INSERT INTO public_document_heads",
            "(entry_id, document_id, ownership_key, selected_at)",
            "VALUES ($1, $2, 'public', $3)",
            "ON CONFLICT (entry_id) DO UPDATE SET",
            "document_id = EXCLUDED.document_id,",
            "selected_at = EXCLUDED.selected_at"
          ),
          params = list(
            document$entry_id,
            document$document_id,
            document$received_at
          )
        )
      }
      if (!is.na(document$reader_id)) {
        store_select_document(
          transaction_store,
          document$reader_id,
          document$document_id,
          selected_at = document$received_at
        )
        store_clear_sent_link(
          transaction_store,
          document$reader_id,
          document$entry_id
        )
      }
      identical(inserted, 1L)
    })
    if (!created) {
      raced <- store_get_document_record(store, document$document_id)
      if (
        is.null(raced) || !identical(raced$record_hash, document$record_hash)
      ) {
        document_conflict_abort("The document conflicted with another write.")
      }
    }
    return(invisible(list(created = created, document = document)))
  }

  store$memory$documents[[document$document_id]] <- document
  if (is.na(document$reader_id)) {
    store$memory$document_heads[[document$entry_id]] <- document$document_id
  } else {
    store_select_document(
      store,
      document$reader_id,
      document$document_id,
      selected_at = document$received_at
    )
    store_clear_sent_link(store, document$reader_id, document$entry_id)
  }
  invisible(list(created = TRUE, document = document))
}

store_replace_public_document <- function(
  store,
  expected_document_id,
  document
) {
  if (!is.na(document$reader_id)) {
    cli::cli_abort(
      "Only a public Document may become the shared default reading copy.",
      class = "rill_document_invalid"
    )
  }
  replace <- function(transaction_store) {
    current <- public_reading_document(transaction_store, document$entry_id)
    if (
      is.null(current) || !identical(current$document_id, expected_document_id)
    ) {
      return(invisible(FALSE))
    }
    if (identical(transaction_store$mode, "postgres")) {
      store_insert_document(transaction_store$pool, document)
      changed <- DBI::dbExecute(
        transaction_store$pool,
        paste(
          "UPDATE public_document_heads SET document_id = $1, selected_at = $2",
          "WHERE entry_id = $3 AND document_id = $4"
        ),
        params = list(
          document$document_id,
          document$received_at,
          document$entry_id,
          expected_document_id
        )
      )
      return(invisible(identical(changed, 1L)))
    }
    store_save_document(transaction_store, document)
    invisible(TRUE)
  }
  if (identical(store$mode, "postgres")) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      DBI::dbGetQuery(
        connection,
        "SELECT entry_id FROM entries WHERE entry_id = $1 FOR UPDATE",
        params = list(document$entry_id)
      )
      replace(structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      ))
    }))
  }
  replace(store)
}

store_save_document_if_missing_head <- function(store, reader_id, document) {
  if (!is.na(document$reader_id)) {
    cli::cli_abort(
      "Only a public Document may become the shared default reading copy.",
      class = "rill_document_invalid"
    )
  }
  current <- store_get_document(store, reader_id, document$entry_id)
  if (!is.null(current)) {
    return(invisible(list(created = FALSE, document = current)))
  }

  if (identical(store$mode, "postgres")) {
    result <- pool::poolWithTransaction(store$pool, function(connection) {
      transaction_store <- structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      )
      # A missing head has no row to lock, so serialize on its parent Entry.
      DBI::dbGetQuery(
        connection,
        "SELECT entry_id FROM entries WHERE entry_id = $1 FOR UPDATE",
        params = list(document$entry_id)
      )
      current <- store_get_document(
        transaction_store,
        reader_id,
        document$entry_id
      )
      if (!is.null(current)) {
        return(list(
          created = FALSE,
          document = current
        ))
      }

      inserted <- store_insert_document(connection, document)
      if (!identical(inserted, 1L)) {
        raced <- store_get_document_record(
          transaction_store,
          document$document_id
        )
        if (
          is.null(raced) ||
            !identical(raced$record_hash, document$record_hash)
        ) {
          document_conflict_abort(
            "The fallback Document conflicted with another write."
          )
        }
      }
      selected <- DBI::dbExecute(
        connection,
        paste(
          "INSERT INTO public_document_heads",
          "(entry_id, document_id, ownership_key, selected_at)",
          "VALUES ($1, $2, 'public', $3)",
          "ON CONFLICT (entry_id) DO NOTHING"
        ),
        params = list(
          document$entry_id,
          document$document_id,
          document$received_at
        )
      )
      if (identical(selected, 1L)) {
        return(list(created = TRUE, document = document))
      }
      list(
        created = FALSE,
        document = store_get_document(
          transaction_store,
          reader_id,
          document$entry_id
        )
      )
    })
    return(invisible(result))
  }

  store_save_document(store, document)
}
