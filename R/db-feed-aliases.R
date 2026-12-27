# Saves what fetch_feeds() returned for one Feed. The Entries and the validators
# that vouch for them are written together: a validator saved without its Entries
# would make the site answer "not modified" and hide them for good.
store_save_fetched_feed <- function(store, fetched, feed = NULL) {
  store_transaction(store, function(store) {
    if (isTRUE(fetched$discovered) && !is.null(feed)) {
      # The Feed's address now shows a page that links to a feed. That may not
      # last, so the address stays and the other address's validators don't.
      fetched$feed$feed_url <- feed$feed_url
      fetched$feed$etag <- NA_character_
      fetched$feed$last_modified <- NA_character_
      fetched$moved_from <- NULL
    }
    feed_url <- fetched$feed$feed_url

    # When a Feed permanently moved to an address that another Feed has, both
    # are the same source, so it joins the one that was there first.
    owners <- lapply(
      c(feed_url, fetched$moved_from),
      \(url) store_find_feed_by_url(store, url)
    )
    owners <- Filter(Negate(is.null), c(owners[1L], list(feed), owners[-1L]))
    current <- if (length(owners)) owners[[1L]]
    feed_id <- current$feed_id %||% rill_id("feed", feed_url)
    for (owner in owners[-1L]) {
      if (!identical(owner$feed_id, feed_id)) {
        store_merge_feed(store, owner$feed_id, feed_id)
      }
    }

    added <- 0L
    if (!isTRUE(fetched$not_modified)) {
      fetched$feed$feed_id <- feed_id
      store_upsert_feed(store, fetched$feed)
      entries <- fetched$entries
      entries$feed_id <- rep(feed_id, nrow(entries))
      entries$entry_id <- vapply(
        entries$external_id,
        \(external_id) rill_id("entry", feed_id, external_id),
        character(1),
        USE.NAMES = FALSE
      )
      added <- store_upsert_entries(store, entries)
    }
    aliases <- setdiff(c(current$feed_url, fetched$moved_from), feed_url)
    if (length(aliases)) {
      store_move_feed_url(store, feed_id, feed_url, aliases)
    }
    list(
      feed_id = feed_id,
      feed = fetched$feed,
      added = added,
      not_modified = isTRUE(fetched$not_modified)
    )
  })
}

store_move_feed_url <- function(store, feed_id, feed_url, aliases) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      "UPDATE feeds SET feed_url = $2 WHERE feed_id = $1",
      params = list(feed_id, feed_url)
    )
    DBI::dbExecute(
      store$pool,
      "DELETE FROM feed_url_aliases WHERE url = $1",
      params = list(feed_url)
    )
    DBI::dbExecute(
      store$pool,
      paste(
        "INSERT INTO feed_url_aliases (url, feed_id) VALUES ($1, $2)",
        "ON CONFLICT (url) DO UPDATE SET feed_id = EXCLUDED.feed_id"
      ),
      params = list(aliases, rep(feed_id, length(aliases)))
    )
    return(invisible(feed_id))
  }
  index <- match(feed_id, store$memory$feeds$feed_id)
  store$memory$feeds$feed_url[[index]] <- feed_url
  known <- store$memory$feed_url_aliases
  store$memory$feed_url_aliases <- rbind(
    known[!known$url %in% c(feed_url, aliases), , drop = FALSE],
    data.frame(url = aliases, feed_id = feed_id)
  )
  invisible(feed_id)
}

# Moves everything one Feed holds to another. An Entry published in both keeps
# one copy with the Reader state of the two combined.
store_merge_feed <- function(store, from, into) {
  if (!identical(store$mode, "postgres")) {
    return(memory_merge_feed(store, from, into))
  }
  duplicates <- paste(
    "duplicates AS (SELECT old.entry_id AS old_id, kept.entry_id AS new_id",
    "FROM entries old JOIN entries kept ON kept.external_id = old.external_id",
    "WHERE old.feed_id = $1 AND kept.feed_id = $2)"
  )
  statements <- c(
    paste(
      "INSERT INTO subscriptions AS kept (reader_id, feed_id, folder,",
      "display_title, status, subscribed_at, updated_at, deactivated_at,",
      "kept_at)",
      "SELECT reader_id, $2, folder, display_title, status, subscribed_at,",
      "now(), deactivated_at, kept_at FROM subscriptions WHERE feed_id = $1",
      "ON CONFLICT (reader_id, feed_id) DO UPDATE SET",
      "display_title = COALESCE(kept.display_title, EXCLUDED.display_title),",
      "status = LEAST(kept.status, EXCLUDED.status),",
      "subscribed_at = LEAST(kept.subscribed_at, EXCLUDED.subscribed_at),",
      "kept_at = GREATEST(kept.kept_at, EXCLUDED.kept_at),",
      "deactivated_at = CASE WHEN 'active' IN (kept.status, EXCLUDED.status)",
      "THEN NULL ELSE kept.deactivated_at END, updated_at = now()"
    ),
    paste(
      "INSERT INTO subscription_groups (reader_id, feed_id, group_id)",
      "SELECT reader_id, $2, group_id FROM subscription_groups",
      "WHERE feed_id = $1 ON CONFLICT DO NOTHING"
    ),
    paste(
      "WITH",
      duplicates,
      "INSERT INTO entry_state AS kept (reader_id, entry_id, feed_id, read_at,",
      "read_reason, starred, saved, last_opened_at)",
      "SELECT s.reader_id, d.new_id, $2, s.read_at, s.read_reason, s.starred,",
      "s.saved, s.last_opened_at",
      "FROM entry_state s JOIN duplicates d ON d.old_id = s.entry_id",
      "ON CONFLICT (reader_id, entry_id) DO UPDATE SET",
      "read_at = COALESCE(kept.read_at, EXCLUDED.read_at),",
      "read_reason = CASE WHEN kept.read_at IS NULL",
      "THEN EXCLUDED.read_reason ELSE kept.read_reason END,",
      "starred = kept.starred OR EXCLUDED.starred,",
      "saved = kept.saved OR EXCLUDED.saved,",
      "last_opened_at = GREATEST(kept.last_opened_at, EXCLUDED.last_opened_at)"
    ),
    paste(
      "WITH",
      duplicates,
      "DELETE FROM entry_state s USING duplicates d",
      "WHERE s.entry_id = d.old_id"
    ),
    # Each Reader keeps the reading copy they chose last.
    paste(
      "WITH",
      duplicates,
      "DELETE FROM reader_document_selections s",
      "USING duplicates d, reader_document_selections other",
      "WHERE other.reader_id = s.reader_id AND (",
      "(s.entry_id = d.old_id AND other.entry_id = d.new_id",
      "AND other.selected_at >= s.selected_at) OR",
      "(s.entry_id = d.new_id AND other.entry_id = d.old_id",
      "AND other.selected_at > s.selected_at))"
    ),
    # The shared default is whichever copy holds more of the article.
    paste(
      "WITH",
      duplicates,
      ", pairs AS (SELECT d.old_id, d.new_id,",
      "old.word_count > kept.word_count AS old_is_fuller FROM duplicates d",
      "JOIN public_document_heads oh ON oh.entry_id = d.old_id",
      "JOIN documents old ON old.document_id = oh.document_id",
      "JOIN public_document_heads kh ON kh.entry_id = d.new_id",
      "JOIN documents kept ON kept.document_id = kh.document_id)",
      "DELETE FROM public_document_heads h USING pairs p WHERE h.entry_id =",
      "CASE WHEN p.old_is_fuller THEN p.new_id ELSE p.old_id END"
    ),
    # Foreign keys are checked once per statement, so Documents and whatever
    # points at them have to move together.
    paste(
      "WITH",
      duplicates,
      ", selections AS (UPDATE reader_document_selections s",
      "SET entry_id = d.new_id, feed_id = $2 FROM duplicates d",
      "WHERE s.entry_id = d.old_id),",
      "heads AS (UPDATE public_document_heads h SET entry_id = d.new_id",
      "FROM duplicates d WHERE h.entry_id = d.old_id)",
      "UPDATE documents c SET entry_id = d.new_id FROM duplicates d",
      "WHERE c.entry_id = d.old_id"
    ),
    paste(
      "WITH",
      duplicates,
      "UPDATE events v SET feed_id = $2, entry_id = COALESCE((SELECT d.new_id",
      "FROM duplicates d WHERE d.old_id = v.entry_id), v.entry_id)",
      "WHERE v.feed_id = $1"
    ),
    paste(
      "WITH",
      duplicates,
      "DELETE FROM entries e USING duplicates d WHERE e.entry_id = d.old_id"
    ),
    paste(
      "WITH states AS (UPDATE entry_state SET feed_id = $2 WHERE feed_id = $1),",
      "selections AS (UPDATE reader_document_selections SET feed_id = $2",
      "WHERE feed_id = $1)",
      "UPDATE entries SET feed_id = $2 WHERE feed_id = $1"
    ),
    "UPDATE feed_url_aliases SET feed_id = $2 WHERE feed_id = $1",
    paste(
      "INSERT INTO feed_url_aliases (url, feed_id)",
      "SELECT feed_url, $2 FROM feeds WHERE feed_id = $1"
    )
  )
  for (statement in statements) {
    DBI::dbExecute(store$pool, statement, params = list(from, into))
  }
  readers <- DBI::dbGetQuery(
    store$pool,
    "DELETE FROM subscriptions WHERE feed_id = $1 RETURNING reader_id",
    params = list(from)
  )$reader_id
  for (reader_id in readers) {
    store_project_group_folder(store$pool, reader_id, into)
  }
  DBI::dbExecute(
    store$pool,
    "DELETE FROM feeds WHERE feed_id = $1",
    params = list(from)
  )
  invisible(into)
}

memory_merge_feed <- function(store, from, into) {
  memory <- store$memory
  old <- memory$entries[memory$entries$feed_id == from, , drop = FALSE]
  kept <- memory$entries[memory$entries$feed_id == into, , drop = FALSE]
  duplicate_of <- stats::setNames(
    kept$entry_id[match(old$external_id, kept$external_id)],
    old$entry_id
  )
  duplicate_of <- duplicate_of[!is.na(duplicate_of)]
  move <- function(rows) {
    moved <- rows$feed_id %in% from
    rows$feed_id[moved] <- into
    duplicated <- moved & rows$entry_id %in% names(duplicate_of)
    rows$entry_id[duplicated] <- unname(duplicate_of[rows$entry_id[duplicated]])
    rows
  }
  # Combines rows that now share a key, given as positions in one group.
  combine <- function(rows, keys, merge) {
    groups <- split(
      seq_len(nrow(rows)),
      do.call(paste, c(rows[keys], sep = "\r"))
    )
    merged <- lapply(groups, \(group) merge(rows[group, , drop = FALSE]))
    combined <- do.call(rbind, c(merged, list(rows[0L, , drop = FALSE])))
    rownames(combined) <- NULL
    combined
  }

  subscriptions <- memory$subscriptions
  subscriptions <- rbind(
    subscriptions[subscriptions$feed_id != from, , drop = FALSE],
    subscriptions[subscriptions$feed_id == from, , drop = FALSE]
  )
  readers <- subscriptions$reader_id[subscriptions$feed_id == from]
  subscriptions$feed_id[subscriptions$feed_id == from] <- into
  memory$subscriptions <- combine(
    subscriptions,
    c("reader_id", "feed_id"),
    function(rows) {
      row <- rows[1L, , drop = FALSE]
      row$display_title <- stats::na.omit(rows$display_title)[1L]
      row$subscribed_at <- min(rows$subscribed_at)
      if ("active" %in% rows$status) {
        row$status <- "active"
        row$deactivated_at <- NA_character_
      }
      row
    }
  )
  groups <- memory$subscription_groups
  groups$feed_id[groups$feed_id == from] <- into
  memory$subscription_groups <- unique(groups)

  state <- move(memory$state)
  state <- state[
    order(memory$state$feed_id %in% from),
    ,
    drop = FALSE
  ]
  memory$state <- combine(state, c("reader_id", "entry_id"), function(rows) {
    row <- rows[1L, , drop = FALSE]
    read <- which(!is.na(rows$read_at) & nzchar(rows$read_at))
    if (length(read)) {
      row[c("read_at", "read_reason")] <-
        rows[read[[1L]], c("read_at", "read_reason")]
    }
    for (flag in c("starred", "saved")) {
      row[[flag]] <- any(rows[[flag]] %in% TRUE)
    }
    row$last_opened_at <- sort(rows$last_opened_at, decreasing = TRUE)[1L]
    row
  })
  memory$document_selections <- combine(
    move(memory$document_selections),
    c("reader_id", "entry_id"),
    \(rows) rows[which.max(as.POSIXct(rows$selected_at, tz = "UTC")), ]
  )
  memory$events <- move(memory$events)

  for (index in seq_along(memory$documents)) {
    entry_id <- memory$documents[[index]]$entry_id
    if (entry_id %in% names(duplicate_of)) {
      memory$documents[[index]]$entry_id <- duplicate_of[[entry_id]]
    }
  }
  words <- \(document_id) memory$documents[[document_id]]$word_count
  for (entry_id in intersect(
    names(memory$document_heads),
    names(duplicate_of)
  )) {
    head <- memory$document_heads[[entry_id]]
    target <- duplicate_of[[entry_id]]
    if (
      !target %in% names(memory$document_heads) ||
        words(head) > words(memory$document_heads[[target]])
    ) {
      memory$document_heads[[target]] <- head
    }
  }
  memory$document_heads <- memory$document_heads[
    !names(memory$document_heads) %in% names(duplicate_of)
  ]

  entries <- memory$entries
  entries <- entries[!entries$entry_id %in% names(duplicate_of), , drop = FALSE]
  entries$feed_id[entries$feed_id == from] <- into
  memory$entries <- entries
  aliases <- memory$feed_url_aliases
  aliases$feed_id[aliases$feed_id == from] <- into
  gone <- memory$feeds$feed_id == from
  memory$feed_url_aliases <- rbind(
    aliases,
    data.frame(
      url = memory$feeds$feed_url[gone],
      feed_id = rep(into, sum(gone))
    )
  )
  memory$feeds <- memory$feeds[!gone, , drop = FALSE]
  for (reader_id in unique(readers)) {
    memory_project_group_folder(store, reader_id)
  }
  invisible(into)
}
