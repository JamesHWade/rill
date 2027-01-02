store_list_entries <- function(
  store,
  reader_id,
  view = "unread",
  feed_id = NULL,
  limit = 100L,
  sort = "newest",
  now = Sys.time(),
  timezone = Sys.timezone(),
  include_content = TRUE,
  entry_ids = NULL,
  folder = NULL,
  group_ids = NULL,
  group_match = "any",
  ungrouped = FALSE,
  search = NULL
) {
  group_match <- match.arg(group_match, c("any", "all"))
  view <- normalize_entry_view(view)
  sort <- normalize_entry_sort(sort)
  limit <- max(1L, as.integer(limit))
  window <- entry_view_window(view, now, timezone)
  terms <- parse_search_query(search)

  if (identical(store$mode, "postgres")) {
    scope <- library_scope_sql(
      list(reader_id),
      feed_id = feed_id,
      folder = folder,
      group_ids = group_ids,
      group_match = group_match,
      ungrouped = ungrouped,
      before = window$before
    )
    found <- search_filter_sql(terms, scope$parameters)
    clauses <- c(scope$sql, found$sql)
    parameters <- found$parameters
    if (!is.null(entry_ids)) {
      slots <- seq_along(entry_ids) + length(parameters)
      clauses <- c(
        clauses,
        if (length(entry_ids)) {
          paste0("e.entry_id IN (", paste0("$", slots, collapse = ", "), ")")
        } else {
          "FALSE"
        }
      )
      parameters <- c(parameters, as.list(entry_ids))
    }
    within <- entry_view_sql(view, window$since, parameters)
    clauses <- c(clauses, within$sql)
    parameters <- within$parameters
    unread <- identical(view, "unread")
    query <- function(recent) {
      if (recent) {
        date <- if (sort == "newest") entry_date_sql() else "e.inserted_at"
        clauses <- c(clauses, library_recent_sql(date))
      }
      DBI::dbGetQuery(
        store$pool,
        paste(
          "SELECT",
          entry_columns_sql(include_content),
          ", COALESCE(NULLIF(sub.display_title, ''), f.title) AS feed_title,",
          "f.title AS source_feed_title, f.site_url, sub.folder,",
          "s.read_at, s.read_reason, COALESCE(s.starred, false) AS starred,",
          "COALESCE(s.saved, false) AS saved, s.last_opened_at",
          library_from_sql(state = TRUE),
          "WHERE",
          paste(clauses, collapse = " AND "),
          "ORDER BY",
          entry_sort_sql(sort, indexed = recent || !unread),
          "LIMIT",
          limit
        ),
        params = parameters
      )
    }
    whole_library <- length(parameters) == 1L && !ungrouped
    if (unread && whole_library && sort %in% c("newest", "recently_added")) {
      rows <- query(recent = TRUE)
      if (nrow(rows) == limit) {
        return(rows)
      }
    }
    return(query(recent = FALSE))
  }

  entries <- memory_library_entries(
    store,
    reader_id,
    feed_id = feed_id,
    folder = folder,
    group_ids = group_ids,
    group_match = group_match,
    ungrouped = ungrouped,
    before = window$before
  )
  if (!is.null(entry_ids)) {
    entries <- entries[entries$entry_id %in% entry_ids, , drop = FALSE]
  }
  if (length(terms)) {
    entries <- memory_search_entries(store, reader_id, entries, terms)
  }
  entries <- memory_view_entries(store, reader_id, entries, view, window$since)
  if (!include_content) {
    entries$feed_content <- NULL
  }
  entries <- entries[entry_sort_index(entries, sort), , drop = FALSE]
  utils::head(entries, limit)
}

# The part of a view that depends on a story's date and state. `library_scope_sql()`
# has the end of its dates.
entry_view_sql <- function(view, since, parameters) {
  clauses <- switch(
    view,
    unread = library_unread_sql(),
    starred = "s.starred",
    saved = "s.saved"
  )
  if (!is.null(since)) {
    parameters[[length(parameters) + 1L]] <- since
    clauses <- c(
      clauses,
      paste0(entry_date_sql(), " >= $", length(parameters))
    )
  }
  list(sql = clauses, parameters = parameters)
}

memory_view_entries <- function(store, reader_id, entries, view, since) {
  if (!is.null(since)) {
    entries <- entries[
      # As numbers, since comparing two time zones warns.
      as.numeric(entry_effective_time(entries)) >= as.numeric(since),
      ,
      drop = FALSE
    ]
  }
  entries <- memory_entry_details(store, reader_id, entries)
  switch(
    view,
    unread = entries[
      memory_unread(store, reader_id, entries),
      ,
      drop = FALSE
    ],
    starred = entries[entries$starred, , drop = FALSE],
    saved = entries[entries$saved, , drop = FALSE],
    entries
  )
}

memory_entry_details <- function(store, reader_id, entries) {
  feeds <- store$memory$feeds
  feed <- match(entries$feed_id, feeds$feed_id)
  subscriptions <- store$memory$subscriptions
  subscriptions <- subscriptions[subscriptions$reader_id == reader_id, ]
  subscription <- match(entries$feed_id, subscriptions$feed_id)
  display_title <- subscriptions$display_title[subscription]
  entries$source_feed_title <- feeds$title[feed]
  entries$feed_title <- ifelse(
    is.na(display_title) | !nzchar(display_title),
    entries$source_feed_title,
    display_title
  )
  entries$site_url <- feeds$site_url[feed]
  entries$folder <- subscriptions$folder[subscription]

  state <- store$memory$state
  state <- state[state$reader_id == reader_id, ]
  index <- match(entries$entry_id, state$entry_id)
  entries$read_at <- state$read_at[index]
  entries$read_reason <- state$read_reason[index]
  entries$starred <- state$starred[index] %in% TRUE
  entries$saved <- state$saved[index] %in% TRUE
  entries$last_opened_at <- state$last_opened_at[index]
  entries
}

normalize_entry_view <- function(view) {
  allowed <- c(
    "all",
    "unread",
    "starred",
    "saved",
    "today",
    "week",
    "month"
  )
  if (
    !is.character(view) ||
      length(view) != 1L ||
      is.na(view) ||
      !view %in% allowed
  ) {
    return("unread")
  }
  view
}

reader_calendar_now <- function() {
  Sys.time()
}

normalize_reader_timezone <- function(timezone) {
  if (!rlang::is_string(timezone) || !timezone %in% OlsonNames()) {
    return("UTC")
  }
  timezone
}

entry_view_window <- function(
  view,
  now = Sys.time(),
  timezone = Sys.timezone()
) {
  view <- normalize_entry_view(view)
  if (!view %in% c("today", "week", "month")) {
    return(list(since = NULL, before = NULL))
  }
  if (
    !is.character(timezone) ||
      length(timezone) != 1L ||
      is.na(timezone) ||
      !nzchar(timezone)
  ) {
    timezone <- "UTC"
  }

  local_day <- as.Date(format(now, "%Y-%m-%d", tz = timezone))
  start_day <- switch(
    view,
    today = local_day,
    week = local_day - ((as.POSIXlt(now, tz = timezone)$wday + 6L) %% 7L),
    month = as.Date(format(now, "%Y-%m-01", tz = timezone))
  )
  end_day <- switch(
    view,
    today = start_day + 1L,
    week = start_day + 7L,
    month = seq(start_day, by = "month", length.out = 2L)[[2]]
  )
  list(
    since = as.POSIXct(paste(start_day, "00:00:00"), tz = timezone),
    before = as.POSIXct(paste(end_day, "00:00:00"), tz = timezone)
  )
}

normalize_entry_sort <- function(sort) {
  allowed <- c("newest", "oldest", "recently_added", "feed", "title")
  if (
    !is.character(sort) ||
      length(sort) != 1L ||
      is.na(sort) ||
      !sort %in% allowed
  ) {
    return("newest")
  }
  sort
}

entry_date_sql <- function() {
  "COALESCE(e.published_at, e.inserted_at)"
}

# `indexed = FALSE` is for unread stories only, whose `read_at` is always NULL.
# Naming it changes no order, but makes PostgreSQL leave out read stories before
# it sorts, instead of sorting the Library and checking stories one at a time.
entry_sort_sql <- function(sort, indexed = TRUE) {
  by <- function(date) {
    if (indexed) date else paste0("COALESCE(s.read_at, ", date, ")")
  }
  effective <- by(entry_date_sql())
  switch(
    normalize_entry_sort(sort),
    newest = paste(effective, "DESC, e.entry_id"),
    oldest = paste(effective, "ASC, e.entry_id"),
    recently_added = paste(
      by("e.inserted_at"),
      "DESC,",
      effective,
      "DESC, e.entry_id"
    ),
    feed = paste(
      paste0(
        "lower(COALESCE(NULLIF(sub.display_title, ''), f.title)) ",
        "COLLATE \"C\","
      ),
      entry_date_sql(),
      "DESC, e.entry_id"
    ),
    title = paste(
      "lower(e.title) COLLATE \"C\",",
      entry_date_sql(),
      "DESC, e.entry_id"
    )
  )
}

entry_effective_time <- function(entries) {
  published <- suppressWarnings(as.POSIXct(entries$published_at, tz = "UTC"))
  inserted <- suppressWarnings(as.POSIXct(entries$inserted_at, tz = "UTC"))
  published[is.na(published)] <- inserted[is.na(published)]
  published
}

entry_sort_index <- function(entries, sort) {
  published <- entry_effective_time(entries)
  inserted <- suppressWarnings(as.POSIXct(entries$inserted_at, tz = "UTC"))
  published <- as.numeric(published)
  inserted <- as.numeric(inserted)
  entry_id <- as.character(entries$entry_id)

  switch(
    normalize_entry_sort(sort),
    newest = order(-published, entry_id, na.last = TRUE, method = "radix"),
    oldest = order(published, entry_id, na.last = TRUE, method = "radix"),
    recently_added = order(
      -inserted,
      -published,
      entry_id,
      na.last = TRUE,
      method = "radix"
    ),
    feed = order(
      tolower(as.character(entries$feed_title)),
      -published,
      entry_id,
      na.last = TRUE,
      method = "radix"
    ),
    title = order(
      tolower(as.character(entries$title)),
      -published,
      entry_id,
      na.last = TRUE,
      method = "radix"
    )
  )
}

store_get_entry <- function(store, reader_id, entry_id) {
  rows <- store_list_entries(
    store,
    reader_id,
    view = "all",
    entry_ids = entry_id,
    limit = 1L
  )
  if (!nrow(rows)) NULL else as.list(rows)
}

store_get_entry_for_document_pin <- function(store, reader_id, document_id) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT",
        entry_columns_sql(),
        ", COALESCE(NULLIF(sub.display_title, ''), f.title) AS feed_title,",
        "f.title AS source_feed_title, f.site_url, sub.folder,",
        "s.read_at, s.read_reason, COALESCE(s.starred, false) AS starred,",
        "COALESCE(s.saved, false) AS saved, s.last_opened_at",
        "FROM documents d JOIN entries e ON e.entry_id = d.entry_id",
        "JOIN feeds f ON f.feed_id = e.feed_id",
        paste(
          "LEFT JOIN subscriptions sub ON sub.feed_id = e.feed_id",
          "AND sub.reader_id = $1"
        ),
        "LEFT JOIN entry_state s ON s.entry_id = e.entry_id",
        "AND s.reader_id = $1",
        "WHERE d.document_id = $2 AND (d.reader_id = $1 OR (",
        "d.reader_id IS NULL AND (EXISTS (SELECT 1 FROM agent_runs ar",
        paste(
          "WHERE ar.reader_id = $1",
          "AND (ar.pinned_inputs ->> 'document_id' = $2",
          paste(
            "OR COALESCE(ar.pinned_inputs -> 'document_ids', '[]'::jsonb)",
            "? $2))"
          )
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
    return(as.list(rows[1L, , drop = FALSE]))
  }

  document <- store_get_document_by_id(store, reader_id, document_id)
  if (is.null(document)) {
    return(NULL)
  }
  if (
    is.na(document$reader_id) &&
      !memory_document_is_pinned(store, reader_id, document_id)
  ) {
    return(NULL)
  }
  entry_index <- match(document$entry_id, store$memory$entries$entry_id)
  if (is.na(entry_index)) {
    return(NULL)
  }

  as.list(memory_entry_details(
    store,
    reader_id,
    store$memory$entries[entry_index, , drop = FALSE]
  ))
}

store_find_entry_by_url <- function(
  store,
  reader_id,
  source_url,
  canonical_url = source_url,
  except = NULL
) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT",
        entry_columns_sql(),
        library_from_sql(),
        "WHERE (e.url IN ($2, $3) OR e.canonical_url IN ($2, $3)) AND",
        library_visible_sql(),
        "AND e.entry_id <> $4",
        "ORDER BY e.inserted_at, e.entry_id LIMIT 1"
      ),
      params = list(reader_id, source_url, canonical_url, except %||% "")
    )
    if (!nrow(rows)) {
      return(NULL)
    }
    return(as.list(rows[1, , drop = FALSE]))
  }

  entries <- memory_library_entries(store, reader_id)
  urls <- c(source_url, canonical_url)
  row <- entries[
    !entries$entry_id %in% except &
      (entries$url %in%
        urls |
        (!is.na(entries$canonical_url) & entries$canonical_url %in% urls)),
    ,
    drop = FALSE
  ]
  if (!nrow(row)) {
    return(NULL)
  }
  as.list(row[1, , drop = FALSE])
}

# The oldest story that has `url` once tracking is taken out of its address.
store_find_tracked_entry <- function(store, reader_id, url, except = NULL) {
  wanted <- link_preview_url_variants(without_tracking(sub("#.*$", "", url)))
  pages <- paste0(sub("/*([?#].*)?$", "", url), c("", "/"))
  if (identical(store$mode, "postgres")) {
    entries <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT e.entry_id, e.url, e.canonical_url",
        library_from_sql(),
        "WHERE (split_part(e.url, '?', 1) IN ($2, $3)",
        "OR split_part(e.canonical_url, '?', 1) IN ($2, $3)) AND",
        library_visible_sql(),
        "AND e.entry_id <> $4 ORDER BY e.inserted_at, e.entry_id"
      ),
      params = list(reader_id, pages[[1L]], pages[[2L]], except %||% "")
    )
  } else {
    entries <- memory_library_entries(store, reader_id)
    entries <- entries[!entries$entry_id %in% except, , drop = FALSE]
  }
  matches <- function(addresses) {
    tracked <- grepl("?", addresses, fixed = TRUE)
    addresses[tracked] <- vapply(
      addresses[tracked],
      without_tracking,
      character(1)
    )
    addresses %in% wanted
  }
  found <- which(matches(entries$url) | matches(entries$canonical_url))
  if (length(found)) {
    store_get_entry(store, reader_id, entries$entry_id[[found[[1L]]]])
  }
}

# Feeds repeat most of their Entries on every poll, so only what changed is
# written.
store_upsert_entries <- function(store, entries) {
  entries <- entry_preview_columns(entries)
  entries <- entries[
    !duplicated(entries[c("feed_id", "external_id")]),
    ,
    drop = FALSE
  ]
  if (!nrow(entries)) {
    return(invisible(0L))
  }
  published <- c(
    "url",
    "canonical_url",
    "title",
    "author",
    "summary",
    "feed_content",
    "preview_image_url",
    "preview_image_alt",
    "published_at",
    "content_hash"
  )

  if (identical(store$mode, "postgres")) {
    columns <- c("entry_id", "feed_id", "external_id", published)
    types <- ifelse(columns == "published_at", "timestamptz", "text")
    added <- DBI::dbGetQuery(
      store$pool,
      paste0(
        "INSERT INTO entries (",
        paste(columns, collapse = ", "),
        ") SELECT ",
        paste(columns, collapse = ", "),
        " FROM jsonb_to_recordset($1::jsonb) AS incoming(",
        paste(columns, types, collapse = ", "),
        ") ON CONFLICT (feed_id, external_id) DO UPDATE SET ",
        paste(published, "= EXCLUDED.", published, sep = "", collapse = ", "),
        " WHERE (",
        paste0("entries.", published, collapse = ", "),
        ") IS DISTINCT FROM (",
        paste0("EXCLUDED.", published, collapse = ", "),
        ") RETURNING (xmax = 0) AS inserted"
      ),
      params = list(as.character(
        jsonlite::toJSON(entries[columns], na = "null")
      ))
    )
    return(invisible(sum(added$inserted)))
  }

  current <- store$memory$entries
  index <- match(
    paste(entries$feed_id, entries$external_id, sep = "\r"),
    paste(current$feed_id, current$external_id, sep = "\r")
  )
  known <- !is.na(index)
  current[index[known], published] <- entries[known, published]
  store$memory$entries <- rbind(
    current,
    entries[!known, names(current), drop = FALSE]
  )
  invisible(sum(!known))
}
