# Lists, counts, and changes share these rules, so they always agree about which
# Feed Entries a Reader can see and which belong to the scope on screen.

entry_columns_sql <- function(include_content = TRUE, alias = "e") {
  columns <- names(empty_entries())
  if (!include_content) {
    columns <- setdiff(columns, "feed_content")
  }
  paste0(alias, ".", columns, collapse = ", ")
}

# `state` adds the Reader's state as `s`, which `library_unread_sql()` needs.
library_from_sql <- function(reader = "$1", state = FALSE) {
  paste(
    "FROM entries e JOIN feeds f ON f.feed_id = e.feed_id",
    "JOIN subscriptions sub ON sub.feed_id = e.feed_id AND sub.reader_id =",
    reader,
    if (state) library_state_sql(reader)
  )
}

library_state_sql <- function(reader = "$1") {
  paste(
    "LEFT JOIN entry_state s ON s.entry_id = e.entry_id AND s.reader_id =",
    reader
  )
}

library_followed_sql <- function() {
  "(sub.status = 'active' AND f.source_kind <> 'capture')"
}

kept_state_sql <- function(alias) {
  flags <- c("last_opened_at IS NOT NULL", "starred", "saved")
  paste0("(", paste0(alias, ".", flags, collapse = " OR "), ")")
}

# Archiving a Feed leaves the stories its Reader opened, starred, or saved
# (ADR 0015).
library_kept_sql <- function(reader = "$1") {
  paste0(
    "(f.source_kind <> 'capture' AND EXISTS (SELECT 1 FROM entry_state kept",
    " WHERE kept.reader_id = ",
    reader,
    " AND kept.entry_id = e.entry_id AND ",
    kept_state_sql("kept"),
    "))"
  )
}

# A Reader keeps their own Captures after archiving a Feed (ADR 0007), and the
# links they sent that have no text yet (ADR 0033).
library_visible_sql <- function(reader = "$1") {
  paste0(
    "(",
    library_followed_sql(),
    " OR ",
    library_kept_sql(reader),
    " OR ",
    library_captured_sql(reader),
    ")"
  )
}

library_captured_sql <- function(reader = "$1") {
  paste0(
    "(EXISTS (SELECT 1 FROM documents own WHERE own.entry_id = e.entry_id",
    " AND own.reader_id = ",
    reader,
    ") OR EXISTS (SELECT 1 FROM sent_links link",
    " WHERE link.entry_id = e.entry_id AND link.reader_id = ",
    reader,
    "))"
  )
}

# How long a story waits in Unread. One that the Reader opened, starred, saved,
# or captured waits until they read it (ADR 0023).
unread_days <- 30L

unread_cutoff_sql <- function() {
  paste0("(now() - interval '", unread_days, " days')")
}

# COALESCE hides the test from the planner. Its statistics say that a Reader who
# has caught up has nothing unread, and it then reads new stories the slow way.
library_unread_sql <- function(reader = "$1") {
  paste0(
    "(COALESCE(s.read_at IS NULL, true) AND (",
    entry_date_sql(),
    " >= ",
    unread_cutoff_sql(),
    " OR ",
    kept_state_sql("s"),
    " OR ",
    library_captured_sql(reader),
    "))"
  )
}

# An index finds recent unread stories at once, but it has to step over every
# read story to reach older ones. A query for unread stories therefore looks
# among the newest 2,000 first, and sorts the whole Library only for more.
library_recent_sql <- function(date) {
  paste(
    date,
    ">= COALESCE((SELECT",
    date,
    "FROM entries e ORDER BY",
    date,
    "DESC OFFSET 2000 LIMIT 1), '-infinity')"
  )
}

# The Reading Copy: a followed Feed or a kept story offers the Reader's selection
# or the shared default, and any other Entry offers only their own Captures.
library_document_sql <- function(reader = "$1") {
  paste(
    "CASE WHEN",
    library_followed_sql(),
    "OR",
    library_kept_sql(reader),
    "THEN COALESCE(selected.document_id, public.document_id) ELSE (",
    "SELECT own.document_id FROM documents own WHERE own.reader_id =",
    reader,
    "AND own.entry_id = e.entry_id ORDER BY",
    "(own.document_id = selected.document_id) DESC NULLS LAST,",
    "own.received_at DESC LIMIT 1) END"
  )
}

library_document_joins_sql <- function(reader = "$1") {
  paste(
    "LEFT JOIN reader_document_selections selected",
    "ON selected.entry_id = e.entry_id AND selected.reader_id =",
    reader,
    "LEFT JOIN public_document_heads public ON public.entry_id = e.entry_id"
  )
}

library_entry_sql <- function(reader = "$1", entry = "$2") {
  paste(
    "SELECT e.entry_id, e.feed_id",
    library_from_sql(reader),
    "WHERE e.entry_id =",
    entry,
    "AND",
    library_visible_sql(reader),
    "FOR SHARE OF sub"
  )
}

library_scope_sql <- function(
  parameters,
  feed_id = NULL,
  folder = NULL,
  group_ids = NULL,
  group_match = "any",
  ungrouped = FALSE,
  before = NULL,
  as_of = NULL
) {
  clauses <- library_visible_sql("$1")
  add <- function(sql, value) {
    parameters[[length(parameters) + 1L]] <<- value
    clauses <<- c(clauses, paste0(sql, "$", length(parameters)))
  }
  if (!is.null(feed_id) && nzchar(feed_id)) {
    add("e.feed_id = ", feed_id)
  }
  if (!is.null(folder)) {
    add("sub.folder = ", folder)
  }
  if (!is.null(before)) {
    add(paste(entry_date_sql(), "< "), before)
  }
  if (!is.null(as_of)) {
    add("e.inserted_at <= ", as_of)
  }
  groups <- group_filter_sql(group_ids, group_match, ungrouped, parameters)
  if (!is.null(folder) || !is.null(groups$sql)) {
    # Only active Subscriptions belong to Groups (ADR 0009).
    clauses <- c(clauses, "sub.status = 'active'", groups$sql)
  }
  list(
    sql = paste(clauses, collapse = " AND "),
    parameters = groups$parameters
  )
}

# The newest arrival, as an exact marker of what a list could have shown. It is
# read from the store because its clock and the app's clock can differ.
store_library_as_of <- function(store) {
  if (identical(store$mode, "postgres")) {
    return(
      DBI::dbGetQuery(
        store$pool,
        "SELECT max(inserted_at)::text AS as_of FROM entries"
      )$as_of[[1L]]
    )
  }
  inserted <- store$memory$entries$inserted_at
  if (!length(inserted)) {
    return(NA_character_)
  }
  inserted[[which.max(as.POSIXct(inserted, tz = "UTC"))]]
}

store_count_unread <- function(
  store,
  reader_id,
  feed_id = NULL,
  folder = NULL,
  group_ids = NULL,
  group_match = "any",
  ungrouped = FALSE,
  before = NULL,
  as_of = NULL
) {
  if (identical(store$mode, "postgres")) {
    scope <- library_scope_sql(
      list(reader_id),
      feed_id = feed_id,
      folder = folder,
      group_ids = group_ids,
      group_match = group_match,
      ungrouped = ungrouped,
      before = before,
      as_of = as_of
    )
    return(
      DBI::dbGetQuery(
        store$pool,
        paste(
          "SELECT count(*)::integer AS unread",
          library_from_sql(state = TRUE),
          "WHERE",
          scope$sql,
          "AND",
          library_unread_sql()
        ),
        params = scope$parameters
      )$unread[[1L]]
    )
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
  sum(memory_unread(store, reader_id, entries))
}

memory_followed_feed_ids <- function(store, reader_id) {
  subscriptions <- store$memory$subscriptions
  feeds <- store$memory$feeds
  setdiff(
    subscriptions$feed_id[
      subscriptions$reader_id == reader_id & subscriptions$status == "active"
    ],
    feeds$feed_id[feeds$source_kind == "capture"]
  )
}

memory_library_entries <- function(
  store,
  reader_id,
  feed_id = NULL,
  folder = NULL,
  group_ids = NULL,
  group_match = "any",
  ungrouped = FALSE,
  before = NULL,
  as_of = NULL
) {
  entries <- store$memory$entries
  subscriptions <- store$memory$subscriptions
  subscriptions <- subscriptions[
    subscriptions$reader_id == reader_id,
    ,
    drop = FALSE
  ]
  active_ids <- subscriptions$feed_id[subscriptions$status == "active"]
  keep <- entries$feed_id %in%
    memory_followed_feed_ids(store, reader_id) |
    (entries$feed_id %in%
      subscriptions$feed_id &
      entries$entry_id %in%
        c(
          memory_captured_entry_ids(store, reader_id),
          memory_kept_entry_ids(store, reader_id)
        ))

  if (!is.null(feed_id) && nzchar(feed_id)) {
    keep <- keep & entries$feed_id == feed_id
  }
  if (!is.null(folder)) {
    in_folder <- subscriptions$feed_id[subscriptions$folder == folder]
    keep <- keep & entries$feed_id %in% intersect(active_ids, in_folder)
  }
  grouped <- store_group_feed_ids(
    store,
    reader_id,
    group_ids,
    group_match,
    ungrouped
  )
  if (!is.null(grouped)) {
    keep <- keep & entries$feed_id %in% intersect(active_ids, grouped)
  }
  if (!is.null(before)) {
    # As numbers, since comparing two time zones warns.
    keep <- keep &
      as.numeric(entry_effective_time(entries)) < as.numeric(before)
  }
  if (!is.null(as_of)) {
    keep <- keep &
      as.POSIXct(entries$inserted_at, tz = "UTC") <=
        as.POSIXct(as_of, tz = "UTC")
  }
  entries[keep %in% TRUE, , drop = FALSE]
}

memory_kept_entry_ids <- function(store, reader_id) {
  state <- store$memory$state
  state$entry_id[
    state$reader_id == reader_id &
      (!is.na(state$last_opened_at) | state$starred | state$saved)
  ]
}

memory_captured_entry_ids <- function(store, reader_id) {
  vapply(
    Filter(
      \(record) identical(record$reader_id, reader_id),
      c(store$memory$documents, store$memory$sent_links)
    ),
    `[[`,
    character(1),
    "entry_id"
  )
}

memory_read_entry_ids <- function(store, reader_id) {
  state <- store$memory$state
  state$entry_id[state$reader_id == reader_id & !is.na(state$read_at)]
}

entry_is_recent <- function(entries) {
  as.numeric(entry_effective_time(entries)) >=
    as.numeric(Sys.time()) - unread_days * 24 * 60 * 60
}

# Whether starring or saving this story decides if it is in Unread. That takes
# an old story its Reader never opened, or one that left the Library with its
# last flag.
store_flag_moves_unread <- function(store, reader_id, entry_id) {
  entry <- store_get_entry(store, reader_id, entry_id)
  is.null(entry) ||
    (is.na(entry$read_at) &&
      is.na(entry$last_opened_at) &&
      !entry_is_recent(entry))
}

# The same rule as `library_unread_sql()`, for each row of `entries`.
memory_unread <- function(store, reader_id, entries) {
  waits <- entry_is_recent(entries) |
    entries$entry_id %in%
      c(
        memory_kept_entry_ids(store, reader_id),
        memory_captured_entry_ids(store, reader_id)
      )
  waits & !entries$entry_id %in% memory_read_entry_ids(store, reader_id)
}
