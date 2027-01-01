# Personal OS reads a projection of a single Reader's committed history.
# Never send the event, its payload, or the Reader's session ID to a file.
usage_enabled <- function(config) {
  store_scalar_string(config$usage_dir) &&
    isFALSE(config$demo_mode) &&
    isTRUE(config$identity_mode %in% c("local", "tailscale"))
}

usage_rows <- function(db, reader_id, since) {
  # Select only fixed codes. Even an unexpected type or a hand-edited payload
  # can't put text in the report. A reading_time row grows in place, so only
  # its first report is a signal. It is not another tap or a final duration.
  DBI::dbGetQuery(
    db,
    "
    WITH openings AS (
      SELECT session_id, received_at AS started,
        lead(received_at) OVER (PARTITION BY session_id ORDER BY received_at) AS ended,
        CASE WHEN payload->>'visit' ~ '^[0-9a-f]{8}$' THEN payload->>'visit' END AS visit,
        CASE payload->>'device'
          WHEN 'phone' THEN 'phone'
          WHEN 'computer' THEN 'computer'
        END AS device,
        payload->>'pick' AS pick
      FROM events WHERE reader_id = $1 AND event_type = 'app_opened'
    ), actions AS (
      SELECT happened_at, received_at, visit, device,
        event_type = 'app_opened' AND pick IS NOT NULL AS led,
        CASE event_type
          WHEN 'app_opened' THEN 'open'
          WHEN 'article_impression' THEN 'view'
          WHEN 'scroll_milestone' THEN 'view'
          WHEN 'reading_time' THEN 'view'
          WHEN 'page_hidden' THEN 'close'
          WHEN 'save_failed' THEN 'failed'
          ELSE 'tap'
        END AS kind,
        CASE event_type
          WHEN 'entry_opened' THEN CASE
            WHEN surface = 'orientation' AND payload->>'card_id' = pick THEN 'lead:open'
            ELSE 'entry:open' END
          WHEN 'article_impression' THEN 'entry:shown'
          WHEN 'reading_time' THEN 'entry:reading'
          WHEN 'scroll_milestone' THEN CASE payload->>'scroll_percent'
            WHEN '25' THEN 'scroll:25'
            WHEN '50' THEN 'scroll:50'
            WHEN '75' THEN 'scroll:75'
            WHEN '100' THEN 'scroll:100'
          END
          WHEN 'page_hidden' THEN 'entry:hide'
          WHEN 'open_original' THEN 'entry:original'
          WHEN 'star_changed' THEN CASE payload->>'value'
            WHEN 'true' THEN 'entry:star' WHEN 'false' THEN 'entry:unstar' END
          WHEN 'save_changed' THEN CASE payload->>'value'
            WHEN 'true' THEN 'entry:save' WHEN 'false' THEN 'entry:unsave' END
          WHEN 'save_failed' THEN 'entry:save'
          WHEN 'read_state_changed' THEN CASE payload->>'read'
            WHEN 'true' THEN 'entry:read' WHEN 'false' THEN 'entry:unread' END
          WHEN 'read_state_bulk_changed' THEN CASE
            WHEN payload->>'reason' = 'undo_bulk' THEN 'queue:undo'
            ELSE 'queue:read' END
          WHEN 'orientation_card_dismissed' THEN CASE
            WHEN payload->>'card_id' = pick THEN 'lead:skip' ELSE 'orientation:dismiss' END
          WHEN 'orientation_card_restored' THEN 'orientation:restore'
          WHEN 'orientation_theme_opened' THEN 'orientation:theme'
          WHEN 'feed_filter' THEN 'feed:filter'
          WHEN 'folder_filter' THEN 'folder:filter'
          WHEN 'feed_added' THEN 'feed:add'
          WHEN 'feed_moved' THEN 'feed:move'
          WHEN 'feed_renamed' THEN 'feed:rename'
          WHEN 'feed_unsubscribed' THEN 'feed:archive'
          WHEN 'feed_restored' THEN 'feed:restore'
          WHEN 'feeds_refreshed' THEN 'feed:refresh'
          WHEN 'groups_updated' THEN 'groups:update'
          WHEN 'opml_imported' THEN 'opml:import'
          WHEN 'opml_exported' THEN 'opml:export'
          WHEN 'document_captured' THEN 'entry:capture'
          WHEN 'memory.accept' THEN 'memory:accept'
          WHEN 'memory.withdraw' THEN 'memory:archive'
          WHEN 'today_preparation_requested' THEN 'today:prepare'
          WHEN 'today_prepared' THEN 'today:prepare'
        END AS what
      FROM events
      LEFT JOIN openings ON events.session_id = openings.session_id
        AND received_at >= started AND (ended IS NULL OR received_at < ended)
      WHERE reader_id = $1 AND isfinite(happened_at)
        AND received_at >= $2::timestamptz - interval '5 minutes'
    ), projected AS (
      SELECT happened_at, received_at, kind, device, what,
        -- The report treats the first view in a visit as the landing page.
        -- Reading signals describe a story, not a page change.
        CASE WHEN kind <> 'view' THEN visit END AS visit
      FROM actions WHERE kind = 'open' OR what IS NOT NULL
      UNION ALL
      SELECT happened_at, received_at, 'lead', device, 'orientation:pick', visit
      FROM actions WHERE led
    )
    SELECT to_char(happened_at AT TIME ZONE 'America/Detroit', 'YYYY-MM') AS month,
      statement_timestamp()::text AS through,
      json_strip_nulls(json_build_object(
        'app', 'rill',
        'at', to_char(happened_at AT TIME ZONE 'UTC', 'YYYY-MM-DD\"T\"HH24:MI:SS.MS\"Z\"'),
        'event', kind, 'visit', visit, 'device', device, 'what', what
      ))::text AS line
    FROM projected
    ORDER BY happened_at, received_at, kind = 'lead'",
    params = list(reader_id, since)
  )
}

usage_append <- function(path, lines) {
  if (store_scalar_string(Sys.readlink(path))) {
    stop("Usage files cannot be symbolic links.")
  }
  existing <- character()
  if (file.exists(path)) {
    if (!utils::file_test("-f", path) || !Sys.chmod(path, "0600")) {
      stop("Usage file is not private.")
    }
    existing <- readLines(path, warn = FALSE)
  }
  fresh <- setdiff(lines, existing)
  if (!length(fresh)) {
    return(0L)
  }

  # Keep a final line cut short by a crash separate from the next good line.
  file <- file(path, "a+b")
  on.exit(close(file))
  size <- file.size(path)
  if (size > 0) {
    seek(file, size - 1, rw = "read")
    if (!identical(readBin(file, "raw", 1L), charToRaw("\n"))) {
      writeBin(charToRaw("\n"), file)
    }
  }
  for (line in fresh) {
    writeBin(charToRaw(paste0(line, "\n")), file)
  }
  length(fresh)
}

# A manual backfill and the running reader may overlap. Serialize them and
# advance the checkpoint only after every month has closed successfully.
export_usage <- function(db, reader_id, directory) {
  if (!store_scalar_string(directory)) {
    return(0L)
  }
  # R can signal a short write or a failed close with a warning.
  withr::local_options(warn = 2)
  directory <- path.expand(directory)
  mask <- Sys.umask("0077")
  on.exit(Sys.umask(mask), add = TRUE)
  if (!dir.exists(directory)) {
    dir.create(directory, recursive = TRUE, mode = "0700")
  }
  if (
    !dir.exists(directory) ||
      store_scalar_string(Sys.readlink(directory)) ||
      !Sys.chmod(directory, "0700")
  ) {
    stop("Usage directory is not private.")
  }
  lock <- filelock::lock(file.path(directory, ".rill.lock"), timeout = 0)
  if (is.null(lock)) {
    return(0L)
  }
  on.exit(filelock::unlock(lock), add = TRUE)
  checkpoint <- file.path(directory, ".rill-through")
  since <- if (file.exists(checkpoint)) {
    readLines(checkpoint, n = 1L)
  } else {
    "-infinity"
  }
  rows <- usage_rows(db, reader_id, since)
  if (!nrow(rows)) {
    return(0L)
  }

  written <- 0L
  for (month in unique(rows$month)) {
    path <- file.path(directory, paste0("rill-", month, ".jsonl"))
    written <- written + usage_append(path, rows$line[rows$month == month])
  }
  next_file <- tempfile(".rill-", tmpdir = directory)
  on.exit(unlink(next_file), add = TRUE)
  writeLines(rows$through[[1L]], next_file)
  if (!file.rename(next_file, checkpoint)) {
    stop("Could not advance usage export.")
  }
  written
}

usage_connection <- function(database_url) {
  args <- postgres_connection_args(database_url)
  args$options <- paste(args$options, "-c default_transaction_read_only=on")
  do.call(DBI::dbConnect, c(list(drv = RPostgres::Postgres()), args))
}

# All access to the report directory happens in a supervised child process.
# A slow disk or a locked file must never hold up the Shiny event loop.
usage_worker <- function(database_url, reader_id, directory) {
  db <- NULL
  repeat {
    tryCatch(
      {
        if (is.null(db)) {
          db <- usage_connection(database_url)
        }
        export_usage(db, reader_id, directory)
      },
      error = function(error) {
        if (!is.null(db)) {
          try(DBI::dbDisconnect(db), silent = TRUE)
        }
        db <<- NULL
      }
    )
    Sys.sleep(30)
  }
}

start_usage_export <- function(config) {
  noop <- function() invisible(NULL)
  if (!usage_enabled(config)) {
    return(noop)
  }
  scratch <- tempfile("rill-usage-")
  worker <- tryCatch(
    {
      dir.create(scratch, mode = "0700")
      start_worker(
        "usage_worker",
        list(config$database_url, config$actor_id, config$usage_dir),
        scratch
      )
    },
    error = function(error) NULL
  )
  function() {
    if (!is.null(worker)) {
      try(worker$kill(), silent = TRUE)
    }
    unlink(scratch, recursive = TRUE)
    invisible(NULL)
  }
}
