start_feed_refresh <- function(
  config,
  store,
  reader_id,
  feed_ids = NULL,
  failed_only = FALSE
) {
  request <- list(
    reader_id = reader_id,
    feed_ids = feed_ids,
    failed_only = failed_only
  )
  memory <- identical(store$mode, "memory")
  if (memory && isTRUE(store$memory$feed_poll_locked)) {
    return(list(
      result = list(
        status = "skipped_overlap",
        due_count = 0L,
        failed_count = 0L
      )
    ))
  }
  if (memory) {
    request$feeds <- select_reader_feeds(
      store,
      reader_id,
      feed_ids,
      failed_only
    )
    store$memory$feed_poll_locked <- TRUE
  } else {
    request$database_url <- config$database_url
  }
  directory <- tempfile("rill-feed-refresh-")
  dir.create(directory, mode = "0700")
  launched <- FALSE
  on.exit(
    {
      if (!launched) {
        unlink(directory, recursive = TRUE)
        if (memory) store$memory$feed_poll_locked <- FALSE
      }
    },
    add = TRUE
  )
  process <- launch_feed_refresh(request, directory)
  launched <- TRUE
  list2env(
    list(
      process = process,
      directory = directory,
      store = store,
      feeds = request$feeds,
      started_at = Sys.time(),
      closed = FALSE
    ),
    parent = emptyenv()
  )
}

launch_feed_refresh <- function(request, directory) {
  start_worker(
    "run_background_feed_refresh",
    list(request, directory),
    directory
  )
}

# Runs one of Rill's functions, given by name, in an R process of its own.
start_worker <- function(run, arguments, directory) {
  package_path <- getNamespaceInfo(asNamespace("rill"), "path")
  development <- file.exists(file.path(package_path, "R", "feed-refresh.R"))
  callr::r_bg(
    function(run, arguments, package_path, development) {
      if (development) {
        pkgload::load_all(
          package_path,
          export_all = FALSE,
          helpers = FALSE,
          quiet = TRUE
        )
      } else {
        loadNamespace("rill", lib.loc = dirname(package_path))
      }
      do.call(get(run, asNamespace("rill")), arguments)
    },
    args = list(run, arguments, package_path, development),
    supervise = TRUE,
    user_profile = FALSE,
    stdout = file.path(directory, "stdout"),
    stderr = file.path(directory, "stderr")
  )
}

run_background_feed_refresh <- function(
  request,
  directory,
  fetch = fetch_feeds
) {
  progress <- function(index, total, title) {
    path <- file.path(directory, "progress")
    saveRDS(
      list(status = "running", index = index, total = total, title = title),
      paste0(path, ".tmp")
    )
    file.rename(paste0(path, ".tmp"), path)
    invisible(NULL)
  }
  # A worker can't reach a store in this session's memory, so it only fetches
  # and the session saves what came back.
  if (!is.null(request$feeds)) {
    feeds <- request$feeds
    fetched <- list()
    for (batch in feed_poll_batches(feeds$feed_url)) {
      progress(length(fetched), nrow(feeds), feeds$title[[batch[[1L]]]])
      fetched[feeds$feed_id[batch]] <- fetch(feeds[batch, , drop = FALSE])
    }
    return(list(status = "fetched", fetched = fetched))
  }

  database_pool <- do.call(
    pool::dbPool,
    c(
      list(drv = RPostgres::Postgres()),
      postgres_connection_args(request$database_url),
      list(minSize = 1, maxSize = 3, idleTimeout = 60)
    )
  )
  store <- structure(
    list(mode = "postgres", pool = database_pool),
    class = "rill_store"
  )
  on.exit(rill_store_close(store), add = TRUE)
  refresh_reader_feeds(
    store,
    request$reader_id,
    request$feed_ids,
    request$failed_only,
    progress,
    fetch
  )
}

poll_feed_refresh <- function(job) {
  if (!is.null(job$result)) {
    return(job$result)
  }
  if (
    job$process$is_alive() &&
      difftime(Sys.time(), job$started_at, units = "mins") < 60
  ) {
    path <- file.path(job$directory, "progress")
    if (!file.exists(path)) {
      return(list(status = "running"))
    }
    return(tryCatch(
      readRDS(path),
      error = \(error) list(status = "running")
    ))
  }
  on.exit(close_feed_refresh(job), add = TRUE)
  if (job$process$is_alive()) {
    job$result <- list(status = "error")
    return(job$result)
  }
  result <- tryCatch(
    {
      result <- job$process$get_result()
      if (identical(result$status, "fetched")) {
        job$store$memory$feed_poll_locked <- FALSE
        run_feed_polling(
          job$store,
          select_feeds = \() job$feeds,
          failure_threshold = 1L,
          fetch = \(feeds) result$fetched[feeds$feed_id]
        )
      } else {
        result
      }
    },
    error = \(error) list(status = "error")
  )
  job$result <- result
  result
}

close_feed_refresh <- function(job) {
  if (is.null(job$process) || isTRUE(job$closed)) {
    return(invisible(NULL))
  }
  if (job$process$is_alive()) {
    job$process$kill()
  }
  remove_worker_directory(job$directory)
  if (identical(job$store$mode, "memory")) {
    job$store$memory$feed_poll_locked <- FALSE
  }
  job$closed <- TRUE
  invisible(NULL)
}

# Windows removes a deleted file, and so the directory holding it, only once
# every handle to the file is closed. A worker that was just stopped, or a virus
# scanner reading its logs, can hold one for a moment, so keep trying briefly.
remove_worker_directory <- function(directory, attempts = 10L, pause = 0.05) {
  for (attempt in seq_len(attempts)) {
    if (attempt > 1L) {
      Sys.sleep(pause)
    }
    unlink_directory(directory)
    if (!dir.exists(directory)) {
      return(invisible(TRUE))
    }
  }
  invisible(FALSE)
}

unlink_directory <- function(directory) {
  unlink(directory, recursive = TRUE)
}
