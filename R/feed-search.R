# A site can take as long as it likes to answer, so a worker looks for its Feed
# while the Reader who asked, and everyone else on the server, carries on.
start_feed_search <- function(address) {
  # Something that can't be an address doesn't need a worker to say so.
  feed_addresses(address)
  directory <- tempfile("rill-feed-search-")
  dir.create(directory, mode = "0700")
  launched <- FALSE
  on.exit(if (!launched) remove_worker_directory(directory), add = TRUE)
  process <- launch_feed_search(address, directory)
  launched <- TRUE
  list(process = process, directory = directory, started_at = Sys.time())
}

launch_feed_search <- function(address, directory) {
  start_worker("search_for_feed", list(address), directory)
}

# Requests and traces stay in the worker; the session needs only what to say.
search_for_feed <- function(address) {
  tryCatch(find_feed(address), error = function(error) {
    structure(
      list(message = conditionMessage(error), call = NULL, feeds = error$feeds),
      class = class(error)
    )
  })
}

# `NULL` while the worker looks, then what `find_feed()` gave or the condition
# that stopped it.
poll_feed_search <- function(job, timeout = 120) {
  running <- job$process$is_alive()
  waited <- as.numeric(difftime(Sys.time(), job$started_at, units = "secs"))
  if (running && waited < timeout) {
    return(NULL)
  }
  on.exit(close_feed_search(job), add = TRUE)
  if (running) {
    return(rlang::error_cnd(
      "rill_feed_search_timeout",
      message = "The site took too long to answer. Try again later."
    ))
  }
  tryCatch(job$process$get_result(), error = function(error) {
    rlang::error_cnd(
      "rill_feed_search_stopped",
      message = "Rill could not finish looking for the feed. Try again."
    )
  })
}

close_feed_search <- function(job) {
  if (job$process$is_alive()) {
    job$process$kill()
  }
  remove_worker_directory(job$directory)
  invisible(NULL)
}
