#!/usr/bin/env Rscript

pkgload::load_all(export_all = FALSE, helpers = FALSE, quiet = TRUE)

config <- rill:::rill_config()
if (config$demo_mode) {
  cli::cli_abort(c(
    "Can't check Feed polling health without a durable store.",
    "i" = "Set {.envvar DATABASE_URL} to a PostgreSQL connection string."
  ))
}

health <- tryCatch(
  rill:::polling_health_database(
    config$database_url,
    # One interval would report a healthy schedule as stale just before each run.
    stale_after_minutes = 2 * config$poll_interval_minutes
  ),
  error = function(error) {
    # Do not print the parent database condition: connection messages can
    # contain a hostname, username, or query parameter from DATABASE_URL.
    cat("status: unavailable\n")
    cat("diagnostic: polling health could not be read.\n")
    quit(save = "no", status = 2L)
  }
)

cat(rill:::format_polling_health(health), "\n", sep = "")
quit(
  save = "no",
  status = rill:::polling_health_exit_status(health)
)
