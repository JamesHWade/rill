# Each step of real questions and Orientations, kept on the Reader's own
# computer for a few days to find out why one went wrong. Off by default. See
# docs/adr/0013-keep-run-records-on-the-readers-own-computer.md.

run_records_config <- function(identity_mode) {
  days <- trimws(Sys.getenv("RILL_RUN_RECORDS_DAYS", unset = ""))
  days <- if (days %in% c("", "0")) {
    0L
  } else {
    env_positive_integer("RILL_RUN_RECORDS_DAYS", 0L)
  }
  if (days > 0L && !identity_mode %in% c("local", "tailscale")) {
    cli::cli_abort(
      c(
        "Rill keeps run records only for a Reader on their own computer.",
        "i" = "Unset {.envvar RILL_RUN_RECORDS_DAYS} on a hosted app."
      ),
      class = "rill_run_records_config_invalid"
    )
  }
  directory <- trimws(Sys.getenv("RILL_RUN_RECORDS_DIR", unset = ""))
  if (!nzchar(directory)) {
    directory <- file.path(tools::R_user_dir("rill", "data"), "run-records")
  }
  list(days = days, directory = path.expand(directory))
}

# Save what `agent` did once its run ends. A record that can't be saved never
# gets in the way of the answer.
keep_run_record <- function(live, agent, records) {
  if (!isTRUE(records$days > 0L) || inherits(agent, "error")) {
    return(invisible(NULL))
  }
  live$watch(on_change = function(run) {
    if (!agent_run_ended(run)) {
      return(NULL)
    }
    tryCatch(
      {
        # A question's story reaches the model in its instructions, so a record
        # without them can't show what the answer was based on.
        turns <- agent$get_turns(include_system_prompt = TRUE)
        write_run_record(records$directory, run, turns)
        delete_old_run_records(records)
      },
      error = function(error) {
        telemetry_log(
          "warn",
          "agent_run.record_failed",
          list(
            "agent.run_kind" = run$kind,
            "error.type" = class(error)[[1L]]
          )
        )
      }
    )
    NULL
  })
  invisible(NULL)
}

write_run_record <- function(directory, run, turns) {
  record <- list(
    run_id = run$run_id,
    kind = run$kind,
    status = run$status,
    terminal_reason = run$terminal_reason,
    model = run$pinned_inputs$model,
    turns = lapply(turns, \(turn) {
      plain_run_record(ellmer::contents_record(turn))
    })
  )
  name <- paste0(
    format(Sys.time(), "%Y%m%dT%H%M%SZ", tz = "UTC"),
    "-",
    run$kind,
    "-",
    substr(run$run_id, 1L, 12L),
    ".rds"
  )
  # Only the Reader's own account can read these.
  mask <- Sys.umask("077")
  on.exit(Sys.umask(mask), add = TRUE)
  dir.create(directory, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(directory, name)
  saveRDS(record, path)
  path
}

# A tool's error carries a backtrace, and with it the functions and settings
# that were in use. Its message is enough.
plain_run_record <- function(value) {
  if (inherits(value, "condition")) {
    return(conditionMessage(value))
  }
  if (is.list(value)) {
    value[] <- lapply(value, plain_run_record)
  }
  value
}

# Match only names that Rill writes, in case the folder holds anything else.
run_record_files <- function(directory) {
  list.files(
    directory,
    pattern = "^[0-9]{8}T[0-9]{6}Z-[a-z]+-[0-9a-f]{12}[.]rds$",
    full.names = TRUE
  )
}

# With records turned off, `days` is 0 and none are kept.
delete_old_run_records <- function(records) {
  files <- run_record_files(records$directory)
  old <- files[file.mtime(files) <= Sys.time() - records$days * 86400]
  unlink(old)
  invisible(old)
}

read_run_record <- function(path) {
  record <- readRDS(path)
  record$turns <- lapply(record$turns, ellmer::contents_replay)
  record
}

# One line for each record, newest first, with what scans noticed about it.
run_records_overview <- function(directory) {
  vapply(
    rev(run_record_files(directory)),
    function(path) {
      record <- read_run_record(path)
      findings <- scans::scan_trajectories(scans::as_trajectory(record$turns))
      paste0(
        tools::file_path_sans_ext(basename(path)),
        ": ",
        record$status,
        " (",
        record$terminal_reason %||% "no reason",
        ")",
        if (nrow(findings)) paste0(". ", toString(unique(findings$label)))
      )
    },
    "",
    USE.NAMES = FALSE
  )
}
