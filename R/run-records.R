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
keep_run_record <- function(live, agent, records, evidence = NULL) {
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
        citations <- if (!is.null(evidence) && complete_question(run)) {
          tryCatch(
            citation_counts(
              live$text,
              live$evidence,
              evidence$lookups(),
              evidence$basis(run$pinned_inputs$question)
            ),
            error = \(error) NULL
          )
        }
        write_run_record(records$directory, run, turns, citations)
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

write_run_record <- function(directory, run, turns, citations = NULL) {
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
  record$citations <- citations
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

complete_question <- function(run) {
  # A limit can be reached on the same request that finished the answer.
  identical(run$kind, "question") &&
    identical(run$status, "completed") &&
    !answer_is_partial(run)
}

# Counts have fixed names. Neither the model's words nor its marker IDs belong
# in the summary. Each statement counts once, whatever it cites or lacks.
citation_counts <- function(text, passages, lookups, basis) {
  text <- without_footnotes(text)
  boundaries <- answer_boundaries(text)
  statements <- regmatches(text, boundaries, invert = TRUE)[[1L]]
  between <- regmatches(text, boundaries)[[1L]]
  checks <- answer_checks(statements, between, passages, basis)
  # A marker covers its paragraph. What's between two statements isn't one.
  covered <- answer_covered(statements, answer_blocks(statements, between)) &
    grepl("[\\p{L}\\p{N}]", statements, perl = TRUE)
  uncited <- answer_uncited(statements, between)
  c(
    lookups,
    accepted = sum(covered & checks == ""),
    missing = sum(checks[uncited] == ""),
    marker = sum(checks == "marker"),
    quantity = sum(checks == "quantity"),
    quotation = sum(checks == "quotation")
  )
}

# Older records retain the supplied story and tool results. Only use a replay
# when lookup results agree, including the numbers assigned to the passages.
replay_citation_counts <- function(turns) {
  prompt <- turns[[1L]]
  answer <- turns[[length(turns)]]
  if (
    !inherits(prompt, "ellmer::SystemTurn") ||
      !inherits(answer, "ellmer::AssistantTurn") ||
      !store_scalar_string(answer@text)
  ) {
    return(NULL)
  }
  source <- reading_eval_sent_document(prompt@text)
  if (!store_scalar_string(source)) {
    return(NULL)
  }
  evidence <- answer_evidence(list(markdown = source))
  asked <- Filter(\(turn) inherits(turn, "ellmer::UserTurn"), turns)
  for (turn in turns) {
    for (result in turn@contents) {
      if (
        !inherits(result, "ellmer::ContentToolResult") ||
          !identical(result@request@name, "cite_passages")
      ) {
        next
      }
      if (
        !is.null(result@error) ||
          !identical(
            evidence$cite(result@request@arguments$quotes),
            result@value
          )
      ) {
        return(NULL)
      }
    }
  }
  citation_counts(
    answer@text,
    evidence$passages(),
    evidence$lookups(),
    evidence$basis(lapply(asked, \(turn) turn@text))
  )
}

citation_summary <- function(record) {
  if (!complete_question(record)) {
    return(switch(
      record$status,
      failed = "Failed. No complete answer to check.",
      interrupted = "Interrupted. No complete answer to check.",
      cancelled = "Cancelled. No complete answer to check.",
      completed = "Partial answer. Citations unchecked.",
      "Citation counts unavailable."
    ))
  }
  counts <- record$citations
  replay <- is.null(counts)
  if (replay) {
    counts <- replay_citation_counts(lapply(
      record$turns,
      ellmer::contents_replay
    ))
  }
  if (!is.integer(counts) || anyNA(counts) || any(counts < 0L)) {
    return("Citation counts unavailable.")
  }
  # Records from before 2027 can count "negation", when Rill still guessed at
  # reversed meanings and replaced the statement.
  kinds <- c("marker", "negation", "quantity", "quotation")
  reasons <- counts[intersect(kinds, names(counts))]
  flagged <- sum(reasons)
  reasons <- reasons[reasons > 0L]
  total <- counts[["accepted"]] + counts[["missing"]] + flagged
  lookups <- if (counts[["requested"]]) {
    sprintf(
      "%d/%d quotations found",
      counts[["matched"]],
      counts[["requested"]]
    )
  } else {
    "no quotations requested"
  }
  statements <- if (total) {
    sprintf(
      "%d/%d statements passed, %d uncited, %d flagged%s",
      counts[["accepted"]],
      total,
      counts[["missing"]],
      flagged,
      if (flagged) {
        paste0(" (", toString(paste(names(reasons), reasons)), ")")
      } else {
        ""
      }
    )
  } else {
    "no statements to check"
  }
  paste(
    if (replay) "Replayed" else "Recorded",
    lookups,
    statements,
    sep = " | "
  )
}

run_citation_report <- function(directory) {
  files <- run_record_files(directory)
  files <- files[grepl("-question-", basename(files), fixed = TRUE)]
  if (!length(files)) {
    return("No question records found.")
  }
  vapply(
    rev(files),
    function(path) {
      # An unreadable or incompatible record must not print private error text
      # or hide results from the other runs.
      summary <- tryCatch(
        suppressWarnings(citation_summary(readRDS(path))),
        error = \(error) "Citation counts unavailable."
      )
      paste(tools::file_path_sans_ext(basename(path)), summary)
    },
    "",
    USE.NAMES = FALSE
  )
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
