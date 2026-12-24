# Look into one case of the reading checks with scans. From the repository root:
#
#   Rscript scripts/scan-reading-checks.R <output-directory> [case]
#
# This reads the log that scripts/evaluate-reading.R saved. It runs nothing
# again and calls no model. See docs/reading-evaluation.md.
arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments)) {
  stop("Give the directory that scripts/evaluate-reading.R wrote to.")
}
case <- if (length(arguments) > 1L) arguments[[2L]] else "stuck-orientation"
if (!requireNamespace("scans", quietly = TRUE)) {
  stop("Install scans first: pak::pak(\"JamesHWade/scans\")")
}
pkgload::load_all(".", quiet = TRUE)

logs <- list.files(file.path(arguments[[1L]], "logs"), full.names = TRUE)
if (!length(logs)) {
  stop("There is no log in ", file.path(arguments[[1L]], "logs"), ".")
}
samples <- vitals::vitals_log_read(
  logs[[which.max(file.mtime(logs))]],
  solver_chat = reading_eval_offline_chat()
)
if (!case %in% samples$id) {
  stop("The log has no case ", case, ". It has ", toString(samples$id), ".")
}
bundle <- scans::as_trajectory_vitals(samples[samples$id == case, ])

one_line <- function(value, width = 90L) {
  text <- if (is.character(value)) value else canonical_json(value)
  text <- gsub("\\s+", " ", paste(text, collapse = " "))
  if (nchar(text) > width) paste0(substr(text, 1L, width), "...") else text
}

events <- scans::trajectory_events(bundle)
steps <- events[!is.na(events$name) | !is.na(events$call_id), ]
step_of <- stats::setNames(seq_len(nrow(steps)), steps$event_id)
cat("What happened in ", case, ":\n", sep = "")
for (index in seq_len(nrow(steps))) {
  step <- steps[index, ]
  failure <- step$error[[1L]]
  failed <- length(failure) > 0L && !all(is.na(failure))
  asked <- grepl("request|call", step$event_type)
  cat(sprintf(
    "%2d. %s %s: %s\n",
    index,
    if (asked) {
      "The model calls"
    } else if (failed) {
      "Rill refuses"
    } else {
      "Reply to"
    },
    step$name,
    one_line(if (failed) failure else step$value[[1L]])
  ))
}

findings <- scans::scan_trajectories(bundle)
cat("\nWhat scans found:\n")
if (!nrow(findings)) {
  cat("Nothing. That doesn't show the run went well.\n")
}
for (index in seq_len(nrow(findings))) {
  finding <- findings[index, ]
  at <- step_of[intersect(finding$event_ids[[1L]], names(step_of))]
  cat(
    "- ",
    finding$label,
    if (length(at)) paste0(" (steps ", toString(at), ")"),
    ": ",
    finding$explanation,
    "\n",
    sep = ""
  )
}
