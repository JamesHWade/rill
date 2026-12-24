# What happened in a run, and what scans noticed about it. Both are for a person
# at a terminal who is finding out why a run went wrong. Rill's app never calls
# these, so scans stays a suggested package.

# One row for each thing the model called and each reply it got.
run_steps <- function(bundle) {
  events <- scans::trajectory_events(bundle)
  events <- events[!is.na(events$name) | !is.na(events$call_id), ]
  text <- vapply(
    seq_len(nrow(events)),
    function(index) {
      failure <- events$error[[index]]
      failed <- length(failure) > 0L && !all(is.na(failure))
      paste0(
        if (grepl("request|call", events$event_type[[index]])) {
          "The model calls "
        } else if (failed) {
          "Rill refuses "
        } else {
          "Reply to "
        },
        events$name[[index]],
        ": ",
        run_step_line(if (failed) failure else events$value[[index]])
      )
    },
    ""
  )
  data.frame(event_id = events$event_id, text = text)
}

run_step_line <- function(value, width = 90L) {
  text <- if (is.character(value)) value else canonical_json(value)
  text <- gsub("\\s+", " ", paste(text, collapse = " "))
  if (nchar(text) > width) paste0(substr(text, 1L, width), "...") else text
}

# One line for each finding, with the numbers of the steps it's about.
run_findings <- function(bundle, steps = run_steps(bundle)) {
  findings <- scans::scan_trajectories(bundle)
  unique(vapply(
    seq_len(nrow(findings)),
    function(index) {
      at <- which(steps$event_id %in% findings$event_ids[[index]])
      paste0(
        findings$label[[index]],
        if (length(at)) {
          paste0(
            if (length(at) == 1L) " (step " else " (steps ",
            toString(at),
            ")"
          )
        },
        ": ",
        findings$explanation[[index]]
      )
    },
    ""
  ))
}

run_scan_report <- function(name, bundle) {
  steps <- run_steps(bundle)
  findings <- run_findings(bundle, steps)
  c(
    paste0("What happened in ", name, ":"),
    if (nrow(steps)) {
      sprintf("%2d. %s", seq_len(nrow(steps)), steps$text)
    } else {
      "The model called nothing."
    },
    "",
    "What scans found:",
    if (length(findings)) {
      paste("-", findings)
    } else {
      "Nothing. That doesn't show the run went well."
    }
  )
}
