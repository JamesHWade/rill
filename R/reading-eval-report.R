# The outcomes of the reading checks as a vitals Task, a record, and a report.

# Scores are the letters that log viewers know: C for correct, I for incorrect,
# and N when there is no answer yet. vitals can't read a missing score back.
reading_eval_task <- function(outcomes) {
  if (
    !requireNamespace("vitals", quietly = TRUE) ||
      utils::packageVersion("vitals") < "0.3.0"
  ) {
    cli::cli_abort(
      "Install {.pkg vitals} 0.3.0 or later to log the reading checks.",
      class = "rill_reading_eval_package_required"
    )
  }
  outcomes <- unname(outcomes)
  ids <- vapply(outcomes, `[[`, "", "case_id")
  dataset <- data.frame(
    id = ids,
    input = vapply(
      outcomes,
      \(outcome) {
        feedback_eval_json(outcome[c("case_id", "kind", "about", "input_hash")])
      },
      ""
    ),
    target = ifelse(
      vapply(outcomes, `[[`, NA, "control"),
      "A deliberately bad answer: it must fail.",
      "Every check passes."
    )
  )
  solver <- function(inputs) {
    found <- outcomes[match(inputs, dataset$input)]
    list(
      result = vapply(found, `[[`, "", "output"),
      solver_chat = lapply(found, `[[`, "chat"),
      solver_metadata = vapply(
        found,
        \(outcome) {
          feedback_eval_json(
            outcome[c(
              "case_id",
              "runs",
              "input_hash",
              "sent_hash",
              "output_hash"
            )]
          )
        },
        ""
      )
    )
  }
  scorer <- function(samples) {
    found <- outcomes[match(as.character(samples$id), ids)]
    list(
      score = vapply(found, \(outcome) reading_eval_score(outcome$verdict), ""),
      scorer_metadata = vapply(
        found,
        \(outcome) {
          feedback_eval_json(list(
            verdict = outcome$verdict,
            control = outcome$control,
            checks = outcome$dimensions,
            needs_a_person = outcome$claims
          ))
        },
        ""
      ),
      explanation = vapply(found, reading_eval_explanation, "")
    )
  }
  task <- vitals::Task$new(
    dataset = dataset,
    solver = solver,
    scorer = scorer,
    metrics = list(
      passed = \(score) sum(score == "C"),
      failed = \(score) sum(score == "I"),
      unknown = \(score) sum(score == "N")
    ),
    epochs = 1L,
    name = "rill-reading-checks",
    dir = tempfile("rill-reading-checks-")
  )
  task$solve()
  task$score()
  task$measure()
  task
}

reading_eval_score <- function(verdict) {
  switch(verdict, pass = "C", fail = "I", unknown = "N")
}

reading_eval_explanation <- function(outcome) {
  details <- vapply(outcome$dimensions, `[[`, "", "detail")
  details <- details[nzchar(details)]
  if (!length(details)) {
    return("Every check passed.")
  }
  paste0(names(details), ": ", details, collapse = " ")
}

# What to keep of a run, for comparing it with a later one.
reading_eval_record <- function(outcomes, suite, ref = NA_character_) {
  list(
    suite = suite$version,
    description = suite$description,
    ref = ref,
    policy_version = question_policy_version(),
    cases = lapply(
      unname(outcomes),
      \(outcome) {
        kept <- outcome[c(
          "case_id",
          "kind",
          "about",
          "control",
          "input_hash",
          "sent_hash",
          "output_hash",
          "verdict",
          "runs",
          "dimensions",
          "claims"
        )]
        kept$runs <- as.list(kept$runs)
        kept
      }
    )
  )
}

# A case is fine when it does what it was written to do, and a control is
# written to fail.
reading_eval_surprises <- function(record) {
  surprising <- vapply(
    record$cases,
    \(case) identical(case$verdict, "fail") != isTRUE(case$control),
    NA
  )
  vapply(record$cases[surprising], `[[`, "", "case_id")
}

reading_eval_report <- function(record) {
  cases <- record$cases
  controls <- vapply(cases, \(case) isTRUE(case$control), NA)
  verdicts <- vapply(cases, `[[`, "", "verdict")
  count <- \(verdict) sum(verdicts[!controls] == verdict)
  cell <- \(text) gsub("|", "\\|", gsub("\\s+", " ", text), fixed = TRUE)
  row <- \(...) paste0("| ", paste(..., sep = " | "), " |")
  case_rows <- vapply(
    cases,
    function(case) {
      row(
        case$case_id,
        paste0(case$verdict, if (isTRUE(case$control)) " (control)"),
        cell(case$about),
        cell(reading_eval_explanation(case))
      )
    },
    ""
  )
  checks <- reading_eval_dimensions()
  check_rows <- vapply(
    names(checks),
    function(name) {
      results <- vapply(
        cases[!controls],
        \(case) case$dimensions[[name]]$result,
        ""
      )
      row(
        name,
        cell(checks[[name]]),
        sum(results == "pass"),
        sum(results == "fail"),
        sum(results == "unknown")
      )
    },
    ""
  )
  claim_rows <- unlist(lapply(cases, function(case) {
    vapply(
      case$claims,
      function(claim) {
        row(
          case$case_id,
          cell(claim$text),
          cell(paste0("\"", unlist(claim$passages), "\"", collapse = "; "))
        )
      },
      ""
    )
  }))
  surprises <- reading_eval_surprises(record)

  c(
    "# Reading checks",
    "",
    record$description,
    "",
    paste0(
      count("pass"),
      " passed, ",
      count("fail"),
      " failed, ",
      count("unknown"),
      " unknown. ",
      if (any(verdicts[controls] != "fail")) {
        "**The deliberately bad answer got through, so don't trust this run.**"
      } else {
        "The deliberately bad answer failed, as it should."
      }
    ),
    if (length(surprises)) c("", paste("Look into:", toString(surprises))),
    "",
    "## Cases",
    "",
    "| Case | Result | What it covers | Details |",
    "| --- | --- | --- | --- |",
    case_rows,
    "",
    "## Checks",
    "",
    "The control isn't counted.",
    "",
    "| Check | What it asks | Pass | Fail | Unknown |",
    "| --- | --- | ---: | ---: | ---: |",
    check_rows,
    "",
    "## For a person to read",
    "",
    paste(
      "Rill can show that a passage is in the story. It can't show that the",
      "passage supports the words beside it, so nobody has checked these yet."
    ),
    "",
    "| Case | What Rill said | Passage |",
    "| --- | --- | --- |",
    claim_rows,
    "",
    paste(
      "None of this measures helpfulness. For that, see your own ratings in",
      "`docs/reader-feedback-vitals.md`."
    )
  )
}

write_reading_eval <- function(record, directory) {
  dir.create(directory, recursive = TRUE, showWarnings = FALSE)
  writeLines(
    jsonlite::toJSON(record, auto_unbox = TRUE, pretty = TRUE, null = "null"),
    file.path(directory, "results.json"),
    useBytes = TRUE
  )
  writeLines(
    reading_eval_report(record),
    file.path(directory, "report.md"),
    useBytes = TRUE
  )
  invisible(directory)
}
