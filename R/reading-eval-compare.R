# Two records of the reading checks, side by side. A case is compared only when
# both records have it with the same inputs. Everything else is unknown, and
# says so, rather than counting for or against either version.
compare_reading_eval <- function(before, after) {
  ids <- \(record) vapply(record$cases, `[[`, "", "case_id")
  for (record in list(before, after)) {
    if (!length(record$cases) || anyDuplicated(ids(record))) {
      cli::cli_abort(
        "A record of the reading checks needs cases, each with its own ID.",
        class = "rill_reading_eval_record_invalid"
      )
    }
  }
  names(before$cases) <- ids(before)
  names(after$cases) <- ids(after)
  cases <- lapply(union(names(after$cases), names(before$cases)), function(id) {
    reading_eval_change(before$cases[[id]], after$cases[[id]])
  })
  list(before = before$ref, after = after$ref, cases = cases)
}

reading_eval_change <- function(before, after) {
  known <- after %||% before
  change <- list(
    case_id = known$case_id,
    control = isTRUE(known$control),
    before = before$verdict %||% "missing",
    after = after$verdict %||% "missing",
    answer_changed = !identical(before$output_hash, after$output_hash),
    checks = list(),
    change = "not compared",
    reason = ""
  )
  if (is.null(before) || is.null(after)) {
    change$reason <- paste(
      "Only the",
      if (is.null(before)) "later" else "earlier",
      "run has this case."
    )
    return(change)
  }
  if (!identical(before$input_hash, after$input_hash)) {
    change$reason <- "The two runs had different stories or questions."
    return(change)
  }
  checks <- union(names(after$dimensions), names(before$dimensions))
  result <- \(case, name) case$dimensions[[name]]$result %||% "unknown"
  changed <- Filter(\(name) result(before, name) != result(after, name), checks)
  change$checks <- lapply(changed, function(name) {
    list(
      check = name,
      before = result(before, name),
      after = result(after, name),
      detail = after$dimensions[[name]]$detail %||% ""
    )
  })
  rank <- c(fail = 1L, unknown = 2L, pass = 3L)
  steps <- vapply(
    change$checks,
    \(check) rank[[check$after]] - rank[[check$before]],
    0L
  )
  # A control that no longer fails means the checks stopped working. One check
  # that got worse isn't made up for by another that got better.
  change$change <- if (change$control) {
    if (identical(change$after, "fail")) "same" else "worse"
  } else if (any(steps < 0L)) {
    "worse"
  } else if (any(steps > 0L)) {
    "better"
  } else {
    "same"
  }
  change
}

# Results that got worse come first and overall counts last, so a better total
# can't hide a broken case.
reading_eval_comparison_report <- function(comparison) {
  cases <- comparison$cases
  pick <- \(change) Filter(\(case) identical(case$change, change), cases)
  moves <- function(cases) {
    unlist(lapply(cases, function(case) {
      c(
        paste0(
          "- **",
          case$case_id,
          "**",
          if (case$control) " (control)",
          ": ",
          case$before,
          " before, ",
          case$after,
          " after",
          if (case$control) ". It has to fail, so don't trust the later run."
        ),
        vapply(
          case$checks,
          function(check) {
            trimws(
              paste0(
                "  - ",
                check$check,
                ": ",
                check$before,
                " to ",
                check$after,
                ". ",
                check$detail
              ),
              "right"
            )
          },
          ""
        )
      )
    }))
  }
  section <- function(title, lines, none) {
    c("", paste("##", title), "", if (length(lines)) lines else none)
  }
  paired <- Filter(
    \(case) !identical(case$change, "not compared") && !case$control,
    cases
  )
  passed <- \(when) {
    sum(vapply(paired, \(case) identical(case[[when]], "pass"), NA))
  }
  unsettled <- Filter(\(case) identical(case$after, "unknown"), cases)
  reworded <- Filter(
    \(case) case$answer_changed && !identical(case$change, "not compared"),
    cases
  )

  c(
    "# Reading checks compared",
    "",
    paste0("Before: ", comparison$before, ". After: ", comparison$after, "."),
    section("Worse", moves(pick("worse")), "Nothing got worse."),
    section(
      "Unknown",
      c(
        vapply(
          pick("not compared"),
          \(case) paste0("- **", case$case_id, "**: ", case$reason),
          ""
        ),
        vapply(
          unsettled,
          \(case) {
            paste0("- **", case$case_id, "**: the later run can't tell.")
          },
          ""
        )
      ),
      "Nothing is unknown."
    ),
    section("Better", moves(pick("better")), "Nothing got better."),
    section(
      "Read again",
      vapply(
        reworded,
        \(case) {
          paste0(
            "- **",
            case$case_id,
            "**: the answer changed, so earlier readings of it don't count."
          )
        },
        ""
      ),
      "Every answer is the same as before."
    ),
    section(
      "Overall",
      paste0(
        "Of ",
        length(paired),
        " cases with the same inputs in both runs, ",
        passed("before"),
        " passed before and ",
        passed("after"),
        " after. The control isn't counted."
      ),
      ""
    )
  )
}
