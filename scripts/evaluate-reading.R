# Run Rill's reading checks. From the repository root:
#
#   Rscript scripts/evaluate-reading.R [output-directory] [earlier-results.json]
#
# With the results of an earlier run, it also writes what changed since. Every
# story, question, and model reply is made up, and nothing leaves this computer.
# The exit status is 1 when a case doesn't do what it should, or does worse than
# before. See docs/reading-evaluation.md.
pkgload::load_all(".", quiet = TRUE)
arguments <- commandArgs(trailingOnly = TRUE)
output_dir <- if (length(arguments)) {
  arguments[[1L]]
} else {
  tempfile("rill-reading-checks-")
}

git <- function(...) {
  tryCatch(
    suppressWarnings(system2("git", c(...), stdout = TRUE, stderr = FALSE)),
    error = \(error) character()
  )
}
ref <- c(git("rev-parse", "--short", "HEAD"), "unknown")[[1L]]
if (length(git("status", "--porcelain", "--untracked-files=no"))) {
  ref <- paste(ref, "with local changes")
}

# Read these first, because they may be in the directory this run writes to.
earlier <- if (length(arguments) > 1L) {
  jsonlite::fromJSON(arguments[[2L]], simplifyVector = FALSE)
}

suite <- reading_eval_suite()
outcomes <- run_reading_eval(suite)
record <- reading_eval_record(outcomes, suite, ref = ref)
write_reading_eval(record, output_dir)
reading_eval_task(outcomes)$log(dir = file.path(output_dir, "logs"))

cat(normalizePath(file.path(output_dir, "report.md")), "\n")
look_into <- reading_eval_surprises(record)
if (!is.null(earlier)) {
  comparison <- compare_reading_eval(earlier, record)
  comparison_path <- file.path(output_dir, "comparison.md")
  writeLines(
    reading_eval_comparison_report(comparison),
    comparison_path,
    useBytes = TRUE
  )
  cat(normalizePath(comparison_path), "\n")
  worse <- Filter(\(case) identical(case$change, "worse"), comparison$cases)
  look_into <- union(look_into, vapply(worse, `[[`, "", "case_id"))
}
if (length(look_into)) {
  cat("Look into:", toString(look_into), "\n")
  quit(status = 1L)
}
