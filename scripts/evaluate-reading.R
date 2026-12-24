# Run Rill's reading checks. From the repository root:
#
#   Rscript scripts/evaluate-reading.R [output-directory]
#
# Every story, question, and model reply is made up, and nothing leaves this
# computer. The exit status is 1 when a case doesn't do what it should. See
# docs/reading-evaluation.md.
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

suite <- reading_eval_suite()
outcomes <- run_reading_eval(suite)
record <- reading_eval_record(outcomes, suite, ref = ref)
write_reading_eval(record, output_dir)
reading_eval_task(outcomes)$log(dir = file.path(output_dir, "logs"))

cat(normalizePath(file.path(output_dir, "report.md")), "\n")
surprises <- reading_eval_surprises(record)
if (length(surprises)) {
  cat("Look into:", toString(surprises), "\n")
  quit(status = 1L)
}
