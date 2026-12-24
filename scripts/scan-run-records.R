# Look into real questions and Orientations with scans. From the repository
# root:
#
#   Rscript scripts/scan-run-records.R <records-directory> [record]
#
# Without a record, this lists them all. With one, it shows each step. It calls
# no model and sends nothing anywhere, but it prints text from your stories. See
# docs/deployment/local.md.
arguments <- commandArgs(trailingOnly = TRUE)
if (!length(arguments)) {
  stop("Give the directory with the records, such as ~/.rill/run-records.")
}
if (!requireNamespace("scans", quietly = TRUE)) {
  stop("Install scans first: pak::pak(\"JamesHWade/scans\")")
}
pkgload::load_all(".", quiet = TRUE)

if (length(arguments) == 1L) {
  overview <- run_records_overview(arguments[[1L]])
  writeLines(if (length(overview)) overview else "There are no records.")
} else {
  path <- file.path(arguments[[1L]], paste0(arguments[[2L]], ".rds"))
  if (!file.exists(path)) {
    stop("There is no record ", path, ".")
  }
  record <- read_run_record(path)
  writeLines(run_scan_report(
    arguments[[2L]],
    scans::as_trajectory(record$turns)
  ))
}
