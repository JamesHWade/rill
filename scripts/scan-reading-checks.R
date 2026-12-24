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
# Reading a log came to vitals in 0.4.1.
if (
  !requireNamespace(
    "vitals",
    versionCheck = list(op = ">=", version = "0.4.1"),
    quietly = TRUE
  )
) {
  stop("Update vitals first: pak::pak(\"vitals\")")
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
writeLines(run_scan_report(case, bundle))
