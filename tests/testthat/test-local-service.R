testthat::test_that("the Mac service writes private settings once", {
  testthat::skip_if_not(nzchar(Sys.which("plutil")), "Needs macOS")
  service <- local_service(list(
    tailscale = local_service_tailscale("reader@example.com")
  ))
  settings <- file.path(service$home, "rill.env")

  testthat::expect_identical(service$run("configure")$status, 0L)
  testthat::expect_contains(
    readLines(settings),
    c("RILL_IDENTITY_MODE=tailscale", "RILL_TAILSCALE_LOGIN=reader@example.com")
  )
  testthat::expect_identical(format(file.mode(settings)), "600")

  writeLines("RILL_ACTOR_ID=mine", settings)
  testthat::expect_identical(service$run("configure")$status, 0L)
  testthat::expect_identical(readLines(settings), "RILL_ACTOR_ID=mine")

  # The guide deletes the library after an R upgrade.
  unlink(file.path(service$home, "library"), recursive = TRUE)
  testthat::expect_identical(service$run("configure")$status, 0L)
  testthat::expect_in("library", list.files(service$home))
})

testthat::test_that("only the installed reader defaults to the Studio usage folder", {
  testthat::skip_on_os("windows")
  programs <- list(Rscript = 'echo "${RILL_USAGE_DIR-unset}"')
  service <- local_service(programs, home_name = ".rill")
  separate <- local_service(programs)
  dir.create(service$home)
  dir.create(separate$home)
  home <- dirname(service$home)
  withr::local_envvar(HOME = home, RILL_USAGE_DIR = NA)
  testthat::expect_identical(
    service$run("web")$output,
    file.path(home, "Library", "Application Support", "Personal OS", "usage")
  )
  testthat::expect_identical(separate$run("web")$output, "unset")
  withr::local_envvar(RILL_USAGE_DIR = separate$home)
  testthat::expect_identical(service$run("web")$output, separate$home)
  withr::local_envvar(RILL_USAGE_DIR = "")
  testthat::expect_identical(service$run("web")$output, "")
})

testthat::test_that("the Mac service finds versioned Homebrew Node for Defuddle", {
  testthat::skip_on_os("windows")
  brew <- withr::local_tempdir()
  withr::local_envvar(HOMEBREW_PREFIX = brew)
  bins <- file.path(brew, "opt", c("node@20", "node@24", "node@26"), "bin")
  for (bin in bins) {
    dir.create(bin, recursive = TRUE)
  }
  nodes <- file.path(bins[1:2], "node")
  file.create(nodes)
  Sys.chmod(nodes, "0755")
  service <- local_service(list(Rscript = 'echo "$PATH"'))
  dir.create(service$home)

  result <- service$run("web")
  testthat::expect_identical(result$status, 0L)
  paths <- strsplit(result$output, ":", fixed = TRUE)[[1L]]
  testthat::expect_identical(intersect(paths, bins), bins[[2L]])
  testthat::expect_identical(
    paths[[1L]],
    file.path(dirname(service$home), "bin")
  )
})

testthat::test_that("restarting the Mac service shares a changed port", {
  testthat::skip_if_not(nzchar(Sys.which("plutil")), "Needs macOS")
  service <- local_service(list(
    Rscript = "sed -n 's/^RILL_SHINY_PORT=//p' \"$RILL_HOME/rill.env\"",
    curl = "echo ok",
    launchctl = "[ \"$1\" != print ]",
    tailscale = c(
      "[ \"$1\" = serve ] && echo \"$@\" >> \"$RILL_HOME/serve.log\" && exit",
      local_service_tailscale("reader@example.com")
    )
  ))
  restart <- function(port) {
    writeLines(
      paste0("RILL_SHINY_PORT=", port),
      file.path(service$home, "rill.env")
    )
    service$run("restart")$status
  }
  dir.create(service$home)

  testthat::expect_identical(restart(8001), 0L)
  testthat::expect_identical(restart(8002), 0L)
  testthat::expect_identical(
    utils::tail(readLines(file.path(service$home, "serve.log")), 2L),
    c(
      "serve --https=8001 off",
      "serve --bg --https=8002 http://127.0.0.1:8002"
    )
  )
})

testthat::test_that("the Mac service signs in with its own copy of Rill", {
  testthat::skip_if_not(nzchar(Sys.which("plutil")), "Needs macOS")
  service <- local_service(list(
    Rscript = "echo \"$R_LIBS $RILL_SERVICE $*\""
  ))
  dir.create(service$home)
  library <- file.path(service$home, "library")

  signed_in <- service$run("chatgpt")
  testthat::expect_identical(signed_in$status, 0L)
  testthat::expect_match(
    signed_in$output,
    paste(library, file.path(library, "rill", "local", "rill")),
    fixed = TRUE
  )
  testthat::expect_match(
    signed_in$output,
    "rill::chatgpt_login() -e print(rill::chatgpt_models()",
    fixed = TRUE
  )
  testthat::expect_match(
    service$run("chatgpt forget")$output,
    "rill::chatgpt_logout(forget = TRUE)",
    fixed = TRUE
  )
  testthat::expect_identical(service$run("chatgpt typo")$status, 1L)
})

testthat::test_that("the Mac citation report reads only the local records", {
  testthat::skip_on_os("windows")
  service <- local_service(list(Rscript = 'echo "$RILL_RUN_RECORDS_DIR $*"'))
  dir.create(service$home)
  result <- service$run("citations")
  testthat::expect_identical(result$status, 0L)
  testthat::expect_match(
    result$output,
    file.path(service$home, "run-records"),
    fixed = TRUE
  )
  testthat::expect_match(
    result$output,
    'run_citation_report(Sys.getenv("RILL_RUN_RECORDS_DIR"))',
    fixed = TRUE
  )
})

testthat::test_that("uninstalling the Mac service deletes only run records", {
  testthat::skip_if_not(nzchar(Sys.which("plutil")), "Needs macOS")
  service <- local_service(list(
    Rscript = "echo \"$RILL_RUN_RECORDS_DIR\" > \"$RILL_HOME/records-dir\"",
    launchctl = "[ \"$1\" != print ]",
    tailscale = "exit 0"
  ))
  records <- file.path(service$home, "run-records")
  dir.create(records, recursive = TRUE)
  file.create(file.path(records, "a.rds"), file.path(service$home, "rill.env"))

  testthat::expect_identical(service$run("uninstall")$status, 0L)
  testthat::expect_setequal(
    list.files(service$home),
    c("records-dir", "rill.env")
  )
  testthat::expect_identical(
    readLines(file.path(service$home, "records-dir")),
    records
  )
})

testthat::test_that("the Mac service needs a Tailscale account to admit", {
  testthat::skip_if_not(nzchar(Sys.which("plutil")), "Needs macOS")
  service <- local_service(list(
    tailscale = local_service_tailscale("tagged-devices")
  ))

  result <- service$run("configure")

  testthat::expect_identical(result$status, 1L)
  testthat::expect_match(
    result$output,
    "Connect Tailscale with your own account",
    fixed = TRUE,
    all = FALSE
  )
  testthat::expect_identical(
    file.exists(file.path(service$home, "rill.env")),
    FALSE
  )
})

testthat::test_that("the Mac service keeps the newest 14 backups", {
  testthat::skip_on_os("windows")
  dump <- c(
    "[ \"$1\" = --version ] && echo 'pg_dump (PostgreSQL) 99.1' && exit",
    "[ -n \"$RILL_TEST_FAIL\" ] && exit 1",
    "for argument; do case \"$argument\" in",
    "  --file=*) echo dump > \"${argument#--file=}\" ;;",
    "esac; done"
  )
  service <- local_service(list(
    Rscript = "printf postgresql://127.0.0.1/rill",
    pg_dump = dump
  ))
  backups <- file.path(service$home, "backups")
  dir.create(backups, recursive = TRUE)
  old <- sprintf("rill-202601%02d-033000.dump", 1:16)
  file.create(file.path(backups, c(old, "mine.dump")))

  testthat::expect_identical(service$run("backup")$status, 0L)
  kept <- list.files(backups, pattern = "^rill-")
  testthat::expect_length(kept, 14L)
  testthat::expect_identical(kept[1:13], old[4:16])
  testthat::expect_in("mine.dump", list.files(backups))

  withr::local_envvar(RILL_TEST_FAIL = "yes")
  testthat::expect_identical(service$run("backup")$status, 1L)
  testthat::expect_identical(list.files(backups, pattern = "^rill-"), kept)
})
