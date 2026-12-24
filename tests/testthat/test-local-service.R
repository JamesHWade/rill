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
