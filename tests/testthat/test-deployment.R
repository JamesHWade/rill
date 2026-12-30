testthat::test_that("the web role forwards only the verified OIDC subject", {
  directory <- withr::local_tempdir()
  bin <- file.path(directory, "bin")
  dir.create(bin)
  proxy_arguments <- file.path(directory, "proxy-arguments")
  curl_arguments <- file.path(directory, "curl-arguments")
  writeLines(
    c(
      "#!/bin/sh",
      "trap 'exit 0' TERM INT",
      "while :; do /bin/sleep 1; done"
    ),
    file.path(bin, "Rscript")
  )
  writeLines(
    c(
      "#!/bin/sh",
      "printf '%s\\n' \"$@\" > \"$RILL_TEST_CURL_ARGUMENTS\"",
      "exit 0"
    ),
    file.path(bin, "curl")
  )
  writeLines(
    c(
      "#!/bin/sh",
      "printf '%s\\n' \"$@\" > \"$RILL_TEST_PROXY_ARGUMENTS\"",
      "exit 1"
    ),
    file.path(bin, "oauth2-proxy")
  )
  Sys.chmod(list.files(bin, full.names = TRUE), mode = "0755")
  entrypoint <- testthat::test_path("..", "..", "docker", "entrypoint.sh")
  testthat::skip_if_not(
    file.exists(entrypoint),
    "Docker entrypoint is not included in the built R package"
  )
  bash <- if (file.exists("/opt/homebrew/bin/bash")) {
    "/opt/homebrew/bin/bash"
  } else {
    Sys.which("bash")
  }
  environment <- c(
    paste0("PATH=", bin, ":/usr/bin:/bin"),
    "OAUTH2_PROXY_CLIENT_ID=test-client",
    "OAUTH2_PROXY_CLIENT_SECRET=test-secret",
    "OAUTH2_PROXY_COOKIE_SECRET=test-cookie-secret",
    "OAUTH2_PROXY_OIDC_ISSUER_URL=https://reader.us.auth0.com/",
    "OAUTH2_PROXY_REDIRECT_URL=https://reader.example/oauth2/callback",
    "RILL_ACTOR_ID=private-reader",
    "RILL_ALLOWED_OIDC_SUBJECTS=google-reader,github-reader",
    "RILL_CAPTURE_TOKEN=test-capture-token",
    paste0("RILL_TEST_CURL_ARGUMENTS=", curl_arguments),
    paste0("RILL_TEST_PROXY_ARGUMENTS=", proxy_arguments)
  )

  output <- suppressWarnings(system2(
    bash,
    c(shQuote(entrypoint), "web"),
    env = environment,
    stdout = TRUE,
    stderr = TRUE
  ))
  testthat::expect_identical(
    file.exists(proxy_arguments),
    TRUE,
    info = paste(output, collapse = "\n")
  )
  arguments <- readLines(proxy_arguments, warn = FALSE)

  required <- c(
    "--http-address=0.0.0.0:10000",
    "--upstream=http://127.0.0.1:3838",
    "--proxy-websockets=true",
    "--code-challenge-method=S256",
    "--insecure-oidc-skip-nonce=false",
    "--user-id-claim=sub",
    "--skip-auth-strip-headers=true",
    "--pass-user-headers=true",
    "--session-store-type=cookie",
    "--session-cookie-minimal=true",
    "--pass-access-token=false",
    "--pass-authorization-header=false",
    "--whitelist-domain=reader.us.auth0.com"
  )
  testthat::expect_setequal(intersect(arguments, required), required)
  testthat::expect_length(
    grep("^--backend-logout-url=", arguments, value = TRUE),
    0L
  )
  testthat::expect_in(
    "http://127.0.0.1:3838/_rill/health",
    readLines(curl_arguments, warn = FALSE)
  )
})

testthat::test_that("the web role rejects proxy configuration overrides", {
  entrypoint <- testthat::test_path("..", "..", "docker", "entrypoint.sh")
  testthat::skip_if_not(
    file.exists(entrypoint),
    "Docker entrypoint is not included in the built R package"
  )
  bash <- if (file.exists("/opt/homebrew/bin/bash")) {
    "/opt/homebrew/bin/bash"
  } else {
    Sys.which("bash")
  }

  output <- suppressWarnings(system2(
    bash,
    c(shQuote(entrypoint), "web", "--pass-access-token=true"),
    stdout = TRUE,
    stderr = TRUE
  ))

  testthat::expect_identical(attr(output, "status"), 64L)
  testthat::expect_match(
    output,
    "The web command does not accept arguments.",
    fixed = TRUE
  )
})

testthat::test_that("hourly Feed polling is explicit and kill-switched", {
  workflow <- testthat::test_path(
    "..",
    "..",
    ".github",
    "workflows",
    "poll-feeds.yaml"
  )
  testthat::skip_if_not(
    file.exists(workflow),
    "GitHub workflow is not included in the built R package"
  )
  contents <- paste(readLines(workflow, warn = FALSE), collapse = "\n")

  testthat::expect_match(contents, 'cron: "17 * * * *"', fixed = TRUE)
  testthat::expect_match(
    contents,
    "vars.RILL_POLLING_ENABLED == 'true'",
    fixed = TRUE
  )
  testthat::expect_match(
    contents,
    "DATABASE_URL: ${{ secrets.RILL_DATABASE_URL }}",
    fixed = TRUE
  )
  workflow_config <- yaml::read_yaml(workflow)
  testthat::expect_identical(
    workflow_config$jobs$poll$env$DEFUDDLE_BACKEND,
    "local"
  )
  testthat::expect_no_match(contents, "OPENAI_API_KEY", fixed = TRUE)
  testthat::expect_no_match(contents, "AUTH0_CLIENT_SECRET", fixed = TRUE)
})

testthat::test_that("the Connect Cloud manifest uses its supported R runtime", {
  manifest_path <- testthat::test_path("..", "..", "manifest.json")
  testthat::skip_if_not(
    file.exists(manifest_path),
    "Connect manifest is not included in the built R package"
  )
  manifest <- jsonlite::read_json(manifest_path)
  description <- read.dcf(file.path(dirname(manifest_path), "DESCRIPTION"))
  remotes <- trimws(strsplit(description[[1L, "Remotes"]], "[,\n]")[[1L]])
  testthat::expect_identical(
    remotes[grepl("^JamesHWade/deputy@", remotes)],
    paste0("JamesHWade/deputy@", manifest$packages$deputy$description$RemoteSha)
  )

  # Deputy and Graft come from GitHub, at the commits DESCRIPTION pins. Deputy
  # needs newer versions of coro and httr2 than CRAN has.
  sources <- vapply(manifest$packages, \(package) package$Source, "")
  testthat::expect_setequal(
    names(sources)[sources != "CRAN"],
    c("coro", "deputy", "graft", "httr2")
  )
  for (package in c("coro", "httr2")) {
    needed <- manifest$packages$deputy$description$Imports
    testthat::expect_gte(
      package_version(manifest$packages[[package]]$description$Version),
      package_version(sub(
        paste0("(?s)^.*\\b", package, " \\(>=\\s*([0-9.]+)\\).*$"),
        "\\1",
        needed,
        perl = TRUE
      ))
    )
  }
  for (package in c("adaR", "ellmer", "shinychat")) {
    minimum <- sub(
      paste0("(?s)^.*\\b", package, " \\(>= ([0-9.]+)\\).*$"),
      "\\1",
      description[[1L, "Imports"]],
      perl = TRUE
    )
    testthat::expect_gte(
      package_version(manifest$packages[[package]]$description$Version),
      package_version(minimum)
    )
  }

  # CRAN built shinychat 0.5.1 with S7 1.0. It doesn't load with S7 0.2.
  testthat::expect_gte(
    package_version(manifest$packages$S7$description$Version),
    package_version("1.0.0")
  )

  testthat::expect_identical(
    remotes[grepl("^JamesHWade/graft@", remotes)],
    paste0("JamesHWade/graft@", manifest$packages$graft$description$RemoteSha)
  )
  testthat::expect_contains(
    names(manifest$files),
    c(
      "R/reader-memory.R",
      "R/reader-memory-ui.R",
      "inst/sql/016_reader_memory.sql",
      "inst/sql/020_agent_run_kinds.sql",
      "inst/sql/021_answer_evidence.sql"
    )
  )
  testthat::expect_identical(manifest$platform, "4.6.0")
  testthat::expect_contains(
    names(manifest$packages),
    c("deputy", "graft", "shinyOAuth")
  )
  testthat::expect_contains(names(manifest$files), "app.R")
  testthat::expect_contains(names(manifest$files), "R/identity.R")
  testthat::expect_contains(names(manifest$files), "R/access-requests.R")
  runtime_files <- list.files(
    file.path(dirname(manifest_path), "R"),
    pattern = "[.]R$"
  )
  testthat::expect_contains(
    names(manifest$files),
    file.path("R", runtime_files)
  )
  web <- "inst/app/www"
  testthat::expect_contains(
    names(manifest$files),
    file.path(web, list.files(file.path(dirname(manifest_path), web)))
  )
  source_files <- names(manifest$files)
  source_paths <- file.path(dirname(manifest_path), source_files)
  source_files <- source_files[file.exists(source_paths)]
  source_paths <- source_paths[file.exists(source_paths)]
  manifest_checksums <- vapply(
    manifest$files[source_files],
    `[[`,
    character(1L),
    "checksum"
  )
  source_checksums <- unname(tools::md5sum(source_paths))
  testthat::expect_identical(source_checksums, unname(manifest_checksums))
  testthat::expect_no_match(
    names(manifest$files),
    "^prototypes/",
    perl = TRUE
  )
})

testthat::test_that("stacked PRs keep per-layer checks and share the full CI policy", {
  directory <- testthat::test_path("..", "..", ".github", "workflows")
  testthat::skip_if_not(
    dir.exists(directory),
    "GitHub workflows are not included in the built R package"
  )
  read_workflow <- function(name) {
    yaml::read_yaml(file.path(directory, paste0(name, ".yaml")))
  }
  r <- read_workflow("R-CMD-check")
  container <- read_workflow("container")
  air <- read_workflow("air-format")

  testthat::expect_in("PostgreSQL-tests", names(r$jobs))
  testthat::expect_in("air-format", names(air$jobs))
  testthat::expect_null(r$jobs[["PostgreSQL-tests"]][["if"]])
  testthat::expect_null(air$jobs[["air-format"]][["if"]])
  full <- r$jobs[["R-CMD-check"]][["if"]]
  testthat::expect_identical(container$jobs$container[["if"]], full)
  testthat::expect_match(
    full,
    "github.event_name != 'pull_request'",
    fixed = TRUE
  )
  testthat::expect_match(full, "stack.base.ref", fixed = TRUE)
  testthat::expect_match(full, "stack.position", fixed = TRUE)
  testthat::expect_match(full, "stack.size", fixed = TRUE)

  testthat::expect_identical(container$concurrency, r$concurrency)
  testthat::expect_identical(air$concurrency, r$concurrency)
  testthat::expect_match(
    r$concurrency$group,
    "github.event.pull_request.number || github.run_id",
    fixed = TRUE
  )
  testthat::expect_identical(
    r$concurrency[["cancel-in-progress"]],
    "${{ github.event_name == 'pull_request' }}"
  )
})
