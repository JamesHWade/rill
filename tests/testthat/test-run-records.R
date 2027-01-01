testthat::test_that("run records are off unless a Reader asks for them at home", {
  withr::local_envvar(RILL_RUN_RECORDS_DAYS = NA, RILL_RUN_RECORDS_DIR = NA)
  testthat::expect_identical(run_records_config("local")$days, 0L)
  testthat::expect_identical(run_records_config("auth0")$days, 0L)

  withr::local_envvar(
    RILL_RUN_RECORDS_DAYS = "14",
    RILL_RUN_RECORDS_DIR = "/records"
  )
  testthat::expect_identical(
    run_records_config("tailscale"),
    list(days = 14L, directory = "/records")
  )
  for (mode in c("auth0", "oidc_proxy")) {
    testthat::expect_error(
      run_records_config(mode),
      class = "rill_run_records_config_invalid"
    )
  }
  withr::local_envvar(RILL_RUN_RECORDS_DAYS = "some")
  testthat::expect_error(
    run_records_config("local"),
    class = "rill_config_invalid"
  )
})

testthat::test_that("a question leaves a record only when records are on", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  store <- rill_store(config)
  allow_test_questions(store, config)
  fakes <- local_fake_reader_agents()
  directory <- file.path(withr::local_tempdir(), "records")
  ask <- function(request_key, days) {
    config$run_records <- list(days = days, directory = directory)
    asked <- ask_rill(
      store,
      config,
      reader_id = config$actor_id,
      session_id = "session",
      document = store$memory$documents[[1L]],
      question = "What is the main point?",
      request_key = request_key
    )
    wait_until(\() length(fakes$latest()$asked) > 0L)
    fakes$latest()$say("This.")
    fakes$latest()$end()
    wait_until(asked$live$ended)
    asked$live$run
  }

  ask("off", 0L)
  testthat::expect_length(run_record_files(directory), 0L)

  run <- ask("on", 1L)
  path <- run_record_files(directory)
  testthat::expect_length(path, 1L)
  record <- read_run_record(path)
  testthat::expect_identical(record$run_id, run$run_id)
  testthat::expect_identical(record$status, "completed")
  testthat::expect_match(
    run_citation_report(directory),
    "Recorded | no quotations requested | 0/1 statements passed, 1 uncited",
    fixed = TRUE
  )
  testthat::expect_identical(
    vapply(record$turns, \(turn) turn@text, ""),
    c("Instructions.", "What is the main point?")
  )
  testthat::skip_on_os("windows")
  testthat::expect_identical(
    format(file.mode(c(directory, path))),
    c("700", "600")
  )
})

testthat::test_that("the record counts what passed, what is uncited and what is flagged", {
  withr::local_envvar(DATABASE_URL = "")
  config <- ask_rill_test_config()
  directory <- withr::local_tempdir()
  config$run_records <- list(days = 1L, directory = directory)
  store <- rill_store(config)
  allow_test_questions(store, config)
  fakes <- local_fake_reader_agents()
  asked <- ask_rill(
    store,
    config,
    config$actor_id,
    "session",
    store$memory$documents[[1L]],
    "Private question",
    "key"
  )
  wait_until(\() length(fakes$latest()$asked) > 0L)
  agent <- fakes$latest()
  agent$cite("Rill is a feed reader.", "Rill has three columns.", "Missing.")
  agent$say(paste(
    "A reader. [^1] [^2]",
    "No database. [^1]",
    "There are 97 columns. [^2]",
    'It says "six columns in all". [^2]',
    "Unknown marker. [^3]\n\nPrivate statement.\n\n",
    "My reading is different.\n\n",
    "The story does not say when."
  ))
  agent$end()
  wait_until(asked$live$ended)

  record <- read_run_record(run_record_files(directory))
  testthat::expect_identical(
    record$citations,
    c(
      requested = 3L,
      matched = 2L,
      accepted = 2L,
      missing = 1L,
      marker = 1L,
      quantity = 1L,
      quotation = 1L
    )
  )
  testthat::expect_match(
    asked$live$run$response_text,
    "No database. [^1]",
    fixed = TRUE
  )
  testthat::expect_null(asked$live$run$citations)
  report <- run_citation_report(directory)
  testthat::expect_match(
    report,
    "2/6 statements passed, 1 uncited, 3 flagged",
    fixed = TRUE
  )
  testthat::expect_no_match(report, "Private|Rill|reader|columns")

  # A statement that is uncited and also wrong counts once.
  counts <- citation_counts(
    "There are 97 columns.\n\nNobody minds.",
    list(),
    c(requested = 0L, matched = 0L),
    answer_basis("Rill has three columns.")
  )
  testthat::expect_identical(counts[["missing"]], 1L)
  testthat::expect_identical(counts[["quantity"]], 1L)

  # A marker covers every sentence of its paragraph.
  counts <- citation_counts(
    "It opens in May. It opens in spring. [^1]\n\n",
    list(list(id = 1L, quote = "It opens in May.")),
    c(requested = 1L, matched = 1L),
    answer_basis("It opens in May.")
  )
  testthat::expect_identical(counts[["accepted"]], 2L)
  testthat::expect_identical(counts[["missing"]], 0L)
})

testthat::test_that("replay uses the supplied story and requires matching lookups", {
  directory <- withr::local_tempdir()
  doc <- sample_rill_data()$documents[[1L]]
  request <- ellmer::ContentToolRequest(
    "call",
    "cite_passages",
    list(quotes = list("Rill is a feed reader."))
  )
  turns <- function(reply) {
    list(
      ellmer::SystemTurn(rill_agent_system_prompt(doc)),
      ellmer::UserTurn("Private question"),
      ellmer::AssistantTurn(list(request)),
      ellmer::UserTurn(list(ellmer::ContentToolResult(
        reply,
        request = request
      ))),
      ellmer::AssistantTurn("Rill has 97 readers. [^1]")
    )
  }
  run <- list(
    kind = "question",
    status = "completed",
    terminal_reason = "complete",
    run_id = strrep("b", 64L)
  )
  path <- write_run_record(directory, run, turns("Quotation 1: [^1]"))
  testthat::expect_match(
    run_citation_report(directory),
    "Replayed | 1/1 quotations found | 0/1 statements passed, 0 uncited, 1 flagged (quantity 1)",
    fixed = TRUE
  )
  testthat::expect_null(readRDS(path)$citations)
  record <- readRDS(path)
  record$terminal_reason <- "request_limit"
  testthat::expect_match(citation_summary(record), "1 flagged")
  # A record from when Rill still judged negations.
  record$citations <- c(
    requested = 1L,
    matched = 1L,
    accepted = 0L,
    missing = 0L,
    marker = 0L,
    negation = 2L,
    quantity = 0L,
    quotation = 0L
  )
  testthat::expect_match(
    citation_summary(record),
    "2 flagged (negation 2)",
    fixed = TRUE
  )
  testthat::expect_null(replay_citation_counts(turns("Quotation 1: [^2]")))
})

testthat::test_that("unscored records do not look like successes or hide other runs", {
  directory <- withr::local_tempdir()
  testthat::expect_identical(
    run_citation_report(directory),
    "No question records found."
  )
  run <- list(
    kind = "question",
    status = "completed",
    terminal_reason = "max_tokens"
  )
  testthat::expect_identical(
    citation_summary(run),
    "Partial answer. Citations unchecked."
  )
  run$status <- "failed"
  run$run_id <- strrep("a", 64L)
  write_run_record(directory, run, list())
  writeLines(
    "Private text",
    file.path(directory, "20000101T000000Z-question-bbbbbbbbbbbb.rds")
  )
  report <- run_citation_report(directory)
  testthat::expect_length(report, 2L)
  testthat::expect_match(report[[1]], "Failed. No complete answer to check")
  testthat::expect_match(report[[2]], "Citation counts unavailable")
  testthat::expect_no_match(report, "Private")
})

testthat::test_that("an Orientation leaves a record, even when it fails", {
  store <- local_orientation_backend_store("memory", "reader-1")
  agent <- new.env(parent = emptyenv())
  agent$get_model <- \() "gpt-test"
  agent$get_provider <- \() stop("No provider object in this test.")
  agent$last_run <- \() NULL
  agent$get_turns <- \(...) list(ellmer::UserTurn("Look at these."))
  agent$run_async <- \(...) promises::promise_reject("It broke.")
  agent$interrupt <- \(reason) TRUE
  records <- list(days = 1L, directory = withr::local_tempdir())

  ended <- await_orientation(
    maintain_test_orientation(store, agent, run_records = records)
  )
  record <- read_run_record(run_record_files(records$directory))
  testthat::expect_identical(record$kind, "orientation")
  testthat::expect_null(record$citations)
  testthat::expect_identical(
    run_citation_report(records$directory),
    "No question records found."
  )
  testthat::expect_identical(record$status, "failed")
  testthat::expect_identical(record$run_id, ended$run$run_id)
})

testthat::test_that("a record that can't be saved doesn't stop the run", {
  live <- new.env(parent = emptyenv())
  live$watch <- \(on_change) live$tell <- on_change
  agent <- list(get_turns = \(...) stop("No turns."))
  records <- list(days = 1L, directory = withr::local_tempdir())
  keep_run_record(live, agent, records)

  testthat::expect_null(
    live$tell(list(status = "completed", kind = "question", run_id = "run"))
  )
  testthat::expect_length(run_record_files(records$directory), 0L)
})

testthat::test_that("a question's record holds the story the model got", {
  live <- new.env(parent = emptyenv())
  live$watch <- \(on_change) live$tell <- on_change
  records <- list(days = 1L, directory = withr::local_tempdir())
  chat <- reading_eval_outcomes()[["direct-quote"]]$chat
  keep_run_record(live, chat, records)
  live$tell(list(
    run_id = strrep("a", 64L),
    kind = "question",
    status = "completed"
  ))

  record <- read_run_record(run_record_files(records$directory))
  story <- reading_eval_suite()$cases[["direct-quote"]]$stories[[1L]]
  testthat::expect_match(record$turns[[1L]]@text, story$markdown, fixed = TRUE)
})

testthat::test_that("a record keeps the steps of a run and none of its settings", {
  chat <- reading_eval_outcomes()[["stuck-orientation"]]$chat
  directory <- withr::local_tempdir()
  run <- list(
    run_id = strrep("a", 64L),
    kind = "orientation",
    status = "failed",
    terminal_reason = "tool_loop"
  )
  turns <- chat$get_turns(include_system_prompt = TRUE)
  path <- write_run_record(directory, run, turns)

  # Anything that isn't plain data could hold a key or a database address.
  types <- character()
  look <- function(value) {
    types <<- union(types, typeof(value))
    if (is.list(value)) {
      lapply(value, look)
    }
    lapply(attributes(value), look)
  }
  look(readRDS(path))
  testthat::expect_in(
    types,
    c("list", "character", "double", "integer", "logical", "NULL")
  )

  testthat::skip_if_not_installed("scans")
  testthat::expect_identical(
    run_scan_report("it", scans::as_trajectory(read_run_record(path)$turns)),
    run_scan_report("it", scans::as_trajectory(turns))
  )
  testthat::expect_match(
    run_records_overview(directory),
    "-orientation-aaaaaaaaaaaa: failed \\(tool_loop\\)[.] .*Repeated tool call"
  )
})

testthat::test_that("old records go, and nothing else in the folder does", {
  directory <- withr::local_tempdir()
  names <- c(
    "20260101T000000Z-question-aaaaaaaaaaaa.rds",
    "20260102T000000Z-question-bbbbbbbbbbbb.rds",
    "mine.rds"
  )
  paths <- file.path(directory, names)
  file.create(paths)
  Sys.setFileTime(paths[c(1L, 3L)], Sys.time() - 15 * 86400)

  delete_old_run_records(list(days = 14L, directory = directory))
  testthat::expect_setequal(list.files(directory), names[2:3])
  delete_old_run_records(list(days = 0L, directory = directory))
  testthat::expect_identical(list.files(directory), "mine.rds")
})
