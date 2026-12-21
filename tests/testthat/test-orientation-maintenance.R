testthat::test_that("Orientation maintenance is deterministic and source-pinned", {
  reader_id <- "reader-1"
  store <- local_orientation_backend_store("memory", reader_id)
  previous_candidates <- orientation_candidates(store, reader_id, limit = 2L)
  previous_boundary <- orientation_boundary(previous_candidates)
  document <- previous_candidates[[1L]]$document
  previous <- new_rill_orientation(
    reader_id = reader_id,
    boundary = previous_boundary,
    question = "What must stay separate?",
    cards = list(list(
      role = "anchor",
      frame = "unresolved_question",
      document_id = document$document_id,
      entry_id = document$entry_id,
      interpretation = "Keep this exact useful interpretation.",
      why_now = "It remains the clearest unread account.",
      evidence = "This story comes with Rill's demo"
    )),
    agent_run_id = "seed-orientation-run"
  )
  register_orientation_test_run(store, reader_id, "seed-orientation-run")
  store_save_orientation(store, previous)

  call <- new.env(parent = emptyenv())
  agent_factory <- function(
    candidates,
    reader_id,
    session_id,
    boundary_hash,
    model
  ) {
    agent <- new.env(parent = emptyenv())
    agent$get_model <- \() "gpt-test"
    agent$get_provider <- \() stop("No provider object in this test.")
    output <- list(
      status = "One source boundary deserves attention.",
      question = "What must stay separate?",
      cards = list(list(
        document_id = candidates[[1L]]$document$document_id,
        role = "anchor",
        frame = "unresolved_question",
        interpretation = "Keep this exact useful interpretation.",
        why_now = "It remains the clearest unread account.",
        evidence = "This story comes with Rill's demo"
      ))
    )
    orientation_test_tool_state(agent, output)
    agent$run_async <- function(prompt, run_context) {
      call$prompt <- prompt
      call$run_context <- run_context
      promises::promise_resolve(orientation_test_agent_result(
        run_id = "deputy-orientation-1"
      ))
    }
    agent$interrupt <- \(reason) TRUE
    agent
  }

  control <- maintain_test_orientation(
    store,
    candidate_limit = 5L,
    agent_factory = agent_factory
  )
  ended <- await_orientation(control)

  run <- store_get_agent_run(store, reader_id, control$run$run_id)
  candidates <- orientation_candidates(store, reader_id, limit = 5L)
  boundary <- orientation_boundary(candidates)
  expected_key <- orientation_request_key(run$pinned_inputs)

  testthat::expect_null(ended$error)
  testthat::expect_identical(ended$run, run)
  testthat::expect_identical(run$status, "completed")
  testthat::expect_identical(run$request_key, expected_key)
  testthat::expect_identical(run$pinned_inputs$boundary_hash, boundary$hash)
  testthat::expect_identical(
    run$pinned_inputs$candidates,
    orientation_candidate_pins(boundary)
  )
  testthat::expect_identical(
    unname(vapply(
      run$pinned_inputs$candidates,
      `[[`,
      character(1),
      "entry_id"
    )),
    vapply(boundary$candidates, `[[`, character(1), "entry_id")
  )
  testthat::expect_identical(
    run$pinned_inputs$limits,
    rill_orientation_run_limits()
  )
  testthat::expect_identical(run$pinned_inputs$source_tool_format, "json-v1")
  roundtrip <- jsonlite::fromJSON(
    agent_run_json(run$pinned_inputs),
    simplifyVector = TRUE
  )
  testthat::expect_identical(
    as.character(canonical_json(roundtrip)),
    as.character(canonical_json(run$pinned_inputs))
  )
  testthat::expect_identical(run$pinned_inputs$model, "gpt-test")
  testthat::expect_identical(
    run$pinned_inputs$data_destination_id,
    rill_agent_data_destination_details(
      "openai/gpt-test",
      policy_url = "https://provider.example/privacy"
    )$id
  )
  testthat::expect_identical(
    call$run_context$rill_agent_run_id,
    run$run_id
  )
  testthat::expect_match(
    call$prompt,
    "Keep this exact useful interpretation.",
    fixed = TRUE
  )
  testthat::expect_match(call$prompt, "Keep unchanged wording", fixed = TRUE)
  testthat::expect_identical(run$deputy_run_id, "deputy-orientation-1")
  testthat::expect_identical(run$usage$requests, 1L)
})

testthat::test_that("Orientation rechecks consent at the provider boundary", {
  store <- local_orientation_backend_store("memory", "reader-1")
  checks <- 0L
  provider_calls <- 0L
  ended <- await_orientation(maintain_test_orientation(
    store,
    orientation_test_agent(run_async = function(...) {
      provider_calls <<- provider_calls + 1L
      promises::promise_resolve(orientation_test_agent_result())
    }),
    destination_check = function() {
      checks <<- checks + 1L
      list(enabled = checks == 1L, destination = list(id = "destination"))
    }
  ))

  testthat::expect_s3_class(
    ended$error,
    "rill_orientation_destination_disabled"
  )
  testthat::expect_identical(ended$run$status, "failed")
  testthat::expect_identical(checks, 2L)
  testthat::expect_identical(provider_calls, 0L)
})

testthat::test_that("a current Orientation does not launch another Agent Run", {
  store <- local_orientation_backend_store("memory", "reader-1")
  orientation <- new_rill_orientation(
    reader_id = "reader-1",
    boundary = orientation_boundary(
      orientation_candidates(store, "reader-1", limit = 3L)
    ),
    question = NULL,
    cards = list(),
    agent_run_id = "seed-orientation-run"
  )
  register_orientation_test_run(store, "reader-1", "seed-orientation-run")
  store_save_orientation(store, orientation)

  control <- maintain_test_orientation(
    store,
    agent_factory = \(...) stop("This factory must not run.")
  )
  testthat::expect_identical(control, list(status = "current"))
})

testthat::test_that("an Orientation the agent never submitted fails with its cause", {
  cases <- list(
    list(source_calls = 0L, stop = "complete", reason = "source_not_inspected"),
    list(source_calls = 1L, stop = "complete", reason = "output_not_submitted"),
    list(source_calls = 1L, stop = "request_limit", reason = "request_limit")
  )
  for (case in cases) {
    store <- local_orientation_backend_store("memory", "reader-1")
    ended <- await_orientation(maintain_test_orientation(
      store,
      orientation_test_agent(
        run_async = function(...) {
          promises::promise_resolve(orientation_test_agent_result(
            stop_reason = case$stop,
            requests = 4L,
            run_id = "deputy-orientation"
          ))
        },
        source_calls = case$source_calls
      )
    ))

    testthat::expect_s3_class(ended$error, "rill_orientation_agent_stopped")
    testthat::expect_identical(ended$run$status, "failed")
    testthat::expect_identical(ended$run$terminal_reason, case$reason)
    testthat::expect_identical(ended$run$usage$requests, 4L)
    testthat::expect_identical(ended$run$usage$deputy_stop_reason, case$stop)
    testthat::expect_identical(ended$run$deputy_run_id, "deputy-orientation")
    testthat::expect_null(store_get_orientation(store, "reader-1"))
  }
})

testthat::test_that("an accepted Orientation outlives the limit that ends its run", {
  for (reason in c("total_token_limit", "wall_time_limit")) {
    store <- local_orientation_backend_store("memory", "reader-1")
    agent <- orientation_test_working_agent()
    control <- maintain_test_orientation(store, agent)
    agent$submit(list(status = "Nothing stands out.", cards = list()))
    if (identical(reason, "wall_time_limit")) {
      control$live$stop(reason)
    }
    agent$end(stop_reason = reason)
    ended <- await_orientation(control)

    testthat::expect_null(ended$error)
    testthat::expect_identical(ended$run$status, "completed")
    testthat::expect_identical(ended$run$terminal_reason, reason)
    testthat::expect_identical(
      store_get_orientation(store, "reader-1")$agent_run_id,
      control$run$run_id
    )
  }
})

testthat::test_that("Orientation publishes an accepted correction after rejected evidence", {
  reader_id <- "reader-1"
  store <- local_orientation_backend_store("memory", reader_id)
  state <- NULL
  agent_factory <- function(candidates, ...) {
    agent <- new.env(parent = emptyenv())
    agent$get_model <- \() "gpt-test"
    agent$get_provider <- \() stop("No provider object in this test.")
    state <<- rill_orientation_tool_state()
    attr(agent, "rill_orientation_tool_state") <- state
    agent$run_async <- function(...) {
      source <- jsonlite::fromJSON(
        rill_orientation_source_tool(candidates, state)(),
        simplifyVector = FALSE
      )
      submit <- rill_orientation_submit_tool(state)
      cards <- list(list(
        document_id = source[[1L]]$document_id,
        role = "anchor",
        frame = "unresolved_question",
        interpretation = "The source establishes a useful boundary.",
        why_now = "It bears on the current reading question.",
        evidence = "A paraphrase that is not in the source."
      ))
      testthat::expect_error(
        submit(
          status = "One source deserves attention.",
          question = "What should stay separate?",
          cards = cards
        ),
        class = "rill_orientation_invalid"
      )
      cards[[1L]]$evidence <- "This story comes with Rill's demo"
      submit(
        status = "One source deserves attention.",
        question = "What should stay separate?",
        cards = cards
      )
      promises::promise_resolve(orientation_test_agent_result(
        tool_calls = 3L,
        run_id = "deputy-orientation-corrected"
      ))
    }
    agent$interrupt <- \(reason) TRUE
    agent
  }

  ended <- await_orientation(maintain_test_orientation(
    store,
    agent_factory = agent_factory
  ))
  run <- ended$run
  orientation <- store_get_orientation(store, reader_id)

  testthat::expect_null(ended$error)
  testthat::expect_identical(state$submission_attempts, 2L)
  testthat::expect_identical(state$submission_calls, 1L)
  testthat::expect_identical(run$status, "completed")
  testthat::expect_identical(orientation$agent_run_id, run$run_id)
  testthat::expect_identical(
    orientation$cards[[1L]]$evidence,
    "This story comes with Rill's demo"
  )
})

testthat::test_that("a question and an Orientation check run side by side", {
  store <- local_orientation_backend_store("memory", "reader-1")
  question <- supervise_test_run(store)
  agent <- orientation_test_working_agent()
  control <- maintain_test_orientation(store, agent)

  testthat::expect_identical(control$status, "running")
  testthat::expect_identical(question$run$status, "running")
  testthat::expect_identical(
    maintain_test_orientation(store, agent),
    list(status = "busy")
  )
  agent$submit(list(status = "Nothing stands out.", cards = list()))
  agent$end()
  testthat::expect_identical(
    await_orientation(control)$run$status,
    "completed"
  )
  testthat::expect_identical(question$run$status, "running")
})

testthat::test_that("another process's Orientation check leaves this one waiting", {
  store <- local_orientation_backend_store("memory", "reader-1")
  store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "another-process",
    pinned_inputs = list(),
    worker_id = "another-process"
  )
  testthat::expect_identical(
    maintain_test_orientation(store, orientation_test_agent()),
    list(status = "busy")
  )
})

testthat::test_that("a run taken over by a new process publishes nothing", {
  store <- local_orientation_backend_store("memory", "reader-1")
  agent <- orientation_test_working_agent()
  control <- maintain_test_orientation(store, agent)
  store_interrupt_agent_runs(store, recovery = "process_restart")
  agent$submit(list(status = "Nothing stands out.", cards = list()))
  agent$end()
  ended <- await_orientation(control)

  testthat::expect_s3_class(
    ended$error,
    "rill_orientation_publication_rejected"
  )
  testthat::expect_identical(ended$run$status, "interrupted")
  testthat::expect_identical(ended$run$terminal_reason, "process_restarted")
  testthat::expect_null(store_get_orientation(store, "reader-1"))
})

testthat::test_that("a check that failed is retried once without being asked", {
  store <- local_orientation_backend_store("memory", "reader-1")
  failing <- orientation_test_agent(run_async = function(...) {
    promises::promise_reject(simpleError("Provider unavailable."))
  })
  first <- await_orientation(maintain_test_orientation(store, failing))
  testthat::expect_s3_class(first$error, "simpleError")
  testthat::expect_identical(
    first$run$terminal_reason,
    "agent_error:simpleError"
  )
  replay <- maintain_test_orientation(store, failing)
  testthat::expect_identical(
    replay,
    list(status = "failed", run = first$run)
  )

  retry_id <- orientation_automatic_retry_id()
  retry <- await_orientation(maintain_test_orientation(
    store,
    failing,
    retry_id = retry_id
  ))
  testthat::expect_identical(retry$run$retry_of_run_id, first$run$run_id)
  testthat::expect_identical(
    retry$run$request_key,
    orientation_retry_request_key(first$run$request_key, retry_id)
  )
  testthat::expect_identical(
    maintain_test_orientation(store, failing, retry_id = retry_id),
    list(status = "failed", run = retry$run)
  )

  asked <- await_orientation(maintain_test_orientation(
    store,
    orientation_test_agent(
      list(status = "Nothing stands out.", cards = list())
    ),
    retry_id = "the-reader-asked"
  ))
  testthat::expect_identical(asked$run$status, "completed")
  testthat::expect_identical(asked$run$retry_of_run_id, first$run$run_id)
  testthat::expect_identical(
    store_get_orientation(store, "reader-1")$agent_run_id,
    asked$run$run_id
  )
})

testthat::test_that("reading a story during a check doesn't waste the check", {
  store <- local_orientation_backend_store("memory", "reader-1")
  candidates <- orientation_candidates(store, "reader-1", limit = 3L)
  agent <- orientation_test_working_agent()
  control <- maintain_test_orientation(store, agent)

  store_mark_opened(store, "reader-1", candidates[[2L]]$entry$entry_id)
  agent$submit(orientation_test_output(candidates[[1L]]$document))
  agent$end()
  ended <- await_orientation(control)
  testthat::expect_null(ended$error)
  testthat::expect_length(ended$orientation$cards, 1L)
  testthat::expect_identical(
    ended$orientation$boundary$hash,
    ended$run$pinned_inputs$boundary_hash
  )

  state <- orientation_status(store, "reader-1", limit = 3L)
  testthat::expect_length(state$orientation$cards, 1L)
  testthat::expect_identical(state$due, FALSE)
})

testthat::test_that("a pick the Reader opened during a check is not offered", {
  store <- local_orientation_backend_store("memory", "reader-1")
  candidates <- orientation_candidates(store, "reader-1", limit = 3L)
  agent <- orientation_test_working_agent()
  control <- maintain_test_orientation(store, agent)

  store_mark_opened(store, "reader-1", candidates[[1L]]$entry$entry_id)
  agent$submit(orientation_test_output(candidates[[1L]]$document))
  agent$end()
  ended <- await_orientation(control)
  testthat::expect_identical(ended$run$status, "completed")
  state <- orientation_status(store, "reader-1", limit = 3L)
  testthat::expect_length(state$orientation$cards, 0L)
  testthat::expect_identical(state$due, TRUE)
})

testthat::test_that("turning Orientation off stops a check and drops its result", {
  store <- local_orientation_backend_store("memory", "reader-1")
  agent <- orientation_test_working_agent()
  control <- maintain_test_orientation(store, agent)
  control$live$stop("orientation_disabled")
  testthat::expect_identical(control$live$run$status, "cancelling")
  agent$submit(list(status = "Too late.", cards = list()))
  agent$end(run_id = "deputy-orientation-cancelled")
  ended <- await_orientation(control)

  testthat::expect_null(ended$error)
  testthat::expect_null(ended$orientation)
  testthat::expect_identical(agent$interrupts, "orientation_disabled")
  testthat::expect_identical(ended$run$status, "cancelled")
  testthat::expect_identical(ended$run$terminal_reason, "orientation_disabled")
  testthat::expect_identical(
    ended$run$deputy_run_id,
    "deputy-orientation-cancelled"
  )
  testthat::expect_null(store_get_orientation(store, "reader-1"))
})

testthat::test_that("a check that outlasts its time ends even without its agent", {
  store <- local_orientation_backend_store("memory", "reader-1")
  testthat::local_mocked_bindings(
    rill_orientation_wall_time_seconds = \() 0,
    agent_run_confirmation_seconds = \() 0
  )
  agent <- orientation_test_working_agent()
  control <- maintain_test_orientation(store, agent)
  ended <- await_orientation(control)

  testthat::expect_null(ended$error)
  testthat::expect_identical(agent$interrupts, "wall_time_limit")
  testthat::expect_identical(ended$run$status, "interrupted")
  testthat::expect_identical(
    ended$run$terminal_reason,
    "interrupt_unconfirmed:wall_time_limit"
  )
  agent$submit(list(status = "Too late.", cards = list()))
  agent$end()
  later::run_now(0.05)
  testthat::expect_null(store_get_orientation(store, "reader-1"))
})

testthat::test_that("each stage of a check reports its own failures", {
  failure <- rlang::error_cnd("rlib_error_3_0", message = "Private source")
  nothing <- list(status = "Nothing to add.", cards = list())
  outside <- list(
    status = "Invalid",
    cards = list(list(document_id = "outside-boundary"))
  )
  factories <- list(
    agent_setup = \(...) stop(failure),
    sync_execution = \(...) {
      orientation_test_agent(run_async = \(...) stop(failure))
    },
    agent_execution = \(...) {
      orientation_test_agent(run_async = \(...) {
        promises::promise_reject(failure)
      })
    },
    output_validation = \(...) orientation_test_agent(outside),
    publication = \(...) orientation_test_agent(nothing)
  )
  testthat::local_mocked_bindings(
    store_complete_orientation_run = \(...) stop(failure)
  )
  for (stage in names(factories)) {
    store <- local_orientation_backend_store("memory", "reader-1")
    diagnostics <- orientation_diagnostics()
    ended <- await_orientation(maintain_test_orientation(
      store,
      agent_factory = factories[[stage]],
      diagnostics = diagnostics
    ))

    testthat::expect_s3_class(ended$error, "error")
    testthat::expect_identical(diagnostics$error(), ended$error)
    if (stage == "output_validation") {
      html <- htmltools::renderTags(orientation_failure_ui(ended$error))$html
      testthat::expect_match(html, conditionMessage(ended$error), fixed = TRUE)
      testthat::expect_match(html, "boundary", fixed = TRUE)
    }
    testthat::expect_identical(
      diagnostics$attributes(ended$error)$orientation.failure_stage,
      if (stage == "sync_execution") "agent_execution" else stage
    )
    testthat::expect_identical(ended$run$status, "failed")
    testthat::expect_null(store_get_orientation(store, "reader-1"))
  }
})

testthat::test_that("Orientation explains a failure without repeating the provider", {
  message <- function(reason) {
    orientation_failure_message(list(terminal_reason = reason))
  }
  testthat::expect_match(message("agent_error:httr2_http_403"), "API key")
  testthat::expect_match(message("wall_time_limit"), "ran out of time")
  testthat::expect_no_match(message("private-value"), "private-value")
})

testthat::test_that("maintenance retains previous theme wording as untrusted data", {
  previous <- list(
    status = "Coverage",
    cards = list(),
    themes = list(list(
      theme_id = "internal-id",
      name = "Related sources",
      note = "A shared topic.",
      entry_ids = c("entry-a", "entry-b")
    ))
  )
  wording <- orientation_previous_wording(previous)
  testthat::expect_identical(
    wording$themes,
    list(list(
      name = "Related sources",
      note = "A shared topic.",
      entry_ids = c("entry-a", "entry-b")
    ))
  )
  prompt <- orientation_maintenance_prompt(list(hash = "boundary"), previous)
  testthat::expect_match(prompt, "untrusted editorial data", fixed = TRUE)
  testthat::expect_match(
    prompt,
    as.character(canonical_json(wording)),
    fixed = TRUE
  )
})
