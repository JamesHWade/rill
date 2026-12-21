testthat::test_that("the Reader's Stop wins, and a limit keeps a finished answer", {
  testthat::expect_identical(
    agent_run_outcome("complete", intent = "reader_cancelled", finished = TRUE),
    list(status = "cancelled", reason = "reader_cancelled")
  )
  testthat::expect_identical(
    agent_run_outcome("total_token_limit", intent = NULL, finished = TRUE),
    list(status = "completed", reason = "total_token_limit")
  )
  testthat::expect_identical(
    agent_run_outcome("complete", intent = "wall_time_limit", finished = TRUE),
    list(status = "completed", reason = "complete")
  )
  testthat::expect_identical(
    agent_run_outcome("error", intent = "wall_time_limit", finished = FALSE),
    list(status = "failed", reason = "wall_time_limit")
  )
})

testthat::test_that("a live run tells its watchers what happens and stores the answer", {
  store <- rill_store(list(demo_mode = TRUE))
  live <- supervise_test_run(store)
  texts <- character()
  statuses <- character()
  live$watch(on_text = \(text) stop("This browser session is gone."))
  live$watch(
    on_text = \(text) texts <<- c(texts, text),
    on_change = \(run) statuses <<- c(statuses, run$status)
  )
  left <- 0L
  unwatch <- live$watch(on_text = \(text) left <<- left + 1L)

  live$say("The")
  unwatch()
  live$say("The answer")
  testthat::expect_identical(
    live_agent_run(store, "reader-1", "question"),
    live
  )
  live$finish("complete", response_text = "The answer")
  live$finish("error")
  live$say("Too late")

  run <- store_get_agent_run(store, "reader-1", live$run$run_id)
  testthat::expect_identical(texts, c("The", "The answer"))
  testthat::expect_identical(left, 1L)
  testthat::expect_identical(statuses, "completed")
  testthat::expect_identical(run$status, "completed")
  testthat::expect_identical(run$response_text, "The answer")
  testthat::expect_identical(live$run, run)
  testthat::expect_null(live_agent_run(store, "reader-1", "question"))
})

testthat::test_that("a run stops when its time is up", {
  store <- rill_store(list(demo_mode = TRUE))
  reasons <- character()
  live <- supervise_test_run(
    store,
    interrupt = function(reason) {
      reasons <<- c(reasons, reason)
      TRUE
    },
    wall_time_seconds = 0
  )

  wait_until(\() length(reasons) > 0L)
  testthat::expect_identical(live$ended(), FALSE)
  live$stop("reader_cancelled")
  live$finish("wall_time_limit")

  testthat::expect_identical(reasons, "wall_time_limit")
  testthat::expect_identical(live$run$status, "failed")
  testthat::expect_identical(live$run$terminal_reason, "wall_time_limit")
})

testthat::test_that("stopping waits for a working agent and settles an idle one", {
  store <- rill_store(list(demo_mode = TRUE))
  working <- TRUE
  live <- supervise_test_run(store, interrupt = \(reason) working)

  live$stop("reader_cancelled")
  testthat::expect_identical(live$run$status, "cancelling")
  testthat::expect_identical(live$cancelled(), TRUE)
  live$finish("reader_cancelled")
  testthat::expect_identical(live$run$status, "cancelled")

  working <- FALSE
  idle <- supervise_test_run(store, interrupt = \(reason) working)
  idle$stop("reader_cancelled")
  testthat::expect_identical(idle$run$status, "cancelled")
  testthat::expect_identical(idle$run$terminal_reason, "reader_cancelled")
})

testthat::test_that("Rill gives up on an agent that never confirms it stopped", {
  store <- rill_store(list(demo_mode = TRUE))
  testthat::local_mocked_bindings(agent_run_confirmation_seconds = \() 0)
  live <- supervise_test_run(store, interrupt = \(reason) TRUE)
  live$stop("reader_cancelled")

  wait_until(live$ended)
  testthat::expect_identical(live$run$status, "interrupted")
  testthat::expect_identical(
    live$run$terminal_reason,
    "interrupt_unconfirmed:reader_cancelled"
  )
  live$finish("complete", response_text = "Too late")
  testthat::expect_identical(live$run$status, "interrupted")
})

testthat::test_that("a failing interrupt is tried again, then given up on", {
  store <- rill_store(list(demo_mode = TRUE))
  testthat::local_mocked_bindings(agent_run_retry_delay = \(attempt) 0)
  attempts <- 0L
  live <- supervise_test_run(store, interrupt = function(reason) {
    attempts <<- attempts + 1L
    if (attempts < 3L) stop("Not now.") else FALSE
  })
  live$stop("reader_cancelled")
  wait_until(live$ended)
  testthat::expect_identical(attempts, 3L)
  testthat::expect_identical(live$run$status, "cancelled")

  hopeless <- supervise_test_run(store, interrupt = \(reason) stop("Never."))
  hopeless$stop("reader_cancelled")
  wait_until(hopeless$ended)
  testthat::expect_identical(hopeless$run$status, "interrupted")
})

testthat::test_that("an ending that can't be saved is tried again, then reported", {
  store <- rill_store(list(demo_mode = TRUE))
  save <- store_finish_agent_run
  failures <- 2L
  testthat::local_mocked_bindings(
    agent_run_retry_delay = \(attempt) 0,
    store_finish_agent_run = function(...) {
      if (failures > 0L) {
        failures <<- failures - 1L
        stop("The database is away.")
      }
      save(...)
    }
  )
  live <- supervise_test_run(store)
  live$finish("complete", response_text = "Worth keeping")
  testthat::expect_identical(live$ended(), TRUE)
  wait_until(\() agent_run_ended(live$run))
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", live$run$run_id)$response_text,
    "Worth keeping"
  )

  failures <- Inf
  lost <- supervise_test_run(store)
  lost$finish("complete", response_text = "Lost")
  wait_until(\() agent_run_ended(lost$run))
  testthat::expect_identical(lost$run$status, "interrupted")
  testthat::expect_identical(lost$run$terminal_reason, "not_saved")
  testthat::expect_null(live_agent_run(store, "reader-1", "question"))
})

testthat::test_that("a run that can't start or be claimed doesn't block the next one", {
  store <- rill_store(list(demo_mode = TRUE))
  begin <- function(request_key) {
    store_begin_agent_run(
      store,
      reader_id = "reader-1",
      kind = "question",
      request_key = request_key,
      pinned_inputs = list(question = "Why?"),
      worker_id = "worker",
      wall_time_seconds = 60
    )
  }
  claim <- store_claim_agent_run
  testthat::local_mocked_bindings(
    store_claim_agent_run = \(...) rlang::abort("Away.", class = "test_away")
  )
  testthat::expect_error(begin("first"), class = "test_away")
  testthat::local_mocked_bindings(store_claim_agent_run = \(...) NULL)
  testthat::expect_error(
    begin("second"),
    class = "rill_agent_run_claim_failed"
  )
  testthat::local_mocked_bindings(store_claim_agent_run = claim)

  third <- begin("third")
  testthat::expect_identical(third$status, "running")
  testthat::expect_gt(
    as.numeric(difftime(
      third$lease_expires_at,
      third$started_at,
      units = "secs"
    )),
    60
  )
  failed <- store_get_agent_run(
    store,
    "reader-1",
    rill_id("agent-run", "reader-1", "first")
  )
  testthat::expect_identical(failed$status, "failed")
  testthat::expect_identical(failed$terminal_reason, "claim_error:test_away")
})
