testthat::test_that("starting the same Agent Run request is idempotent", {
  store <- rill_store(list(demo_mode = TRUE))
  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  pinned_inputs <- list(
    document_ids = c("document-1", "document-2"),
    policy_version = "v1"
  )

  first <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "orientation-library-42",
    pinned_inputs = pinned_inputs,
    requested_at = requested_at
  )
  replay <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "orientation-library-42",
    pinned_inputs = pinned_inputs[rev(names(pinned_inputs))],
    requested_at = requested_at + 20
  )

  testthat::expect_identical(replay, first)
  testthat::expect_identical(first$status, "pending")
  testthat::expect_identical(first$pinned_inputs, pinned_inputs)
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", first$run_id),
    first
  )
  testthat::expect_error(
    store_start_agent_run(
      store,
      reader_id = "reader-1",
      kind = "orientation",
      request_key = "orientation-library-42",
      pinned_inputs = list(document_ids = "different-document"),
      requested_at = requested_at + 1
    ),
    class = "rill_agent_run_replay_conflict"
  )
})

testthat::test_that("an expired replay does not retain its dead worker", {
  store <- rill_store(list(demo_mode = TRUE))
  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "same-orientation",
    pinned_inputs = list(boundary_hash = "boundary-1"),
    requested_at = requested_at,
    worker_id = "dead-worker"
  )

  replay <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "same-orientation",
    pinned_inputs = list(boundary_hash = "boundary-1"),
    requested_at = requested_at + 31,
    worker_id = "new-worker"
  )

  testthat::expect_identical(replay$run_id, run$run_id)
  testthat::expect_identical(replay$status, "interrupted")
  testthat::expect_identical(replay$terminal_reason, "lease_expired")
})

testthat::test_that("an unclaimed Agent Run expires and releases the Reader", {
  store <- rill_store(list(demo_mode = TRUE))
  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "orientation-library-42",
    pinned_inputs = list(document_ids = "document-1"),
    requested_at = requested_at
  )

  testthat::expect_equal(run$lease_expires_at, requested_at + 30)
  testthat::expect_length(
    store_interrupt_expired_agent_runs(store, requested_at + 29),
    0L
  )

  interrupted <- store_interrupt_expired_agent_runs(
    store,
    requested_at + 30
  )

  testthat::expect_length(interrupted, 1L)
  testthat::expect_identical(interrupted[[1L]]$status, "interrupted")
  replacement <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = list(message_id = "message-17"),
    requested_at = requested_at + 30
  )
  testthat::expect_identical(replacement$status, "pending")
})

testthat::test_that("starting work recovers an expired pending Run", {
  store <- rill_store(list(demo_mode = TRUE))
  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  orphan <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "orphaned-orientation",
    pinned_inputs = list(document_ids = "document-1"),
    requested_at = requested_at
  )

  replacement <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "question-after-orphan",
    pinned_inputs = list(message_id = "message-1"),
    requested_at = requested_at + 31
  )

  testthat::expect_identical(replacement$status, "pending")
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", orphan$run_id)$status,
    "interrupted"
  )
})

testthat::test_that("a Reader has at most one active Agent Run of each kind", {
  store <- rill_store(list(demo_mode = TRUE))
  start <- function(kind, request_key) {
    store_start_agent_run(
      store,
      reader_id = "reader-1",
      kind = kind,
      request_key = request_key,
      pinned_inputs = list(document_ids = "document-1")
    )
  }
  orientation <- start("orientation", "orientation-1")
  question <- start("question", "question-1")

  testthat::expect_identical(orientation$status, "pending")
  testthat::expect_identical(question$status, "pending")
  for (kind in c("orientation", "question")) {
    testthat::expect_error(
      start(kind, paste0(kind, "-2")),
      class = "rill_agent_run_conflict"
    )
  }
  testthat::expect_identical(
    store_get_active_agent_run(store, "reader-1", "question")$run_id,
    question$run_id
  )
})

testthat::test_that("the latest question remains available after interruption", {
  store <- rill_store(list(demo_mode = TRUE))
  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  question <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "question-before-restart",
    pinned_inputs = list(document_id = "document-1"),
    requested_at = requested_at,
    worker_id = "old-process"
  )
  question <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = question$run_id,
    worker_id = "old-process",
    started_at = requested_at,
    lease_expires_at = requested_at + 300
  )
  store_interrupt_agent_runs(
    store,
    recovery = "process_restart",
    recovered_at = requested_at + 1
  )
  orientation <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "orientation-after-restart",
    pinned_inputs = list(boundary_hash = "boundary-2"),
    requested_at = requested_at + 2
  )

  latest <- store_get_latest_agent_run(store, "reader-1", "question")

  testthat::expect_identical(latest$run_id, question$run_id)
  testthat::expect_identical(latest$status, "interrupted")
  testthat::expect_identical(
    store_get_active_agent_run(store, "reader-1", "orientation")$run_id,
    orientation$run_id
  )
})

testthat::test_that("the later of two quick Agent Runs is the latest", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader-1")
    for (key in c("first", "second")) {
      run <- store_start_agent_run(
        store,
        "reader-1",
        "orientation",
        key,
        list()
      )
      store_request_agent_run_cancel(store, "reader-1", run$run_id)
    }
    latest <- store_get_latest_agent_run(store, "reader-1", "orientation")
    testthat::expect_identical(latest$run_id, run$run_id)
  }
})

testthat::test_that("the latest completed question is scoped to its Reader and status", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader-1")
    requested_at <- Sys.time() - 30
    completed <- character()
    statuses <- c("completed", "completed", "failed", "cancelled")
    for (index in seq_along(statuses)) {
      status <- statuses[[index]]
      run <- store_start_agent_run(
        store,
        "reader-1",
        "question",
        paste0("question-", index),
        pinned_inputs = list(document_id = "document-1"),
        requested_at = requested_at + index
      )
      store_claim_agent_run(
        store,
        "reader-1",
        run$run_id,
        "worker",
        lease_expires_at = Sys.time() + 120
      )
      if (identical(status, "cancelled")) {
        store_request_agent_run_cancel(store, "reader-1", run$run_id)
      }
      store_finish_agent_run(store, "reader-1", run$run_id, "worker", status)
      if (identical(status, "completed")) completed <- run$run_id
    }
    store_ensure_reader(store, "reader-2")
    other <- store_start_agent_run(
      store,
      "reader-2",
      "question",
      "other-reader",
      pinned_inputs = list(document_id = "document-2"),
      requested_at = requested_at + 10
    )
    store_claim_agent_run(
      store,
      "reader-2",
      other$run_id,
      "worker",
      lease_expires_at = Sys.time() + 120
    )
    store_finish_agent_run(
      store,
      "reader-2",
      other$run_id,
      "worker",
      "completed"
    )
    store_start_agent_run(
      store,
      "reader-1",
      "orientation",
      "active-orientation",
      pinned_inputs = list(boundary_hash = "boundary-1"),
      requested_at = requested_at + 20
    )
    testthat::expect_identical(
      store_get_latest_agent_run(store, "reader-1", "question")$status,
      "cancelled"
    )
    testthat::expect_identical(
      store_get_latest_agent_run(
        store,
        "reader-1",
        "question",
        status = "completed"
      )$run_id,
      completed
    )
    testthat::expect_null(
      store_get_latest_agent_run(
        store,
        "reader-3",
        "question",
        status = "completed"
      )
    )
  }
})

testthat::test_that("a Document's questions are listed oldest first", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader-1")
    store_ensure_reader(store, "reader-2")
    requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
    ask <- function(minute, document_id, reader_id = "reader-1") {
      run <- store_start_agent_run(
        store,
        reader_id,
        "question",
        paste("question", minute),
        pinned_inputs = list(document_id = document_id),
        requested_at = requested_at + minute * 60
      )
      store_request_agent_run_cancel(store, reader_id, run$run_id)
      run$run_id
    }
    first <- ask(1, "document-1")
    ask(2, "document-2")
    ask(3, "document-1", reader_id = "reader-2")
    third <- ask(4, "document-1")
    fourth <- ask(5, "document-1")
    listed <- function(...) {
      runs <- store_list_question_agent_runs(
        store,
        "reader-1",
        "document-1",
        ...
      )
      vapply(runs, `[[`, character(1), "run_id")
    }

    testthat::expect_identical(listed(), c(first, third, fourth))
    testthat::expect_identical(listed(limit = 2L), c(third, fourth))
    testthat::expect_identical(
      store_list_question_agent_runs(store, "reader-1", "document-3"),
      list()
    )
  }
})

testthat::test_that("an unconfirmed interrupt releases an owned Agent Run", {
  store <- rill_store(list(demo_mode = TRUE))
  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "question-with-lost-controller",
    pinned_inputs = list(document_id = "document-1"),
    requested_at = requested_at,
    worker_id = "worker-1"
  )
  run <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    started_at = requested_at,
    lease_expires_at = requested_at + 300
  )
  interrupted_at <- requested_at + 2

  interrupted <- store_interrupt_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    terminal_reason = "interrupt_unconfirmed:reader_cancelled",
    interrupted_at = interrupted_at
  )

  testthat::expect_identical(interrupted$status, "interrupted")
  testthat::expect_identical(interrupted$terminal_at, interrupted_at)
  testthat::expect_identical(
    interrupted$terminal_reason,
    "interrupt_unconfirmed:reader_cancelled"
  )
  testthat::expect_null(interrupted$lease_expires_at)
  testthat::expect_null(
    store_interrupt_agent_run(
      store,
      reader_id = "reader-1",
      run_id = run$run_id,
      worker_id = "worker-1",
      terminal_reason = "interrupt_unconfirmed:reader_cancelled",
      interrupted_at = interrupted_at + 1
    )
  )
})

testthat::test_that("claiming an Agent Run records worker ownership", {
  store <- rill_store(list(demo_mode = TRUE))
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "orientation",
    request_key = "orientation-library-42",
    pinned_inputs = list(document_ids = "document-1")
  )
  started_at <- as.POSIXct("2026-09-02 12:01:00", tz = "UTC")
  lease_expires_at <- as.POSIXct("2026-09-02 12:02:00", tz = "UTC")

  claimed <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    started_at = started_at,
    lease_expires_at = lease_expires_at
  )

  testthat::expect_identical(claimed$status, "running")
  testthat::expect_identical(claimed$worker_id, "worker-1")
  testthat::expect_identical(claimed$started_at, started_at)
  testthat::expect_identical(claimed$lease_expires_at, lease_expires_at)
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", run$run_id),
    claimed
  )
})

testthat::test_that("a failed pending Agent Run releases the Reader", {
  store <- rill_store(list(demo_mode = TRUE))
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = list(message_id = "message-17"),
    worker_id = "worker-1"
  )
  failed_at <- as.POSIXct("2026-09-02 12:01:00", tz = "UTC")

  failed <- store_fail_unstarted_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    phase = "start",
    terminal_reason = "claim_error:test_database_error",
    failed_at = failed_at
  )

  testthat::expect_identical(failed$status, "failed")
  testthat::expect_identical(
    failed$terminal_reason,
    "claim_error:test_database_error"
  )
  testthat::expect_identical(failed$terminal_at, failed_at)
  testthat::expect_null(
    store_fail_unstarted_agent_run(
      store,
      reader_id = "reader-1",
      run_id = run$run_id,
      worker_id = "worker-1",
      phase = "start",
      terminal_reason = "claim_failed",
      failed_at = failed_at + 1
    )
  )
  next_run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-18",
    pinned_inputs = list(message_id = "message-18")
  )
  testthat::expect_identical(next_run$status, "pending")

  claimed <- store_start_agent_run(
    store,
    reader_id = "reader-2",
    kind = "question",
    request_key = "ask-rill-message-19",
    pinned_inputs = list(message_id = "message-19"),
    worker_id = "worker-2"
  )
  claimed <- store_claim_agent_run(
    store,
    reader_id = "reader-2",
    run_id = claimed$run_id,
    worker_id = "worker-2",
    lease_expires_at = failed_at + 300
  )
  testthat::expect_null(
    store_fail_unstarted_agent_run(
      store,
      reader_id = "reader-2",
      run_id = claimed$run_id,
      worker_id = "different-worker",
      phase = "claim",
      terminal_reason = "claim_failed",
      failed_at = failed_at + 1
    )
  )
  testthat::expect_null(
    store_fail_unstarted_agent_run(
      store,
      reader_id = "reader-2",
      run_id = claimed$run_id,
      worker_id = "worker-2",
      phase = "start",
      terminal_reason = "start_error:test_database_error",
      failed_at = failed_at + 1
    )
  )
  failed_claim <- store_fail_unstarted_agent_run(
    store,
    reader_id = "reader-2",
    run_id = claimed$run_id,
    worker_id = "worker-2",
    phase = "claim",
    terminal_reason = "claim_error:test_database_error",
    failed_at = failed_at + 1
  )
  testthat::expect_identical(failed_claim$status, "failed")
  testthat::expect_null(failed_claim$lease_expires_at)
})

testthat::test_that("cancellation remains pending until a worker confirms it", {
  store <- rill_store(list(demo_mode = TRUE))
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = list(message_id = "message-17")
  )
  run <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    lease_expires_at = as.POSIXct("2026-09-02 12:02:00", tz = "UTC")
  )
  requested_at <- as.POSIXct("2026-09-02 12:01:30", tz = "UTC")

  cancelling <- store_request_agent_run_cancel(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    requested_at = requested_at
  )

  testthat::expect_identical(cancelling$status, "cancelling")
  testthat::expect_identical(cancelling$cancel_requested_at, requested_at)
  testthat::expect_identical(
    store_get_agent_run(store, "reader-1", run$run_id),
    cancelling
  )

  cancelled <- store_finish_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    status = "cancelled",
    response_text = "Half an answer"
  )
  testthat::expect_identical(cancelled$status, "cancelled")
  testthat::expect_null(cancelled$response_text)
})

testthat::test_that("an unclaimed Agent Run cancels immediately", {
  store <- rill_store(list(demo_mode = TRUE))
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = list(message_id = "message-17")
  )
  requested_at <- as.POSIXct("2026-09-02 12:01:30", tz = "UTC")

  cancelled <- store_request_agent_run_cancel(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    requested_at = requested_at
  )

  testthat::expect_identical(cancelled$status, "cancelled")
  testthat::expect_identical(
    cancelled$terminal_reason,
    "cancelled_before_start"
  )
  testthat::expect_identical(cancelled$terminal_at, requested_at)
  testthat::expect_null(cancelled$lease_expires_at)
  next_run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-18",
    pinned_inputs = list(message_id = "message-18")
  )
  testthat::expect_identical(next_run$status, "pending")
})

testthat::test_that("a completed Agent Run keeps its answer and releases the Reader", {
  store <- rill_store(list(demo_mode = TRUE))
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = list(message_id = "message-17")
  )
  run <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    lease_expires_at = as.POSIXct("2026-09-02 12:02:00", tz = "UTC")
  )
  finished_at <- as.POSIXct("2026-09-02 12:02:00", tz = "UTC")
  usage <- list(requests = 1L, output_tokens = 120L)

  completed <- store_finish_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    status = "completed",
    usage = usage,
    terminal_reason = "complete",
    deputy_run_id = "deputy-run-17",
    response_text = "The complete answer",
    evidence = list(list(id = 1L, quote = "Exactly this.")),
    finished_at = finished_at
  )

  testthat::expect_identical(completed$status, "completed")
  testthat::expect_identical(completed$terminal_at, finished_at)
  testthat::expect_identical(
    completed$response_text,
    "The complete answer"
  )
  testthat::expect_identical(
    completed$evidence,
    list(list(id = 1L, quote = "Exactly this."))
  )
  testthat::expect_null(completed$lease_expires_at)
  testthat::expect_identical(completed$usage, usage)
  testthat::expect_identical(completed$terminal_reason, "complete")
  testthat::expect_identical(completed$deputy_run_id, "deputy-run-17")

  next_run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-18",
    pinned_inputs = list(document_ids = "document-2")
  )
  testthat::expect_identical(next_run$status, "pending")
})

testthat::test_that("ordinary lease recovery clears expired active work", {
  store <- rill_store(list(demo_mode = TRUE))
  requested_at <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  run <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-17",
    pinned_inputs = list(message_id = "message-17"),
    requested_at = requested_at
  )
  run <- store_claim_agent_run(
    store,
    reader_id = "reader-1",
    run_id = run$run_id,
    worker_id = "worker-1",
    started_at = requested_at + 60,
    lease_expires_at = as.POSIXct("2026-09-02 12:02:00", tz = "UTC")
  )
  active <- store_start_agent_run(
    store,
    reader_id = "reader-2",
    kind = "question",
    request_key = "ask-rill-message-18",
    pinned_inputs = list(message_id = "message-18"),
    requested_at = requested_at
  )
  active <- store_claim_agent_run(
    store,
    reader_id = "reader-2",
    run_id = active$run_id,
    worker_id = "worker-2",
    started_at = requested_at,
    lease_expires_at = requested_at + 300
  )
  cancelling <- store_start_agent_run(
    store,
    reader_id = "reader-4",
    kind = "question",
    request_key = "question-cancelling-expired",
    pinned_inputs = list(message_id = "message-cancelling-expired"),
    requested_at = requested_at
  )
  cancelling <- store_claim_agent_run(
    store,
    reader_id = "reader-4",
    run_id = cancelling$run_id,
    worker_id = "worker-4",
    started_at = requested_at,
    lease_expires_at = requested_at + 120
  )
  cancelling <- store_request_agent_run_cancel(
    store,
    reader_id = "reader-4",
    run_id = cancelling$run_id,
    requested_at = requested_at + 90
  )
  pending <- store_start_agent_run(
    store,
    reader_id = "reader-3",
    kind = "orientation",
    request_key = "orientation-never-started",
    pinned_inputs = list(document_ids = "document-1"),
    requested_at = requested_at
  )
  recovered_at <- as.POSIXct("2026-09-02 12:03:00", tz = "UTC")

  interrupted <- store_interrupt_expired_agent_runs(store, recovered_at)

  testthat::expect_setequal(
    vapply(interrupted, `[[`, character(1), "run_id"),
    c(run$run_id, cancelling$run_id, pending$run_id)
  )
  testthat::expect_identical(
    vapply(interrupted, `[[`, character(1), "status"),
    rep("interrupted", 3L)
  )
  testthat::expect_equal(
    vapply(
      interrupted,
      \(item) as.numeric(item$terminal_at),
      numeric(1)
    ),
    rep(as.numeric(recovered_at), 3L)
  )
  testthat::expect_identical(
    vapply(interrupted, `[[`, character(1), "terminal_reason"),
    rep("lease_expired", 3L)
  )
  testthat::expect_all_true(vapply(
    interrupted,
    \(item) is.null(item$lease_expires_at),
    logical(1)
  ))
  testthat::expect_length(
    store_interrupt_expired_agent_runs(store, recovered_at),
    0L
  )
  testthat::expect_error(
    store_start_agent_run(
      store,
      reader_id = "reader-2",
      kind = "question",
      request_key = "ask-rill-message-19",
      pinned_inputs = list(message_id = "message-19"),
      requested_at = recovered_at
    ),
    class = "rill_agent_run_conflict"
  )
  recovered <- store_get_agent_run(store, "reader-1", run$run_id)
  testthat::expect_identical(recovered$status, "interrupted")
  replacement <- store_start_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = "ask-rill-message-20",
    pinned_inputs = list(message_id = "message-20"),
    requested_at = recovered_at
  )
  testthat::expect_identical(replacement$status, "pending")
})
