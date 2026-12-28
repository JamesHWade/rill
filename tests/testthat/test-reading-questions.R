for (backend in c("memory", "postgres")) {
  testthat::test_that(
    paste(
      backend,
      "finds stories locally, rejects stale edits and isolates readers"
    ),
    {
      store <- highlight_test_store(backend)
      id <- "reader-1"
      target <- list(id = "provider")
      testthat::expect_null(reading_question(store, id))
      testthat::expect_error(
        change_reading_question(store, id, "", strrep("a", 401L)),
        class = "rill_question_invalid"
      )
      testthat::expect_identical(
        change_reading_question(store, id, "", "How late was the ferry?"),
        TRUE
      )
      current <- reading_question(store, id)
      testthat::expect_null(question_for(store, id, "orientation", target))
      testthat::expect_null(question_for(store, id, "newsletter", target))
      testthat::expect_null(reading_question(store, "reader-2"))
      matches <- question_matches(store, id, current)
      testthat::expect_identical(matches[[1]]$id, "story-1")
      testthat::expect_match(
        paste(matches[[1]]$excerpt, collapse = ""),
        "ferry"
      )
      testthat::expect_identical(
        change_reading_question(store, id, "", "Stale tab"),
        FALSE
      )
      testthat::expect_identical(
        change_reading_question(
          store,
          id,
          current$question_id,
          "Why the delay?",
          orientation = "provider"
        ),
        TRUE
      )
      testthat::expect_identical(
        change_reading_question(store, id, current$question_id),
        FALSE
      )
      testthat::expect_null(question_for(store, id, "newsletter", target))
      testthat::expect_null(question_for(
        store,
        id,
        "orientation",
        list(id = "other")
      ))
      focus <- question_for(store, id, "orientation", target)
      testthat::expect_match(
        orientation_maintenance_prompt(
          list(hash = "example"),
          reading_focus = focus
        ),
        "Why the delay?",
        fixed = TRUE
      )
      testthat::expect_identical(
        change_reading_question(store, id, focus$question_id),
        TRUE
      )
      testthat::expect_null(reading_question(store, id))
    }
  )
}
testthat::test_that("only an authorized newsletter chooser receives the question", {
  store <- newsletter_test_store()
  config <- newsletter_test_config()
  state <- set_newsletter_enabled(store, "reader-1", TRUE, config)
  question <- "Do the mayors ever count the ledgers twice?"
  change_reading_question(
    store,
    "reader-1",
    "",
    question,
    newsletter = state$destination$id
  )
  agents <- newsletter_test_agents()
  result <- await_orientation(write_test_newsletter(
    store,
    agents,
    config = config
  ))
  testthat::expect_match(agents$log$prompts[[1]], question, fixed = TRUE)
  testthat::expect_no_match(
    paste(unlist(agents$log$prompts[-1]), collapse = " "),
    question,
    fixed = TRUE
  )
  testthat::expect_no_match(
    as.character(canonical_json(result$run$pinned_inputs)),
    question,
    fixed = TRUE
  )
  testthat::expect_identical(
    result$run$pinned_inputs$reading_question_id,
    reading_question(store, "reader-1")$question_id
  )
})

testthat::test_that("changing the question before a run starts revokes the old permission", {
  store <- newsletter_test_store()
  config <- newsletter_test_config()
  state <- set_newsletter_enabled(store, "reader-1", TRUE, config)
  change_reading_question(
    store,
    "reader-1",
    "",
    "Private reading goal",
    newsletter = state$destination$id
  )
  old <- reading_question(store, "reader-1")
  agents <- newsletter_test_agents()
  work <- write_test_newsletter(store, agents, config = config)
  change_reading_question(store, "reader-1", old$question_id)
  await_orientation(work)
  testthat::expect_no_match(agents$log$prompts[[1]], "Private reading goal")
})

testthat::test_that("Orientation sees only its own approved question for this run", {
  reader <- "reader-1"
  question <- "What does the other ledger say?"
  for (permission in c("newsletter", "orientation", "withdrawn")) {
    store <- local_orientation_backend_store("memory", reader)
    destination <- orientation_test_destination_check(store, reader)
    provider <- destination()$destination$id
    change_reading_question(
      store,
      reader,
      "",
      question,
      orientation = if (permission == "newsletter") "" else provider,
      newsletter = provider
    )
    focus <- reading_question(store, reader)
    captured <- new.env()
    document <- orientation_candidates(store, reader)[[1L]]$document
    agent <- orientation_test_agent(
      orientation_test_output(document),
      run_async = function(prompt, ...) {
        captured$prompt <- prompt
        promises::promise_resolve(orientation_test_agent_result())
      }
    )
    # The second check runs just before sending the prompt. Simulate a
    # replacement in another session after the run pinned the question.
    checks <- 0L
    work <- maintain_test_orientation(
      store,
      agent,
      destination_check = function() {
        checks <<- checks + 1L
        if (permission == "withdrawn" && checks == 2L) {
          change_reading_question(
            store,
            reader,
            focus$question_id,
            "Replacement?",
            orientation = provider
          )
        }
        destination()
      }
    )
    result <- await_orientation(work)
    testthat::expect_identical(
      grepl(question, captured$prompt, fixed = TRUE),
      identical(permission, "orientation")
    )
    testthat::expect_no_match(captured$prompt, "Replacement?", fixed = TRUE)
    testthat::expect_no_match(
      as.character(canonical_json(result$run$pinned_inputs)),
      question,
      fixed = TRUE
    )
  }
})
