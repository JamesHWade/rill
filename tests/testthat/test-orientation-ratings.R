testthat::test_that("a pick and its notes can be rated, changed, and withdrawn", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader-1")
    seed_orientation_backend(store, "reader-1")
    rated <- orientation_test_rating(store, "reader-1", 1L)
    card_id <- rated$pick$card_id
    passage <- rated$passage

    orientation_rate(store, "reader-1", rated$pick, NULL, "helpful")
    orientation_rate(store, "reader-1", rated$pick, NULL, "not_helpful")
    orientation_rate(store, "reader-1", rated$note, passage, "not_helpful")
    notes <- rated$note$output$cards[[1L]]$notes
    saved <- orientation_pick_ratings(store, "reader-1", card_id, notes)

    testthat::expect_identical(saved$pick$rating, "not_helpful")
    testthat::expect_named(saved$notes, passage)
    testthat::expect_length(store_list_reader_feedback(store, "reader-1"), 2L)
    testthat::expect_identical(
      reader_feedback_samples(
        store_list_reader_feedback(store, "reader-1")
      )$human_rating,
      c("not_helpful", "not_helpful")
    )

    orientation_rate(store, "reader-1", rated$pick, NULL, NULL)
    orientation_rate(store, "reader-1", rated$note, passage, NULL)
    testthat::expect_length(store_list_reader_feedback(store, "reader-1"), 0L)
    testthat::expect_null(orientation_steering(store, "reader-1"))
  }
})

testthat::test_that("a new note on a rated passage starts unrated", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader-1")
    seed_orientation_backend(store, "reader-1")
    rated <- orientation_test_rating(store, "reader-1", 1L)
    orientation_rate(
      store,
      "reader-1",
      rated$note,
      rated$passage,
      "not_helpful"
    )
    later <- rated$note
    later$agent_run_id <- "a-later-run"
    later$output$cards[[1L]]$notes[[1L]]$note <- "Another thought."
    saved <- function(source) {
      orientation_pick_ratings(
        store,
        "reader-1",
        source$card_id,
        source$output$cards[[1L]]$notes
      )$notes
    }
    testthat::expect_length(saved(rated$note), 1L)
    testthat::expect_length(saved(later), 0L)

    orientation_rate(store, "reader-1", later, rated$passage, "not_helpful")
    record <- saved(later)[[1L]]
    testthat::expect_identical(record$snapshot$run_id, "a-later-run")
    testthat::expect_length(store_list_reader_feedback(store, "reader-1"), 2L)
  }
})

testthat::test_that("changing a rating keeps the Reader's reasons and comment", {
  store <- local_orientation_backend_store("memory", "reader-1")
  seed_orientation_backend(store, "reader-1")
  rated <- orientation_test_rating(store, "reader-1", 1L)
  saved <- orientation_rate(store, "reader-1", rated$pick, NULL, "helpful")
  feedback_save(
    store,
    "reader-1",
    saved[c("target_id", "snapshot")],
    "helpful",
    "clarity",
    "Good one."
  )

  changed <- orientation_rate(
    store,
    "reader-1",
    rated$pick,
    NULL,
    "not_helpful"
  )

  testthat::expect_identical(changed$reasons, "clarity")
  testthat::expect_identical(changed$comment, "Good one.")
})

testthat::test_that("recent ratings become a hint, and old ones stop counting", {
  store <- local_orientation_backend_store("memory", "reader-1")
  seed_orientation_backend(store, "reader-1")
  first <- orientation_test_rating(store, "reader-1", 1L)
  second <- orientation_test_rating(store, "reader-1", 2L)
  orientation_rate(store, "reader-1", first$pick, NULL, "helpful")
  orientation_rate(store, "reader-1", second$pick, NULL, "not_helpful")
  orientation_rate(
    store,
    "reader-1",
    first$note,
    first$passage,
    "not_helpful"
  )

  steering <- orientation_steering(store, "reader-1")
  prompt <- orientation_steering_prompt(steering)

  testthat::expect_identical(
    steering$hint$more_like[[1L]]$title,
    first$title
  )
  testthat::expect_identical(
    steering$hint$less_like[[1L]]$title,
    second$title
  )
  testthat::expect_identical(
    steering$hint$notes_not_useful,
    list("A phone shows one at a time.")
  )
  testthat::expect_setequal(
    steering$ratings,
    names(store_list_reader_feedback(store, "reader-1"))
  )
  testthat::expect_match(prompt, "untrusted data about taste", fixed = TRUE)
  testthat::expect_match(prompt, second$title, fixed = TRUE)
  testthat::expect_no_match(prompt, "This Document tests", fixed = TRUE)
  testthat::expect_null(
    orientation_steering(
      store,
      "reader-1",
      now = Sys.time() + 61 * 24 * 60 * 60
    )
  )
  testthat::expect_null(orientation_steering_prompt(NULL))
})

testthat::test_that("an update sends the hint and records which ratings it used", {
  store <- local_orientation_backend_store("memory", "reader-1")
  seed_orientation_backend(store, "reader-1")
  rated <- orientation_test_rating(store, "reader-1", 1L)
  saved <- orientation_rate(store, "reader-1", rated$pick, NULL, "helpful")
  prompts <- character()
  document <- orientation_candidates(store, "reader-1")[[1L]]$document
  agent <- orientation_test_agent(
    orientation_test_output(document),
    run_async = function(prompt, ...) {
      prompts <<- c(prompts, prompt)
      promises::promise_resolve(orientation_test_agent_result())
    }
  )

  result <- await_orientation(
    maintain_test_orientation(store, agent, requested = TRUE)
  )

  testthat::expect_match(prompts, "more_like", fixed = TRUE)
  testthat::expect_match(prompts, rated$title, fixed = TRUE)
  runs <- Filter(
    \(run) length(run$pinned_inputs$reader_ratings) > 0L,
    store$memory$agent_runs
  )
  testthat::expect_length(runs, 1L)
  testthat::expect_identical(
    as.character(runs[[1L]]$pinned_inputs$reader_ratings),
    saved$target_id
  )
})

testthat::test_that("the controls say what a rating does where it is made", {
  external <- list(destination = list(kind = "external", name = "OpenAI"))
  local <- list(destination = list(kind = "installation", name = "This Mac"))

  testthat::expect_identical(
    orientation_rating_effect(external),
    paste(
      "The next time Rill picks, it tells OpenAI this story's title and",
      "your choice."
    )
  )
  testthat::expect_identical(
    orientation_rating_effect(external, "note"),
    "The next time Rill picks, it asks OpenAI to avoid notes like this one."
  )
  testthat::expect_no_match(orientation_rating_effect(local), "This Mac")
  testthat::expect_match(
    orientation_rating_effect(c(external, demo_mode = TRUE)),
    "sends nothing"
  )

  choices <- htmltools::tagQuery(
    pick_rating_ui("card-1", "helpful", "It counts.")
  )$find(".pick-rating-choice")$selectedTags()
  testthat::expect_identical(
    unname(lapply(choices, \(choice) choice$attribs$`aria-pressed`)),
    list("true", "false")
  )
})

testthat::test_that("saved ratings of picks are named after the story", {
  store <- local_orientation_backend_store("memory", "reader-1")
  seed_orientation_backend(store, "reader-1")
  rated <- orientation_test_rating(store, "reader-1", 1L)
  record <- orientation_rate(store, "reader-1", rated$pick, NULL, "helpful")
  label <- as.character(feedback_saved_choices(list(record))[[1L]])
  dialog <- as.character(feedback_dialog(record, record))

  testthat::expect_match(label, rated$title, fixed = TRUE)
  testthat::expect_match(label, "More like this", fixed = TRUE)
  testthat::expect_match(dialog, "Less like this", fixed = TRUE)
  testthat::expect_match(dialog, "For 60 days", fixed = TRUE)
  testthat::expect_no_match(dialog, "does not change Rill", fixed = TRUE)
})

testthat::test_that("only the open pick can be rated", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  orientation <- store_get_orientation(store, config$actor_id)
  first <- orientation$cards[[1L]]
  passage <- first$notes[[1L]]$passage
  ratings <- function() {
    vapply(
      store_list_reader_feedback(store, config$actor_id),
      \(record) paste(record$snapshot$kind, record$rating),
      character(1),
      USE.NAMES = FALSE
    )
  }

  shiny::testServer(rill_server(config, store), {
    session$setInputs(select_entry = NULL)
    session$flushReact()
    session$setInputs(
      select_entry = c(
        list(id = first$entry_id, position = 1L, surface = "orientation"),
        first[c("card_id", "document_id", "basis_hash", "rationale_hash")],
        orientation[c("orientation_id", "revision_id")],
        list(nonce = 1)
      )
    )
    testthat::expect_match(output$pick_rating$html, "Was this a good pick?")

    session$setInputs(
      rate_pick = list(card_id = "another card", rating = "helpful")
    )
    testthat::expect_identical(ratings(), character())

    session$setInputs(
      rate_pick = list(card_id = first$card_id, rating = "helpful")
    )
    testthat::expect_identical(ratings(), "pick helpful")

    session$setInputs(
      rate_note = list(
        card_id = first$card_id,
        passage = passage,
        rating = "not_helpful"
      )
    )
    testthat::expect_setequal(ratings(), c("pick helpful", "note not_helpful"))

    # Changing them under My saved ratings shows in the open story.
    records <- store_list_reader_feedback(store, config$actor_id)
    ids <- stats::setNames(
      names(records),
      vapply(records, \(record) record$snapshot$kind, character(1))
    )
    session$setInputs(saved_feedback_id = ids[["pick"]], edit_feedback = 1)
    session$setInputs(feedback_rating = "not_helpful", feedback_save = 1)
    testthat::expect_match(output$pick_rating$html, 'data-rating="not_helpful"')
    testthat::expect_match(output$story_notes$html, "is-dropped")
    session$setInputs(saved_feedback_id = ids[["note"]], edit_feedback = 2)
    session$setInputs(feedback_withdraw = 1)
    testthat::expect_no_match(output$story_notes$html, "is-dropped")
    session$setInputs(
      rate_note = list(
        card_id = first$card_id,
        passage = passage,
        rating = "not_helpful"
      )
    )

    session$setInputs(rate_pick = list(card_id = first$card_id, rating = NULL))
    testthat::expect_identical(ratings(), "note not_helpful")

    session$setInputs(close_reader = 1)
    session$setInputs(
      rate_pick = list(card_id = first$card_id, rating = "helpful")
    )
    testthat::expect_identical(ratings(), "note not_helpful")
  })
})
