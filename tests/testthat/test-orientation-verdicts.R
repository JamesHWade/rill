testthat::test_that("the Reader judges the stories and the notes apart", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader-1")
    target <- orientation_test_verdict_target(store, "reader-1")
    revision <- target$snapshot$source_id
    documents <- vapply(
      target$snapshot$output$cards,
      `[[`,
      character(1),
      "document_id"
    )
    saved <- \() orientation_verdict(store, "reader-1", revision)
    testthat::expect_null(saved())

    first <- orientation_verdict_save(
      store,
      "reader-1",
      target,
      stories = "some",
      missed = documents[[2L]],
      words = "  Fewer launches. "
    )
    testthat::expect_identical(saved()$answers, list(stories = "some"))
    testthat::expect_identical(saved()$missed, list(documents[[2L]]))
    testthat::expect_identical(saved()$comment, "Fewer launches.")
    testthat::expect_null(saved()$rating)

    # Picks count as missed only while some of the stories were right.
    orientation_verdict_save(
      store,
      "reader-1",
      target,
      stories = "yes",
      notes = "no",
      missed = documents[[2L]]
    )
    testthat::expect_setequal(names(saved()$answers), c("stories", "notes"))
    testthat::expect_identical(saved()$missed, list())
    testthat::expect_identical(saved()$comment, "")
    testthat::expect_equal(saved()$created_at, first$created_at, tolerance = 1)

    orientation_verdict_save(store, "reader-1", target, words = "Only words.")
    testthat::expect_identical(saved()$answers, list())

    orientation_verdict_save(store, "reader-1", target, words = " ")
    testthat::expect_null(saved())
    testthat::expect_length(store_list_reader_feedback(store, "reader-1"), 0L)
  }
})

testthat::test_that("an answer has to fit what Rill asked", {
  store <- local_orientation_backend_store("memory", "reader-1")
  target <- orientation_test_verdict_target(store, "reader-1")
  cards <- target$snapshot$output$cards
  testthat::expect_mapequal(
    target$snapshot$output$asked,
    list(
      stories = "Were these the right stories?",
      notes = "Did Rill's notes help?"
    )
  )
  nothing <- orientation_test_verdict_target(store, "reader-1", picks = 0L)
  one <- orientation_test_verdict_target(store, "reader-1", picks = 1L)
  testthat::expect_identical(
    nothing$snapshot$output$asked,
    list(stories = "Is that right?")
  )

  for (said in list(
    list(target, stories = "maybe"),
    list(target, stories = c("yes", "no")),
    list(target, stories = "some", missed = "another-document"),
    list(target, words = strrep("a", orientation_words_limit() + 1L)),
    list(target, words = NA_character_),
    list(one, stories = "some"),
    list(nothing, stories = "some"),
    list(nothing, notes = "yes")
  )) {
    testthat::expect_error(
      do.call(orientation_verdict_save, c(list(store, "reader-1"), said)),
      class = "rill_feedback_invalid"
    )
  }
  testthat::expect_length(store_list_reader_feedback(store, "reader-1"), 0L)

  orientation_verdict_save(store, "reader-1", nothing, stories = "no")
  testthat::expect_length(store_list_reader_feedback(store, "reader-1"), 1L)
})

testthat::test_that("an earlier rating of an Orientation keeps its one verdict", {
  store <- local_orientation_backend_store("memory", "reader-1")
  target <- orientation_test_verdict_target(store, "reader-1")
  feedback_save(store, "reader-1", target, "helpful", "clarity", "Private.")
  record <- store_list_reader_feedback(store, "reader-1")[[target$target_id]]

  testthat::expect_null(
    orientation_verdict(store, "reader-1", target$snapshot$source_id)
  )
  testthat::expect_match(
    as.character(feedback_saved_choices(list(record))[[1L]]),
    "Orientation \u00b7 Helpful",
    fixed = TRUE
  )
})

testthat::test_that("saved ratings list both answers", {
  store <- local_orientation_backend_store("postgres", "reader-1")
  target <- orientation_test_verdict_target(store, "reader-1")
  label <- function(...) {
    orientation_verdict_save(store, "reader-1", target, ...)
    records <- unname(store_list_reader_feedback(store, "reader-1"))
    as.character(feedback_saved_choices(records)[[1L]])
  }

  testthat::expect_match(
    label(stories = "some", notes = "yes"),
    "Orientation \u00b7 Stories: some \u00b7 Notes: yes",
    fixed = TRUE
  )
  testthat::expect_match(label(notes = "no"), "\u00b7 Notes: no", fixed = TRUE)
  testthat::expect_match(label(words = "Hm."), "Your words", fixed = TRUE)
})

testthat::test_that("the next request says what the Reader said, and only lately", {
  store <- local_orientation_backend_store("memory", "reader-1")
  target <- orientation_test_verdict_target(store, "reader-1")
  # A comment from before these questions was only ever for review.
  old <- orientation_test_verdict_target(store, "reader-1", revision = "old")
  feedback_save(store, "reader-1", old, "not_helpful", comment = "Private.")
  testthat::expect_null(orientation_steering(store, "reader-1"))

  orientation_verdict_save(
    store,
    "reader-1",
    target,
    stories = "some",
    notes = "no",
    missed = "document-2",
    words = "Fewer launches."
  )
  steering <- orientation_steering(store, "reader-1")
  prompt <- orientation_steering_prompt(steering)

  testthat::expect_identical(steering$ratings, target$target_id)
  testthat::expect_identical(
    steering$hint$orientations,
    list(list(
      picks = list(
        list(title = "A ferry route", site = "Example"),
        list(title = "Lock gates", site = "Example")
      ),
      picks_that_missed = list(list(title = "A launch", site = "Example")),
      right_stories = "some",
      notes_helped = "no",
      reader_said = "Fewer launches."
    ))
  )
  testthat::expect_match(prompt, "Fewer launches.", fixed = TRUE)
  testthat::expect_match(prompt, orientation_verdict_guidance(), fixed = TRUE)
  testthat::expect_no_match(prompt, "Private.", fixed = TRUE)
  testthat::expect_null(
    orientation_steering(
      store,
      "reader-1",
      now = Sys.time() + 61 * 24 * 60 * 60
    )
  )

  testthat::local_mocked_bindings(utc_now = \() "2999-01-01T00:00:00Z")
  for (index in 1:5) {
    orientation_verdict_save(
      store,
      "reader-1",
      orientation_test_verdict_target(
        store,
        "reader-1",
        picks = 0L,
        revision = paste0("later-", index)
      ),
      stories = "no"
    )
  }
  later <- orientation_steering(store, "reader-1")$hint$orientations
  testthat::expect_identical(later, rep(list(list(right_stories = "no")), 5L))
})

testthat::test_that("ratings of picks alone send what they always did", {
  store <- local_orientation_backend_store("memory", "reader-1")
  seed_orientation_backend(store, "reader-1")
  rated <- orientation_test_rating(store, "reader-1", 1L)
  orientation_rate(store, "reader-1", rated$pick, NULL, "helpful")
  steering <- orientation_steering(store, "reader-1")

  testthat::expect_named(
    steering$hint,
    c("more_like", "less_like", "notes_not_useful")
  )
  testthat::expect_no_match(
    orientation_steering_prompt(steering),
    "reader_said",
    fixed = TRUE
  )
})

testthat::test_that("an Orientation knows what it was told", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader-1")
    seed_orientation_backend(store, "reader-1")
    told <- function() {
      orientation_told(
        store,
        "reader-1",
        store_get_orientation(store, "reader-1")
      )$comment
    }
    targets <- lapply(c("revision-1", "revision-2"), function(revision) {
      orientation_test_verdict_target(store, "reader-1", revision = revision)
    })
    orientation_verdict_save(store, "reader-1", targets[[1L]], words = "First.")
    testthat::expect_null(told())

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
    testthat::expect_match(prompts, "First.", fixed = TRUE)
    testthat::expect_identical(
      as.character(unlist(result$run$pinned_inputs$reader_ratings)),
      targets[[1L]]$target_id
    )

    # What the Reader said since then waits for the next one.
    orientation_verdict_save(store, "reader-1", targets[[2L]], words = "Later.")
    testthat::expect_identical(told(), "First.")
    later <- format(Sys.time() + 60, tz = "UTC", usetz = TRUE)
    testthat::with_mocked_bindings(
      orientation_verdict_save(store, "reader-1", targets[[1L]], words = "No."),
      utc_now = \() later
    )
    testthat::expect_null(told())
  }
})

testthat::test_that("the page says who gets the answers", {
  external <- list(destination = list(kind = "external", name = "OpenAI"))
  local <- list(destination = list(kind = "installation", name = "This Mac"))

  testthat::expect_identical(
    orientation_verdict_effect(external),
    list(
      before = "OpenAI gets your answers the next time Rill picks.",
      after = "Saved. OpenAI gets this the next time Rill picks."
    )
  )
  testthat::expect_no_match(
    unlist(orientation_verdict_effect(local)),
    "This Mac",
    fixed = TRUE
  )
  testthat::expect_match(
    orientation_verdict_effect(c(external, demo_mode = TRUE))$before,
    "sends nothing",
    fixed = TRUE
  )
  testthat::expect_match(
    orientation_disclosure(
      list(label = "OpenAI", name = "OpenAI")
    )$ratings,
    "what you wrote",
    fixed = TRUE
  )
})
