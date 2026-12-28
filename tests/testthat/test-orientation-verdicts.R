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
