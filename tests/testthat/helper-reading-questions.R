expect_reading_questions_contract <- function(backend) {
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
