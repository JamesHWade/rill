testthat::test_that("questions are described in Settings, the panel, and the dialog", {
  store <- local_orientation_backend_store("memory", "reader-1")
  config <- orientation_destination_test_config()
  text <- function(ui) {
    html <- gsub("<script>.*</script>", "", as.character(ui))
    cat(gsub("(\\s*<[^>]+>\\s*)+", "\n", html))
  }
  show <- function(config) {
    state <- question_destination_state(store, "reader-1", config)
    text(question_destination_settings_ui(state))
    text(question_destination_note_ui(state))
  }

  testthat::expect_snapshot({
    show(config)
    text(question_destination_confirmation_ui(
      question_destination_state(store, "reader-1", config)
    ))
    invisible(set_questions_enabled(store, "reader-1", TRUE, config))
    show(config)
    invisible(set_questions_enabled(store, "reader-1", FALSE, config))
    show(config)
    show(orientation_destination_test_config(policy_url = ""))
    show(orientation_destination_test_config("aws_bedrock/claude"))
  })
})

testthat::test_that("the dialog names Reader Memory only when it is sent", {
  store <- local_orientation_backend_store("memory", "reader-1")
  state <- question_destination_state(
    store,
    "reader-1",
    orientation_destination_test_config()
  )

  testthat::expect_no_match(
    as.character(question_destination_confirmation_ui(state)),
    "Reader Memory"
  )
  testthat::expect_match(
    as.character(question_destination_confirmation_ui(state, memory = TRUE)),
    "your accepted Reader Memory,",
    fixed = TRUE
  )
})
