expect_orientation_destination_contract <- function(store, reader_id) {
  config <- orientation_destination_test_config()
  initial <- orientation_destination_state(store, reader_id, config)

  testthat::expect_identical(initial$available, TRUE)
  testthat::expect_identical(initial$enabled, FALSE)
  testthat::expect_identical(initial$confirmed, FALSE)
  testthat::expect_identical(initial$needs_confirmation, TRUE)
  testthat::expect_identical(initial$destination$provider_id, "openai")
  testthat::expect_identical(
    initial$destination$endpoint,
    "https://api.openai.com/v1"
  )
  testthat::expect_identical(initial$destination$kind, "external")

  confirmed_at <- as.POSIXct("2026-09-02 16:00:00", tz = "UTC")
  confirmed <- confirm_orientation_destination(
    store,
    reader_id,
    config,
    confirmed_at = confirmed_at
  )
  testthat::expect_identical(confirmed$enabled, TRUE)
  testthat::expect_identical(confirmed$confirmed, TRUE)
  testthat::expect_identical(confirmed$confirmed_at, confirmed_at)

  disabled <- set_orientation_enabled(
    store,
    reader_id,
    enabled = FALSE,
    config = config
  )
  testthat::expect_identical(disabled$enabled, FALSE)
  testthat::expect_identical(disabled$confirmed, TRUE)
  testthat::expect_identical(disabled$confirmed_at, confirmed_at)

  enabled <- set_orientation_enabled(
    store,
    reader_id,
    enabled = TRUE,
    config = config
  )
  testthat::expect_identical(enabled$enabled, TRUE)
  testthat::expect_identical(enabled$confirmed_at, confirmed_at)

  changed <- orientation_destination_state(
    store,
    reader_id,
    orientation_destination_test_config("anthropic/claude-test")
  )
  testthat::expect_identical(changed$enabled, FALSE)
  testthat::expect_identical(changed$confirmed, FALSE)
  testthat::expect_identical(changed$needs_confirmation, TRUE)

  upgraded <- orientation_destination_state(
    store,
    reader_id,
    orientation_destination_test_config("openai/gpt-newer")
  )
  testthat::expect_identical(upgraded$enabled, TRUE)
  testthat::expect_identical(upgraded$confirmed, TRUE)

  other <- orientation_destination_state(store, "other-reader", config)
  testthat::expect_identical(other$enabled, FALSE)
  testthat::expect_identical(other$confirmed, FALSE)
  testthat::expect_identical(other$outgrown, FALSE)

  # Consent from when Orientation sent only the newest stories.
  save_destination_choice(
    store,
    reader_id,
    "orientation",
    TRUE,
    rill_agent_data_destination_details(
      config$agent_model,
      policy_url = config$agent_policy_url
    )
  )
  earlier <- orientation_destination_state(store, reader_id, config)
  testthat::expect_identical(earlier$enabled, FALSE)
  testthat::expect_identical(earlier$needs_confirmation, TRUE)
  testthat::expect_identical(earlier$outgrown, TRUE)
  again <- confirm_orientation_destination(store, reader_id, config)
  testthat::expect_identical(again$enabled, TRUE)
  testthat::expect_identical(again$outgrown, FALSE)
}

expect_question_destination_contract <- function(store, reader_id) {
  config <- orientation_destination_test_config()
  status <- function(reader = reader_id, ...) {
    question_destination_state(
      store,
      reader,
      orientation_destination_test_config(...)
    )$status
  }
  confirm_orientation_destination(store, reader_id, config)
  testthat::expect_identical(status(), "unconfirmed")

  set_orientation_enabled(store, reader_id, enabled = FALSE, config = config)
  allowed <- set_questions_enabled(store, reader_id, TRUE, config)
  testthat::expect_identical(allowed$status, "allowed")
  testthat::expect_identical(status(model = "openai/gpt-newer"), "allowed")
  testthat::expect_identical(status(model = "anthropic"), "unconfirmed")
  testthat::expect_identical(
    status(base_url = "https://models.example/v1"),
    "unconfirmed"
  )
  testthat::expect_identical(
    status(policy_url = "https://provider.example/new"),
    "unconfirmed"
  )
  testthat::expect_identical(status("other-reader"), "unconfirmed")

  # The web is a part of what a Reader agrees to.
  offline <- config
  offline$agent_web <- FALSE
  state <- \(config) question_destination_state(store, reader_id, config)$status
  testthat::expect_identical(state(offline), "allowed")
  set_questions_enabled(store, reader_id, TRUE, offline)
  testthat::expect_identical(state(offline), "allowed")
  testthat::expect_identical(state(config), "unconfirmed")
  set_questions_enabled(store, reader_id, TRUE, config)
  testthat::expect_identical(state(config), "allowed")

  testthat::expect_identical(
    orientation_destination_state(store, reader_id, config)$enabled,
    FALSE
  )

  # Consent from when Ask Rill sent only the open story.
  save_destination_choice(
    store,
    reader_id,
    "questions",
    TRUE,
    question_destination_state(store, reader_id, config)$destination
  )
  testthat::expect_identical(status(), "unconfirmed")

  set_questions_enabled(store, reader_id, FALSE, config)
  testthat::expect_identical(status(), "off")
  testthat::expect_identical(status(model = "anthropic"), "off")
  testthat::expect_identical(status(model = "ollama"), "off")
}
