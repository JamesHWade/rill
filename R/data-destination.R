# Each Reader decides where Rill may send their stories, separately for
# Orientation, questions and the newsletter. A choice holds for one exact
# destination.
data_destination_record <- function(store, reader_id, purpose, lock = FALSE) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT * FROM data_destination_settings",
        "WHERE reader_id = $1 AND purpose = $2",
        if (lock) "FOR SHARE"
      ),
      params = list(reader_id, purpose)
    )
    if (!nrow(rows)) {
      return(NULL)
    }
    return(as.list(rows[1L, , drop = FALSE]))
  }
  store$memory$data_destination_settings[[purpose]][[reader_id]]
}

validate_data_destination_setting <- function(setting) {
  required <- c(
    "reader_id",
    "purpose",
    "enabled",
    "destination_id",
    "destination_name",
    "destination_kind",
    "updated_at"
  )
  if (!is.list(setting) || any(!required %in% names(setting))) {
    cli::cli_abort(
      "The data destination setting is incomplete.",
      class = "rill_data_destination_invalid"
    )
  }
  valid_scalar_string <- function(value) {
    is.character(value) &&
      length(value) == 1L &&
      !is.na(value) &&
      nzchar(value)
  }
  kind_valid <- valid_scalar_string(setting$destination_kind) &&
    setting$destination_kind %in% c("external", "installation")
  policy_url <- rill_agent_http_url(
    setting$policy_url %||% "",
    "policy_url",
    allow_blank = TRUE
  )
  setting$policy_url <- policy_url
  external_enabled_without_confirmation <- kind_valid &&
    identical(setting$destination_kind, "external") &&
    isTRUE(setting$enabled) &&
    (is.null(setting$confirmed_at) ||
      length(setting$confirmed_at) != 1L ||
      is.na(setting$confirmed_at))
  external_enabled_without_policy <- kind_valid &&
    identical(setting$destination_kind, "external") &&
    isTRUE(setting$enabled) &&
    is.na(policy_url)
  if (
    !valid_scalar_string(setting$reader_id) ||
      !valid_scalar_string(setting$purpose) ||
      !setting$purpose %in% c("orientation", "questions", "newsletter") ||
      !valid_scalar_string(setting$destination_id) ||
      !valid_scalar_string(setting$destination_name) ||
      !is.logical(setting$enabled) ||
      length(setting$enabled) != 1L ||
      is.na(setting$enabled) ||
      !kind_valid ||
      external_enabled_without_confirmation ||
      external_enabled_without_policy
  ) {
    cli::cli_abort(
      "The data destination setting violates its consent contract.",
      class = "rill_data_destination_invalid"
    )
  }
  setting
}

store_save_data_destination <- function(store, setting) {
  setting <- validate_data_destination_setting(setting)
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "INSERT INTO data_destination_settings (",
        paste(
          "reader_id, enabled, destination_id, destination_name,",
          "destination_kind, policy_url, confirmed_at, updated_at, purpose"
        ),
        ") VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9)",
        "ON CONFLICT (reader_id, purpose) DO UPDATE SET",
        paste(
          "enabled = EXCLUDED.enabled,",
          "destination_id = EXCLUDED.destination_id,",
          "destination_name = EXCLUDED.destination_name,",
          "destination_kind = EXCLUDED.destination_kind,",
          "policy_url = EXCLUDED.policy_url,",
          "confirmed_at = EXCLUDED.confirmed_at,",
          "updated_at = EXCLUDED.updated_at"
        )
      ),
      params = list(
        setting$reader_id,
        setting$enabled,
        setting$destination_id,
        setting$destination_name,
        setting$destination_kind,
        setting$policy_url %||% as.character(NA),
        setting$confirmed_at %||% as.POSIXct(NA, tz = "UTC"),
        setting$updated_at,
        setting$purpose
      )
    )
    return(invisible(setting))
  }
  store$memory$data_destination_settings[[setting$purpose]][[
    setting$reader_id
  ]] <- setting
  invisible(setting)
}

# A Reader agrees to a provider and to what Orientation may send it. Change this
# when Orientation can send more, so it asks again. Until version 2 it sent only
# the 36 newest unread stories. Nothing leaves for a model inside the
# installation, so there is nothing to ask again.
orientation_destination_scope <- function(destination) {
  if (identical(destination$kind, "external")) {
    destination$id <- rill_id("orientation-scope", "2", destination$id)
  }
  destination
}

# `outgrown` is a choice the Reader made before Orientation could send as much.
orientation_destination_state <- function(store, reader_id, config) {
  provider <- rill_agent_data_destination_details(
    config$agent_model,
    base_url = config$agent_base_url %||% "",
    policy_url = config$agent_policy_url %||% ""
  )
  destination <- orientation_destination_scope(provider)
  record <- data_destination_record(store, reader_id, "orientation")
  matches <- !is.null(record) &&
    identical(record$destination_id, destination$id)
  externally_confirmed <- matches &&
    !is.null(record$confirmed_at) &&
    length(record$confirmed_at) == 1L &&
    !is.na(record$confirmed_at)
  confirmed <- identical(destination$kind, "installation") ||
    externally_confirmed
  available <- isTRUE(config$orientation_enabled) &&
    !isTRUE(config$demo_mode)
  endpoint_ready <- isTRUE(destination$endpoint_ready)
  policy_ready <- identical(destination$kind, "installation") ||
    !is.na(destination$policy_url)
  preference_enabled <- matches && isTRUE(record$enabled)

  list(
    reader_id = reader_id,
    available = available,
    enabled = available &&
      endpoint_ready &&
      policy_ready &&
      preference_enabled &&
      confirmed,
    preference_enabled = preference_enabled,
    confirmed = confirmed,
    endpoint_ready = endpoint_ready,
    policy_ready = policy_ready,
    needs_endpoint_configuration = available && !endpoint_ready,
    needs_configuration = available && (!endpoint_ready || !policy_ready),
    needs_confirmation = available &&
      identical(destination$kind, "external") &&
      endpoint_ready &&
      policy_ready &&
      !confirmed,
    outgrown = available &&
      !matches &&
      isTRUE(record$enabled) &&
      identical(record$destination_id, provider$id),
    confirmed_at = if (externally_confirmed) record$confirmed_at else NULL,
    destination = destination,
    demo_mode = isTRUE(config$demo_mode)
  )
}

orientation_destination_state_token <- function(state) {
  rill_id(
    "orientation-destination-state",
    state$reader_id,
    state$destination$id,
    state$enabled,
    state$preference_enabled,
    state$confirmed,
    state$endpoint_ready,
    state$policy_ready,
    state$confirmed_at %||% ""
  )
}

confirm_orientation_destination <- function(
  store,
  reader_id,
  config,
  confirmed_at = Sys.time()
) {
  state <- orientation_destination_state(store, reader_id, config)
  if (!isTRUE(state$available)) {
    cli::cli_abort(
      "Orientation is off for this installation.",
      class = "rill_orientation_unavailable"
    )
  }
  destination <- state$destination
  if (!isTRUE(state$endpoint_ready)) {
    cli::cli_abort(
      paste(
        "Set RILL_AGENT_BASE_URL to the model's endpoint before turning on",
        "Orientation."
      ),
      class = "rill_orientation_endpoint_required"
    )
  }
  if (!isTRUE(state$policy_ready)) {
    cli::cli_abort(
      paste(
        "Set RILL_AGENT_POLICY_URL to the provider's data policy before",
        "turning on Orientation."
      ),
      class = "rill_orientation_policy_required"
    )
  }
  now <- as.POSIXct(confirmed_at, tz = "UTC")
  store_save_data_destination(
    store,
    list(
      reader_id = reader_id,
      purpose = "orientation",
      enabled = TRUE,
      destination_id = destination$id,
      destination_name = destination$name,
      destination_kind = destination$kind,
      policy_url = destination$policy_url,
      confirmed_at = if (identical(destination$kind, "external")) now else NULL,
      updated_at = now
    )
  )
  orientation_destination_state(store, reader_id, config)
}

set_orientation_enabled <- function(
  store,
  reader_id,
  enabled,
  config,
  updated_at = Sys.time()
) {
  state <- orientation_destination_state(store, reader_id, config)
  if (isTRUE(enabled) && !isTRUE(state$available)) {
    cli::cli_abort(
      "Orientation is off for this installation.",
      class = "rill_orientation_unavailable"
    )
  }
  if (
    isTRUE(enabled) &&
      !isTRUE(state$endpoint_ready)
  ) {
    cli::cli_abort(
      paste(
        "Set RILL_AGENT_BASE_URL to the model's endpoint before turning on",
        "Orientation."
      ),
      class = "rill_orientation_endpoint_required"
    )
  }
  if (
    isTRUE(enabled) &&
      !isTRUE(state$policy_ready)
  ) {
    cli::cli_abort(
      paste(
        "Set RILL_AGENT_POLICY_URL to the provider's data policy before",
        "turning on Orientation."
      ),
      class = "rill_orientation_policy_required"
    )
  }
  if (
    isTRUE(enabled) &&
      identical(state$destination$kind, "external") &&
      !isTRUE(state$confirmed)
  ) {
    cli::cli_abort(
      "Confirm the model provider in the sidebar before turning on Orientation.",
      class = "rill_orientation_confirmation_required"
    )
  }

  record <- data_destination_record(store, reader_id, "orientation")
  now <- as.POSIXct(updated_at, tz = "UTC")
  if (!isTRUE(enabled) && !is.null(record)) {
    record$enabled <- FALSE
    record$updated_at <- now
    store_save_data_destination(store, record)
  } else {
    destination <- state$destination
    store_save_data_destination(
      store,
      list(
        reader_id = reader_id,
        purpose = "orientation",
        enabled = isTRUE(enabled),
        destination_id = destination$id,
        destination_name = destination$name,
        destination_kind = destination$kind,
        policy_url = destination$policy_url,
        confirmed_at = state$confirmed_at,
        updated_at = now
      )
    )
  }
  orientation_destination_state(store, reader_id, config)
}

# Whether Rill may send this Reader's questions, with the story each is about:
# "allowed", "unconfirmed", "off", or "unconfigured" when Rill can't say where
# they would go or which policy applies there. A model inside the installation
# needs no confirmation, unless it can open pages on the web. Turning questions
# off holds for every destination.
question_destination_state <- function(store, reader_id, config) {
  destination <- rill_agent_data_destination_details(
    config$agent_model,
    base_url = config$agent_base_url %||% "",
    policy_url = config$agent_policy_url %||% ""
  )
  record <- data_destination_record(store, reader_id, "questions")
  internal <- identical(destination$kind, "installation")
  missing <- data_destination_missing_setting(destination)
  web <- !identical(config$agent_web, FALSE)
  # Agreeing to the web covers questions without it, and not the other way around.
  confirmed <- isTRUE(
    record$destination_id %in%
      c(
        question_destination_scope(destination, web = TRUE)$id,
        if (!web) question_destination_scope(destination, web = FALSE)$id
      )
  )
  list(
    destination = destination,
    missing = missing,
    status = if (!is.null(missing)) {
      "unconfigured"
    } else if (!is.null(record) && !isTRUE(record$enabled)) {
      "off"
    } else if (confirmed || (internal && !web)) {
      "allowed"
    } else {
      "unconfirmed"
    }
  )
}

# A Reader agrees to a provider and to what Ask Rill may send it. Change this
# when Ask Rill can send more, so it asks again. Until version 2 it sent nothing
# from the rest of the Library.
question_destination_scope <- function(destination, web) {
  destination$id <- rill_id(
    "question-scope",
    "2",
    destination$id,
    if (web) "web" else "no-web"
  )
  destination
}

assert_question_destination <- function(store, reader_id, config) {
  state <- question_destination_state(store, reader_id, config)
  if (!identical(state$status, "allowed")) {
    cli::cli_abort(
      "You haven't agreed to send questions to {state$destination$name}.",
      class = "rill_question_destination_unconfirmed"
    )
  }
  invisible(state)
}

set_questions_enabled <- function(store, reader_id, enabled, config) {
  state <- question_destination_state(store, reader_id, config)
  if (enabled && !is.null(state$missing)) {
    cli::cli_abort(
      "Set {.envvar {state$missing}} before sending questions.",
      class = "rill_question_destination_unconfigured"
    )
  }
  save_destination_choice(
    store,
    reader_id,
    "questions",
    enabled,
    question_destination_scope(
      state$destination,
      web = !identical(config$agent_web, FALSE)
    )
  )
  question_destination_state(store, reader_id, config)
}

# The setting Rill needs before it can say where text would go and which policy
# applies there, or NULL.
data_destination_missing_setting <- function(destination) {
  if (!isTRUE(destination$endpoint_ready)) {
    "RILL_AGENT_BASE_URL"
  } else if (
    !identical(destination$kind, "installation") &&
      is.na(destination$policy_url)
  ) {
    "RILL_AGENT_POLICY_URL"
  }
}

save_destination_choice <- function(
  store,
  reader_id,
  purpose,
  enabled,
  destination
) {
  now <- as.POSIXct(Sys.time(), tz = "UTC")
  store_save_data_destination(
    store,
    list(
      reader_id = reader_id,
      purpose = purpose,
      enabled = enabled,
      destination_id = destination$id,
      destination_name = destination$name,
      destination_kind = destination$kind,
      policy_url = destination$policy_url,
      confirmed_at = if (enabled && destination$kind == "external") now,
      updated_at = now
    )
  )
}
