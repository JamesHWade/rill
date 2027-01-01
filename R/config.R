`%||%` <- function(x, y) {
  missing <- is.null(x) || length(x) == 0L || all(is.na(x))
  blank <- is.character(x) && length(x) == 1L && !is.na(x) && !nzchar(x)
  if (missing || blank) y else x
}

rill_session_poll_interval_ms <- 5000L

env_flag <- function(name, default = FALSE) {
  value <- tolower(Sys.getenv(name, unset = as.character(default)))
  value %in% c("1", "true", "yes", "on")
}

env_positive_integer <- function(name, default) {
  value <- Sys.getenv(name, unset = as.character(default))
  parsed <- suppressWarnings(as.numeric(value))
  if (
    length(parsed) != 1L ||
      is.na(parsed) ||
      !is.finite(parsed) ||
      parsed < 1 ||
      parsed != floor(parsed) ||
      parsed > .Machine$integer.max
  ) {
    cli::cli_abort(
      "{.envvar {name}} must be a positive whole number.",
      class = "rill_config_invalid"
    )
  }
  as.integer(parsed)
}

normalize_defuddle_backend <- function(value) {
  value <- tolower(trimws(value %||% "hosted"))
  if (length(value) != 1L || is.na(value) || !value %in% c("hosted", "local")) {
    cli::cli_abort(c(
      "Invalid Defuddle backend {.val {value}}.",
      "i" = "Set {.envvar DEFUDDLE_BACKEND} to {.val hosted} or {.val local}."
    ))
  }
  value
}

normalize_identity_mode <- function(value) {
  value <- tolower(trimws(value %||% "local"))
  if (
    length(value) != 1L ||
      is.na(value) ||
      !value %in% c("local", "tailscale", "oidc_proxy", "auth0")
  ) {
    cli::cli_abort(
      c(
        "Invalid Reader identity mode {.val {value}}.",
        "i" = paste(
          "Set {.envvar RILL_IDENTITY_MODE} to {.val local},",
          "{.val tailscale}, {.val oidc_proxy}, or {.val auth0}."
        )
      ),
      class = "rill_identity_config_invalid"
    )
  }
  value
}

normalize_auth0_domain <- function(value) {
  value <- trimws(value %||% "")
  if (!nzchar(value)) {
    return("")
  }
  parsed <- tryCatch(
    httr2::url_parse(
      if (grepl("^https://", value, ignore.case = TRUE)) {
        value
      } else {
        paste0("https://", value)
      }
    ),
    error = \(error) NULL
  )
  if (
    is.null(parsed) ||
      !identical(tolower(parsed$scheme %||% ""), "https") ||
      !nzchar(parsed$hostname %||% "") ||
      nzchar(parsed$username %||% "") ||
      nzchar(parsed$password %||% "") ||
      nzchar(parsed$port %||% "") ||
      !(parsed$path %||% "") %in% c("", "/") ||
      length(parsed$query %||% list()) ||
      nzchar(parsed$fragment %||% "")
  ) {
    cli::cli_abort(
      paste(
        "{.envvar AUTH0_DOMAIN} must be an HTTPS Auth0 hostname without",
        "credentials, a port, path, query, or fragment."
      ),
      class = "rill_identity_config_invalid"
    )
  }
  tolower(parsed$hostname)
}

normalize_auth0_redirect_uri <- function(value) {
  value <- trimws(value %||% "")
  if (!nzchar(value)) {
    return("")
  }
  parsed <- tryCatch(
    httr2::url_parse(value),
    error = \(error) NULL
  )
  scheme <- if (is.null(parsed)) "" else tolower(parsed$scheme %||% "")
  hostname <- if (is.null(parsed)) "" else tolower(parsed$hostname %||% "")
  local_http <- identical(scheme, "http") &&
    hostname %in% c("127.0.0.1", "localhost", "::1")
  if (
    is.null(parsed) ||
      (!identical(scheme, "https") && !local_http) ||
      !nzchar(hostname) ||
      nzchar(parsed$username %||% "") ||
      nzchar(parsed$password %||% "") ||
      length(parsed$query %||% list()) ||
      nzchar(parsed$fragment %||% "")
  ) {
    cli::cli_abort(
      paste(
        "{.envvar AUTH0_REDIRECT_URI} must be a complete HTTPS URL without",
        "credentials, a query, or a fragment. Loopback HTTP is permitted",
        "for local development."
      ),
      class = "rill_identity_config_invalid"
    )
  }
  httr2::url_build(parsed)
}

parse_oidc_subjects <- function(value) {
  values <- trimws(strsplit(value %||% "", ",", fixed = TRUE)[[1L]])
  unique(values[nzchar(values)])
}

normalize_oidc_issuer <- function(value) {
  value <- trimws(value %||% "")
  if (!nzchar(value)) {
    return("")
  }
  parsed <- tryCatch(
    httr2::url_parse(value),
    error = \(error) NULL
  )
  if (
    is.null(parsed) ||
      !identical(tolower(parsed$scheme %||% ""), "https") ||
      !nzchar(parsed$hostname %||% "") ||
      nzchar(parsed$username %||% "") ||
      nzchar(parsed$password %||% "") ||
      length(parsed$query %||% list()) ||
      nzchar(parsed$fragment %||% "")
  ) {
    cli::cli_abort(
      paste(
        "{.envvar OAUTH2_PROXY_OIDC_ISSUER_URL} must be a complete HTTPS URL",
        "without credentials, a query, or a fragment."
      ),
      class = "rill_identity_config_invalid"
    )
  }
  httr2::url_build(parsed)
}

normalize_oidc_logout_redirect_url <- function(value) {
  value <- trimws(value %||% "")
  if (!nzchar(value)) {
    return("")
  }
  parsed <- tryCatch(
    httr2::url_parse(value),
    error = \(error) NULL
  )
  scheme <- tolower(parsed$scheme %||% "")
  hostname <- tolower(parsed$hostname %||% "")
  local_http <- identical(scheme, "http") &&
    hostname %in% c("127.0.0.1", "localhost", "::1")
  if (
    is.null(parsed) ||
      (!identical(scheme, "https") && !local_http) ||
      !nzchar(hostname) ||
      nzchar(parsed$username %||% "") ||
      nzchar(parsed$password %||% "") ||
      length(parsed$query %||% list()) ||
      nzchar(parsed$fragment %||% "")
  ) {
    cli::cli_abort(
      paste(
        "{.envvar OAUTH2_PROXY_REDIRECT_URL} must be a complete HTTPS URL",
        "without credentials, a query, or a fragment. Loopback HTTP is",
        "permitted for local development."
      ),
      class = "rill_identity_config_invalid"
    )
  }
  parsed$path <- "/"
  httr2::url_build(parsed)
}

# Named in full, because a provider alone means whatever model the installed
# ellmer prefers. ellmer must know its price, or runs lose their cost limit.
rill_default_agent_model <- function() {
  "openai/gpt-6.1-terra"
}

# Orientation decides what the Reader sees first, so on a ChatGPT plan it uses
# the plan's strongest model. An API key pays by the token, so there it shares
# the Ask Rill model. One provider serves both: the Reader agrees to a
# destination and its policy, not to a model.
rill_orientation_model <- function(agent_model, configured = "") {
  configured <- trimws(configured %||% "")
  provider <- rill_agent_provider(agent_model)
  if (!nzchar(configured)) {
    return(
      if (identical(provider, "chatgpt")) {
        "chatgpt/gpt-6.3-astra"
      } else {
        agent_model
      }
    )
  }
  if (!identical(rill_agent_provider(configured), provider)) {
    cli::cli_abort(
      c(
        paste(
          "{.envvar RILL_ORIENTATION_MODEL} must use the same provider as",
          "{.envvar RILL_AGENT_MODEL}."
        ),
        "i" = "Use a model from {.val {provider}}, or unset it."
      ),
      class = "rill_orientation_model_invalid"
    )
  }
  configured
}

# OpenAI offers plan use to people who run an app for themselves. On a shared
# server, every Reader's questions would also spend the owner's plan.
assert_chatgpt_plan_is_personal <- function(agent_model, identity_mode) {
  if (
    identical(rill_agent_provider(agent_model), "chatgpt") &&
      !identity_mode %in% c("local", "tailscale")
  ) {
    cli::cli_abort(
      c(
        "Rill uses a ChatGPT plan only for a Reader on their own computer.",
        "i" = paste(
          "Set {.envvar RILL_AGENT_MODEL} to a provider that takes an API key",
          "on a hosted app."
        )
      ),
      class = "rill_chatgpt_config_invalid"
    )
  }
}

rill_config <- function() {
  if (env_flag("OTEL_INSTRUMENTATION_GENAI_CAPTURE_MESSAGE_CONTENT", FALSE)) {
    cli::cli_abort(
      c(
        "Rill does not permit content-bearing generative AI telemetry.",
        "i" = paste(
          "Unset {.envvar OTEL_INSTRUMENTATION_GENAI_CAPTURE_MESSAGE_CONTENT}",
          "or set it to {.val false}."
        )
      ),
      class = "rill_unsafe_telemetry_config"
    )
  }

  database_url <- trimws(Sys.getenv("DATABASE_URL", unset = ""))
  agent_model <- trimws(Sys.getenv("RILL_AGENT_MODEL", unset = ""))
  if (!nzchar(agent_model)) {
    agent_model <- rill_default_agent_model()
  }
  agent_provider <- rill_agent_provider(agent_model)
  agent_base_url <- trimws(Sys.getenv("RILL_AGENT_BASE_URL", unset = ""))
  if (!nzchar(agent_base_url)) {
    agent_base_url <- switch(
      agent_provider,
      openai = trimws(Sys.getenv("OPENAI_BASE_URL", unset = "")),
      azure_openai = trimws(Sys.getenv("AZURE_OPENAI_ENDPOINT", unset = "")),
      ollama = trimws(Sys.getenv("OLLAMA_BASE_URL", unset = "")),
      ""
    )
  }
  if (nzchar(agent_base_url)) {
    agent_base_url <- rill_agent_base_url(agent_model, agent_base_url)
  }
  agent_policy_url <- trimws(Sys.getenv(
    "RILL_AGENT_POLICY_URL",
    unset = ""
  ))
  if (nzchar(agent_policy_url)) {
    agent_policy_url <- rill_agent_http_url(
      agent_policy_url,
      "RILL_AGENT_POLICY_URL"
    )
  }
  identity_mode <- normalize_identity_mode(Sys.getenv(
    "RILL_IDENTITY_MODE",
    unset = "local"
  ))
  assert_chatgpt_plan_is_personal(agent_model, identity_mode)
  oidc_issuer <- normalize_oidc_issuer(Sys.getenv(
    "OAUTH2_PROXY_OIDC_ISSUER_URL",
    unset = ""
  ))
  oidc_client_id <- trimws(Sys.getenv(
    "OAUTH2_PROXY_CLIENT_ID",
    unset = ""
  ))
  oidc_logout_redirect_url <- normalize_oidc_logout_redirect_url(Sys.getenv(
    "OAUTH2_PROXY_REDIRECT_URL",
    unset = ""
  ))
  allowed_oidc_subjects <- parse_oidc_subjects(Sys.getenv(
    "RILL_ALLOWED_OIDC_SUBJECTS",
    unset = ""
  ))
  auth0_domain <- normalize_auth0_domain(Sys.getenv(
    "AUTH0_DOMAIN",
    unset = ""
  ))
  auth0_client_id <- trimws(Sys.getenv("AUTH0_CLIENT_ID", unset = ""))
  auth0_client_secret <- trimws(Sys.getenv(
    "AUTH0_CLIENT_SECRET",
    unset = ""
  ))
  auth0_redirect_uri <- normalize_auth0_redirect_uri(Sys.getenv(
    "AUTH0_REDIRECT_URI",
    unset = ""
  ))
  if (identical(identity_mode, "auth0") && nzchar(auth0_domain)) {
    oidc_issuer <- paste0("https://", auth0_domain, "/")
  }
  actor_id <- Sys.getenv("RILL_ACTOR_ID", unset = "reader")
  # A blank setting must mean the default Reader, or it opens a second, empty
  # Library. Other local values stay exactly as set, because existing
  # Libraries are stored under them.
  if (identity_mode %in% c("local", "tailscale") && !nzchar(trimws(actor_id))) {
    actor_id <- "reader"
  }
  tailscale_login <- trimws(Sys.getenv("RILL_TAILSCALE_LOGIN", unset = ""))
  if (identical(identity_mode, "tailscale") && !nzchar(tailscale_login)) {
    cli::cli_abort(
      c(
        "The Tailscale identity gate is incomplete.",
        "i" = paste(
          "Set {.envvar RILL_TAILSCALE_LOGIN} to the account that",
          "{.code tailscale status} shows for your own devices."
        )
      ),
      class = "rill_identity_config_invalid"
    )
  }
  if (
    identical(identity_mode, "oidc_proxy") &&
      (!nzchar(trimws(actor_id)) ||
        !nzchar(oidc_issuer) ||
        !nzchar(oidc_client_id) ||
        !nzchar(oidc_logout_redirect_url) ||
        !length(allowed_oidc_subjects))
  ) {
    cli::cli_abort(
      c(
        "The OIDC proxy identity gate is incomplete.",
        "i" = paste(
          "Set {.envvar RILL_ACTOR_ID},",
          "{.envvar OAUTH2_PROXY_CLIENT_ID},",
          "{.envvar OAUTH2_PROXY_OIDC_ISSUER_URL},",
          "{.envvar OAUTH2_PROXY_REDIRECT_URL}, and",
          "{.envvar RILL_ALLOWED_OIDC_SUBJECTS}."
        )
      ),
      class = "rill_identity_config_invalid"
    )
  }
  if (
    identical(identity_mode, "auth0") &&
      (!nzchar(trimws(actor_id)) ||
        !nzchar(auth0_domain) ||
        !nzchar(auth0_client_id) ||
        !nzchar(auth0_client_secret) ||
        !nzchar(auth0_redirect_uri) ||
        !length(allowed_oidc_subjects))
  ) {
    cli::cli_abort(
      c(
        "The in-app Auth0 identity gate is incomplete.",
        "i" = paste(
          "Set {.envvar RILL_ACTOR_ID},",
          "{.envvar RILL_ALLOWED_OIDC_SUBJECTS},",
          "{.envvar AUTH0_DOMAIN}, {.envvar AUTH0_CLIENT_ID},",
          "{.envvar AUTH0_CLIENT_SECRET}, and",
          "{.envvar AUTH0_REDIRECT_URI}."
        )
      ),
      class = "rill_identity_config_invalid"
    )
  }
  if (identity_mode %in% c("oidc_proxy", "auth0")) {
    actor_id <- trimws(actor_id)
  }

  list(
    app_name = "Rill",
    app_env = Sys.getenv("RILL_ENV", unset = "development"),
    actor_id = actor_id,
    identity_mode = identity_mode,
    usage_dir = Sys.getenv("RILL_USAGE_DIR"),
    tailscale_login = tailscale_login,
    oidc_client_id = oidc_client_id,
    oidc_issuer = oidc_issuer,
    oidc_logout_redirect_url = oidc_logout_redirect_url,
    allowed_oidc_subjects = allowed_oidc_subjects,
    auth0_domain = auth0_domain,
    auth0_client_id = auth0_client_id,
    auth0_client_secret = auth0_client_secret,
    auth0_redirect_uri = auth0_redirect_uri,
    database_url = database_url,
    demo_mode = identical(database_url, ""),
    reader_memory_enabled = env_flag("RILL_READER_MEMORY_ENABLED", FALSE),
    defuddle_backend = normalize_defuddle_backend(Sys.getenv(
      "DEFUDDLE_BACKEND",
      unset = "hosted"
    )),
    agent_model = agent_model,
    orientation_model = rill_orientation_model(
      agent_model,
      Sys.getenv("RILL_ORIENTATION_MODEL", unset = "")
    ),
    agent_base_url = agent_base_url,
    agent_policy_url = agent_policy_url,
    agent_web = env_flag("RILL_AGENT_WEB", TRUE),
    defuddle_api_key = trimws(Sys.getenv("DEFUDDLE_API_KEY", unset = "")),
    defuddle_base_url = Sys.getenv(
      "DEFUDDLE_BASE_URL",
      unset = "https://defuddle.md"
    ),
    capture_token = Sys.getenv("RILL_CAPTURE_TOKEN", unset = ""),
    poll_interval_minutes = env_positive_integer(
      "RILL_POLL_INTERVAL_MINUTES",
      60L
    ),
    poll_failure_threshold = env_positive_integer(
      "RILL_POLL_FAILURE_THRESHOLD",
      5L
    ),
    orientation_enabled = env_flag("RILL_ORIENTATION_ENABLED", FALSE),
    run_records = run_records_config(identity_mode),
    notes_dir = notes_dir_config(identity_mode),
    telemetry_enabled = nzchar(Sys.getenv(
      "OTEL_EXPORTER_OTLP_ENDPOINT",
      unset = ""
    )),
    refresh_on_start = env_flag("RILL_REFRESH_ON_START", FALSE),
    # Only the Mac service sets this, and it restarts Rill whenever it stops.
    always_on = nzchar(Sys.getenv("RILL_SERVICE", unset = ""))
  )
}

rill_id <- function(...) {
  digest::digest(paste(..., sep = "\u241f"), algo = "sha256", serialize = FALSE)
}

rill_package_file <- function(...) {
  system.file(..., package = "rill", mustWork = TRUE)
}

rill_user_agent <- function() {
  version <- as.character(utils::packageVersion("rill"))
  paste0("rill/", version, " (+personal feed reader)")
}

utc_now <- function() {
  format(Sys.time(), tz = "UTC", usetz = TRUE)
}
