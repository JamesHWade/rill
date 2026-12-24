identity_test_request <- function(
  subject = NULL,
  email = NULL,
  display_name = NULL,
  path = "/",
  method = "GET",
  authorization = NULL,
  remote_addr = "127.0.0.1"
) {
  values <- list(
    PATH_INFO = path,
    REQUEST_METHOD = method,
    SCRIPT_NAME = "",
    QUERY_STRING = "",
    SERVER_NAME = "localhost",
    SERVER_PORT = "80",
    HTTP_HOST = "localhost",
    REMOTE_ADDR = remote_addr
  )
  if (!is.null(subject)) {
    values$HTTP_X_FORWARDED_USER <- subject
  }
  if (!is.null(email)) {
    values$HTTP_X_FORWARDED_EMAIL <- email
  }
  if (!is.null(display_name)) {
    values$HTTP_X_FORWARDED_PREFERRED_USERNAME <- display_name
  }
  if (!is.null(authorization)) {
    values$HTTP_AUTHORIZATION <- authorization
  }
  list2env(values, parent = emptyenv())
}

local_proxy_identity <- function(
  subjects = "auth0|reader",
  capture_token = NA_character_
) {
  withr::local_envvar(
    c(
      DATABASE_URL = "",
      RILL_ACTOR_ID = "private-reader",
      RILL_CAPTURE_TOKEN = capture_token,
      RILL_IDENTITY_MODE = "oidc_proxy",
      RILL_ALLOWED_OIDC_SUBJECTS = subjects,
      OAUTH2_PROXY_CLIENT_ID = "test-client",
      OAUTH2_PROXY_OIDC_ISSUER_URL = "https://reader.us.auth0.com/",
      OAUTH2_PROXY_REDIRECT_URL = "https://reader.example/oauth2/callback"
    ),
    .local_envir = parent.frame()
  )
}

local_tailscale_identity <- function(login = "reader@example.com") {
  withr::local_envvar(
    c(
      DATABASE_URL = "",
      RILL_ACTOR_ID = "private-reader",
      RILL_CAPTURE_TOKEN = NA_character_,
      RILL_IDENTITY_MODE = "tailscale",
      RILL_TAILSCALE_LOGIN = login
    ),
    .local_envir = parent.frame()
  )
}

# Headers as Tailscale Serve sends them on. NULL removes one.
identity_test_served <- function(...) {
  utils::modifyList(
    list(
      host = "mac.tail1234.ts.net:7455",
      `tailscale-user-login` = "reader@example.com",
      `x-forwarded-for` = "100.64.0.2",
      `x-forwarded-host` = "mac.tail1234.ts.net:7455",
      `x-forwarded-proto` = "https"
    ),
    list(...)
  )
}

identity_test_tailscale_request <- function(
  headers,
  path = "/",
  remote_addr = "127.0.0.1"
) {
  request <- identity_test_request(path = path, remote_addr = remote_addr)
  request$HEADERS <- unlist(headers)
  # httpuv also exposes every header this way, underscores and all.
  for (name in names(headers)) {
    variable <- paste0("HTTP_", toupper(gsub("-", "_", name)))
    assign(variable, headers[[name]], envir = request)
  }
  request
}

local_auth0_identity <- function(subjects = "auth0|reader") {
  withr::local_envvar(
    c(
      DATABASE_URL = "",
      RILL_ACTOR_ID = "private-reader",
      RILL_IDENTITY_MODE = "auth0",
      RILL_ALLOWED_OIDC_SUBJECTS = subjects,
      AUTH0_DOMAIN = "reader.us.auth0.com",
      AUTH0_CLIENT_ID = "test-client",
      AUTH0_CLIENT_SECRET = "test-secret",
      AUTH0_REDIRECT_URI = "https://reader.example/"
    ),
    .local_envir = parent.frame()
  )
  testthat::local_mocked_bindings(
    identity_auth0_client = \(config) "test-oauth-client",
    .env = parent.frame()
  )
}

identity_test_auth0_token <- function(
  subject,
  email = NULL,
  display_name = NULL
) {
  shinyOAuth::OAuthToken(
    access_token = "test-access-token",
    token_type = "Bearer",
    userinfo = list(
      sub = subject,
      email = email,
      name = display_name
    )
  )
}
