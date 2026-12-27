# Sign in with ChatGPT, so Ask Rill and Orientation can use the Reader's own
# plan instead of an API key.
#
# This file and chatgpt-chat.R are adapted from ellmer, by Tomasz Kalinowski and
# the ellmer authors: https://github.com/tidyverse/ellmer/pull/1261 at ffe50bf.
# ellmer is MIT licensed; its notice is in inst/COPYRIGHTS. Remove both files
# once an ellmer release has chat_chatgpt().
#
# OpenAI's rules for this kind of sign-in are at
# https://developers.openai.com/siwc/token-sharing-open-source/sign-in

#' Sign in with ChatGPT
#'
#' @description
#' `chatgpt_login()` opens your browser and asks you to let Rill use your ChatGPT
#' plan. Run it on the computer that runs Rill. Once you're signed in, set
#' `RILL_AGENT_MODEL=chatgpt` to use the plan for Ask Rill and Orientation.
#'
#' `chatgpt_models()` lists the models that your plan lets Rill use.
#'
#' `chatgpt_logout()` ends the sign-in, here and at OpenAI.
#'
#' @details
#' Rill saves the sign-in in `tools::R_user_dir("rill", "config")` and renews it
#' when it needs to. The file isn't encrypted, but only your account on this
#' computer can read it. Running `chatgpt_login()` while the sign-in still works
#' changes nothing.
#'
#' Questions and Orientation count toward your plan. You can see your usage, set a
#' limit for Rill, or disconnect it in
#' [ChatGPT's settings](https://chatgpt.com/settings/usage).
#'
#' @param forget Whether to also forget which account and workspace Rill is
#'   registered with. Use `TRUE` before you sign in to a different one.
#' @returns `chatgpt_login()` and `chatgpt_logout()` return `NULL`, invisibly.
#'   `chatgpt_models()` returns a data frame with the columns `id`, `name`, and
#'   `context_window`.
#' @export
#' @examples
#' \dontrun{
#' chatgpt_login()
#' chatgpt_models()
#' chatgpt_logout()
#' }
chatgpt_login <- function() {
  if (chatgpt_session_works()) {
    cli::cli_inform(c("v" = "Rill is already signed in to ChatGPT."))
    return(invisible(NULL))
  }

  account <- chatgpt_registration()
  provider <- chatgpt_provider_metadata()
  pkce <- httr2::oauth_flow_auth_code_pkce()
  nonce <- chatgpt_random()
  state <- chatgpt_random()
  port <- httpuv::randomPort(host = "127.0.0.1")
  redirect <- sprintf("http://127.0.0.1:%d/auth/callback", port)
  url <- httr2::url_modify(
    chatgpt_authorize_url,
    query = Filter(
      Negate(is.null),
      list(
        response_type = "code",
        client_id = account$client_id %||% chatgpt_first_client_id,
        agent_name_hint = if (is.null(account$client_id)) "Rill",
        ext_agent_host_id = account$host,
        id_token_hint = account$id_token,
        # Someone who turned plan use down last time gets asked again.
        prompt = if (
          !is.null(account$scopes) && !chatgpt_plan_allowed(account$scopes)
        ) {
          "consent"
        },
        redirect_uri = redirect,
        scope = chatgpt_scopes,
        resource = chatgpt_resource,
        state = state,
        nonce = nonce,
        code_challenge = pkce$challenge,
        code_challenge_method = pkce$method
      )
    )
  )
  callback <- chatgpt_wait_for_browser(url, port, state)

  # The first sign-in gives this copy of Rill its own client ID. It must never
  # change after that, or one account's tokens could replace another's.
  client_id <- callback$client_id %||% account$client_id %||% ""
  if (
    client_id %in%
      c("", chatgpt_first_client_id) ||
      !identical(account$client_id %||% client_id, client_id)
  ) {
    chatgpt_abort_sign_in("ChatGPT didn't say which registration this is for.")
  }

  response <- httr2::request(chatgpt_token_url) |>
    httr2::req_body_form(
      grant_type = "authorization_code",
      client_id = client_id,
      code = callback$code,
      code_verifier = pkce$verifier,
      redirect_uri = redirect,
      resource = chatgpt_resource
    ) |>
    chatgpt_perform()
  if (httr2::resp_is_error(response)) {
    chatgpt_abort_sign_in(chatgpt_error_text(response))
  }
  grant <- httr2::resp_body_json(response)
  subject <- chatgpt_verify_identity(grant$id_token, provider, client_id, nonce)

  local_chatgpt_lock()
  saved <- chatgpt_read()
  if (!identical(saved$subject %||% subject, subject)) {
    chatgpt_abort_sign_in(
      "This isn't the ChatGPT account that Rill is registered with.",
      c(
        "i" = "To switch accounts, first run {.code {chatgpt_command('forget')}}."
      )
    )
  }
  saved$client_id <- client_id
  saved$subject <- subject
  saved$id_token <- grant$id_token
  chatgpt_save_grant(saved, grant)
  cli::cli_inform(c(
    "v" = "Rill can use your ChatGPT plan.",
    "i" = "See or limit what it uses at {.url {chatgpt_usage_url}}."
  ))
  invisible(NULL)
}

#' @rdname chatgpt_login
#' @export
chatgpt_logout <- function(forget = FALSE) {
  if (!isTRUE(forget) && !isFALSE(forget)) {
    cli::cli_abort("{.arg forget} must be `TRUE` or `FALSE`.")
  }
  local_chatgpt_lock()
  saved <- chatgpt_read()
  ended <- is.null(saved$session) || chatgpt_revoke(saved)
  saved[c("session", "id_token")] <- NULL
  if (forget) {
    # The host ID names this computer, not the account.
    saved <- saved["host"]
  }
  chatgpt_save(saved)
  if (ended) {
    cli::cli_inform(c("v" = "Rill is signed out of ChatGPT."))
  } else {
    cli::cli_warn(
      c(
        "Rill deleted its ChatGPT sign-in, but OpenAI didn't confirm the end.",
        "i" = "Disconnect Rill at {.url {chatgpt_usage_url}} to be sure."
      ),
      class = "rill_chatgpt_not_revoked"
    )
  }
  invisible(NULL)
}

#' @rdname chatgpt_login
#' @export
chatgpt_models <- function() {
  listed <- chatgpt_request() |>
    httr2::req_url_path_append("models") |>
    httr2::req_perform() |>
    httr2::resp_body_json()
  models <- Filter(\(model) identical(model$visibility, "list"), listed$models)
  data.frame(
    id = vapply(models, \(model) model$slug, character(1)),
    name = vapply(
      models,
      \(model) model$display_name %||% model$slug,
      character(1)
    ),
    context_window = vapply(
      models,
      \(model) as.numeric(model$context_window %||% NA),
      numeric(1)
    )
  )
}

chatgpt_issuer <- "https://auth.openai.com"
chatgpt_authorize_url <- "https://auth.openai.com/api/accounts/authorize"
chatgpt_token_url <- "https://auth.openai.com/api/accounts/oauth/token"
chatgpt_resource <- "https://api.openai.com/v1"
chatgpt_usage_url <- "https://chatgpt.com/settings/usage"
chatgpt_plan_scope <- "chatgpt.tokens.use.direct"
chatgpt_scopes <- paste(
  "openid profile email offline_access resource.invoke",
  chatgpt_plan_scope
)
# Every app asks for its first registration under this shared name.
chatgpt_first_client_id <- "dynamic_agent_client"

chatgpt_plan_allowed <- function(scopes) {
  chatgpt_plan_scope %in% unlist(scopes)
}

chatgpt_random <- function() {
  jose::base64url_encode(openssl::rand_bytes(32))
}

# `problem` can quote OpenAI, so cli must never evaluate what's in it.
chatgpt_abort_sign_in <- function(problem, next_step = character()) {
  cli::cli_abort(
    c("Rill couldn't sign in to ChatGPT.", "x" = "{problem}", next_step),
    class = "rill_chatgpt_sign_in_failed",
    call = NULL
  )
}

# These requests carry one-use codes and tokens in their bodies, and httr2
# attaches the request to any error it raises. Raise Rill's own instead, so a
# saved or printed error can't hold a credential.
chatgpt_perform <- function(request) {
  request <- request |>
    httr2::req_timeout(15) |>
    httr2::req_error(is_error = \(response) FALSE)
  tryCatch(
    httr2::req_perform(request, verbosity = 0),
    httr2_failure = function(error) {
      cli::cli_abort(
        "Rill couldn't reach ChatGPT, or it took too long to reply.",
        class = "rill_chatgpt_unreachable",
        call = NULL
      )
    }
  )
}

chatgpt_provider_metadata <- function() {
  response <- httr2::request(chatgpt_issuer) |>
    httr2::req_url_path("/.well-known/openid-configuration") |>
    chatgpt_perform()
  if (httr2::resp_is_error(response)) {
    chatgpt_abort_sign_in(chatgpt_error_text(response))
  }
  httr2::resp_body_json(response)
}

# Catch the redirect that ends a sign-in in the browser.
chatgpt_wait_for_browser <- function(url, port, state, seconds = 600) {
  callback <- NULL
  reply <- function(status, body) {
    list(
      status = status,
      headers = list(
        "Content-Type" = "text/plain; charset=utf-8",
        "Cache-Control" = "no-store"
      ),
      body = body
    )
  }
  receive <- function(request) {
    if (
      !identical(request$REQUEST_METHOD, "GET") ||
        !identical(request$PATH_INFO, "/auth/callback")
    ) {
      return(reply(404L, "Not found."))
    }
    query <- httr2::url_query_parse(request$QUERY_STRING)
    if (!identical(query$state, state) || anyDuplicated(names(query))) {
      return(reply(400L, "This doesn't match the sign-in Rill started."))
    }
    callback <<- query
    reply(
      200L,
      "Go back to R to see if Rill signed in. You can close this tab."
    )
  }
  server <- httpuv::startServer("127.0.0.1", port, list(call = receive))
  on.exit(httpuv::stopServer(server))
  cli::cli_inform(c(
    "i" = "Choose {.strong Continue with ChatGPT} in your browser.",
    " " = "Press Ctrl+C or Esc here to cancel."
  ))
  utils::browseURL(url)
  deadline <- Sys.time() + seconds
  while (is.null(callback) && Sys.time() < deadline) {
    httpuv::service(250)
  }
  httpuv::service() # Finish sending the page to the browser.
  if (is.null(callback)) {
    chatgpt_abort_sign_in(
      "Nobody finished signing in, so Rill stopped waiting."
    )
  }
  if (identical(callback$error, "access_denied")) {
    chatgpt_abort_sign_in("The request was turned down in the browser.")
  }
  if (!is.null(callback$error) || is.null(callback$code)) {
    chatgpt_abort_sign_in("ChatGPT reported a problem in the browser.")
  }
  callback
}

# Check that OpenAI issued this identity, to this copy of Rill, for this
# sign-in. Returns the account's stable ID.
chatgpt_verify_identity <- function(token, provider, client_id, nonce) {
  if (!store_scalar_string(token)) {
    chatgpt_abort_sign_in("ChatGPT didn't say who signed in.")
  }
  response <- httr2::request(provider$jwks_uri) |> chatgpt_perform()
  if (httr2::resp_is_error(response)) {
    chatgpt_abort_sign_in(chatgpt_error_text(response))
  }
  header <- jose::jwt_split(token)$header
  key <- Filter(
    \(key) identical(key$kid, header$kid) && identical(key$kty, "RSA"),
    httr2::resp_body_json(response)$keys
  )
  if (!identical(header$alg, "RS256") || length(key) != 1L) {
    chatgpt_abort_sign_in("Rill doesn't know the key that signed the reply.")
  }
  claims <- tryCatch(
    jose::jwt_decode_sig(token, jose::read_jwk(key[[1L]])),
    error = \(error) NULL
  )
  if (
    !identical(claims$iss, chatgpt_issuer) ||
      !identical(claims$aud, client_id) ||
      !is.numeric(claims$exp) ||
      claims$exp <= as.numeric(Sys.time()) ||
      !store_scalar_string(claims$sub) ||
      !identical(claims$nonce, nonce)
  ) {
    chatgpt_abort_sign_in("The reply doesn't belong to this sign-in.")
  }
  claims$sub
}

chatgpt_revoke <- function(saved) {
  tryCatch(
    {
      response <- httr2::request(
        chatgpt_provider_metadata()$revocation_endpoint
      ) |>
        httr2::req_body_form(
          token = saved$session$refresh_token,
          token_type_hint = "refresh_token",
          client_id = saved$client_id
        ) |>
        httr2::req_retry(max_tries = 3, retry_on_failure = TRUE) |>
        chatgpt_perform()
      identical(httr2::resp_status(response), 200L)
    },
    rill_chatgpt_unreachable = \(error) FALSE,
    rill_chatgpt_sign_in_failed = \(error) FALSE
  )
}

# Access tokens --------------------------------------------------------------

chatgpt_token <- function() {
  chatgpt_saved_token() %||% chatgpt_abort_signed_out()
}

chatgpt_abort_signed_out <- function() {
  cli::cli_abort(
    c(
      "Rill is signed out of ChatGPT.",
      "i" = "To sign in, run {.code {chatgpt_command()}}."
    ),
    class = "rill_chatgpt_signed_out",
    call = NULL
  )
}

# The Mac service keeps Rill outside R's usual library, so there these go
# through its script.
chatgpt_command <- function(action = c("login", "forget")) {
  action <- match.arg(action)
  service <- Sys.getenv("RILL_SERVICE", unset = "")
  if (nzchar(service)) {
    return(paste("bash", shQuote(service, type = "sh"), "chatgpt", action))
  }
  switch(
    action,
    login = "rill::chatgpt_login()",
    forget = "rill::chatgpt_logout(forget = TRUE)"
  )
}

# Someone can disconnect Rill in ChatGPT's settings, and the saved token still
# looks good until OpenAI refuses it.
chatgpt_session_works <- function() {
  tryCatch(
    {
      chatgpt_models()
      TRUE
    },
    rill_chatgpt_signed_out = \(error) FALSE,
    rill_chatgpt_plan_not_allowed = \(error) FALSE,
    httr2_http_401 = \(error) FALSE
  )
}

# The access token, renewed if it's about to run out, or NULL when signed out.
# Each refresh token works once, and the app and the feed poll are separate
# processes, so hold the lock from reading the file to saving it.
chatgpt_saved_token <- function() {
  if (!file.exists(chatgpt_path())) {
    return(NULL)
  }
  local_chatgpt_lock()
  saved <- chatgpt_read()
  session <- saved$session
  if (is.null(session)) {
    return(NULL)
  }
  if (session$expires > as.numeric(Sys.time()) + 60) {
    return(session$access_token)
  }
  response <- httr2::request(chatgpt_token_url) |>
    httr2::req_body_form(
      grant_type = "refresh_token",
      client_id = saved$client_id,
      refresh_token = session$refresh_token,
      resource = chatgpt_resource
    ) |>
    chatgpt_perform()
  if (!httr2::resp_is_error(response)) {
    return(chatgpt_save_grant(saved, httr2::resp_body_json(response)))
  }
  # Only these mean that the sign-in is over. Anything else may pass.
  if (chatgpt_error_code(response) %in% chatgpt_ended_codes) {
    saved$session <- NULL
    chatgpt_save(saved)
    return(NULL)
  }
  cli::cli_abort(
    c(
      "Rill couldn't renew its ChatGPT sign-in.",
      "x" = "{chatgpt_error_text(response)}"
    ),
    class = "rill_chatgpt_unreachable",
    call = NULL
  )
}

# https://developers.openai.com/siwc/token-sharing-open-source/errors-and-recovery
chatgpt_ended_codes <- c(
  "invalid_grant",
  "invalid_refresh_token",
  "token_expired",
  "refresh_token_expired",
  "refresh_token_invalidated",
  "refresh_token_reused"
)

# Save what OpenAI granted and return the access token. A renewal can leave out
# whatever hasn't changed.
chatgpt_save_grant <- function(saved, grant) {
  if (store_scalar_string(grant$scope)) {
    saved$scopes <- as.list(strsplit(grant$scope, " +")[[1L]])
  }
  if (!chatgpt_plan_allowed(saved$scopes)) {
    saved$session <- NULL
    saved$scopes <- saved$scopes %||% list()
    chatgpt_save(saved)
    cli::cli_abort(
      c(
        "Rill is signed in, but it can't use your ChatGPT plan.",
        "i" = paste(
          "Run {.code {chatgpt_command()}} again and allow Rill to use",
          "your plan, or set {.envvar RILL_AGENT_MODEL} to a provider that",
          "takes an API key."
        )
      ),
      class = "rill_chatgpt_plan_not_allowed",
      call = NULL
    )
  }
  refresh_token <- grant$refresh_token %||% saved$session$refresh_token
  if (
    !store_scalar_string(grant$access_token) ||
      !store_scalar_string(refresh_token) ||
      !is.numeric(grant$expires_in)
  ) {
    chatgpt_abort_sign_in("ChatGPT's reply had no usable token.")
  }
  saved$session <- list(
    access_token = grant$access_token,
    refresh_token = refresh_token,
    expires = as.numeric(Sys.time()) + grant$expires_in
  )
  chatgpt_save(saved)
  grant$access_token
}

# OpenAI reports a problem in one of three shapes.
chatgpt_error <- function(response) {
  if (!identical(httr2::resp_content_type(response), "application/json")) {
    return(list())
  }
  body <- tryCatch(httr2::resp_body_json(response), error = \(error) NULL)
  if (!is.list(body)) {
    return(list())
  }
  if (is.list(body$error)) {
    return(body$error)
  }
  list(
    code = body$error,
    message = body$error_description %||% body$detail
  )
}

chatgpt_error_code <- function(response) {
  code <- chatgpt_error(response)$code
  if (store_scalar_string(code)) code else ""
}

chatgpt_error_text <- function(response) {
  chatgpt_error_message(
    chatgpt_error(response),
    paste0("OpenAI replied with HTTP ", httr2::resp_status(response), ".")
  )
}

chatgpt_error_message <- function(error, otherwise) {
  message <- if (store_scalar_string(error$message)) {
    error$message
  } else {
    otherwise
  }
  if (identical(error$code, "subscription_sharing_usage_limit_exceeded")) {
    message <- paste0(
      sub("[.]?$", ".", message),
      " See your usage at ",
      chatgpt_usage_url,
      "."
    )
  }
  message
}

# Why a run on a plan failed, for the Reader. A plan has no API key to check, and
# its limits are the Reader's own.
chatgpt_explanation <- function(error_class) {
  switch(
    error_class,
    httr2_http_401 = ,
    rill_chatgpt_plan_not_allowed = ,
    rill_chatgpt_signed_out = paste0(
      "Rill isn't signed in to ChatGPT. On the computer that runs Rill, run ",
      chatgpt_command(),
      "."
    ),
    httr2_http_403 = paste(
      "ChatGPT turned Rill down. Your plan or workspace may not allow this",
      "model, or may not let other apps use it."
    ),
    httr2_http_429 = ,
    rill_chatgpt_limit = paste(
      "ChatGPT says Rill has reached a limit on your plan. See your usage at",
      "chatgpt.com/settings/usage, or try again later."
    ),
    rill_chatgpt_unreachable = paste(
      "Rill couldn't reach ChatGPT, or it took too long to reply."
    ),
    rill_chatgpt_failed = paste(
      "ChatGPT stopped before it finished. Try again in a minute."
    )
  )
}

# The saved sign-in ----------------------------------------------------------

chatgpt_path <- function() {
  file.path(tools::R_user_dir("rill", "config"), "chatgpt", "account.json")
}

# OpenAI asks each computer for an ID that stays the same and says nothing about
# who owns it.
chatgpt_registration <- function() {
  local_chatgpt_lock()
  saved <- chatgpt_read()
  if (is.null(saved$host)) {
    saved$host <- paste0("urn:uuid:", chatgpt_uuid())
    chatgpt_save(saved)
  }
  saved
}

chatgpt_uuid <- function() {
  bytes <- as.integer(openssl::rand_bytes(16))
  bytes[[7L]] <- bitwOr(bitwAnd(bytes[[7L]], 0x0fL), 0x40L)
  bytes[[9L]] <- bitwOr(bitwAnd(bytes[[9L]], 0x3fL), 0x80L)
  hex <- paste(sprintf("%02x", bytes), collapse = "")
  sub("^(.{8})(.{4})(.{4})(.{4})(.{12})$", "\\1-\\2-\\3-\\4-\\5", hex)
}

# Lock a file beside the saved one, because each save replaces that one. A
# process that dies lets go of its lock.
local_chatgpt_lock <- function(frame = parent.frame()) {
  path <- chatgpt_path()
  dir.create(
    dirname(path),
    showWarnings = FALSE,
    recursive = TRUE,
    mode = "0700"
  )
  lock <- filelock::lock(paste0(path, ".lock"), timeout = 20000)
  if (is.null(lock)) {
    cli::cli_abort(
      "Another copy of Rill is still renewing the ChatGPT sign-in.",
      class = "rill_chatgpt_unreachable",
      call = NULL
    )
  }
  withr::defer(filelock::unlock(lock), envir = frame)
}

chatgpt_read <- function() {
  path <- chatgpt_path()
  if (!file.exists(path)) {
    return(list())
  }
  # The parser quotes what it can't read, which here could be a token.
  tryCatch(
    jsonlite::read_json(path),
    error = function(error) {
      cli::cli_abort(
        c(
          "Rill can't read its saved ChatGPT sign-in.",
          "i" = "Delete {.file {path}}, then run {.code {chatgpt_command()}}."
        ),
        class = "rill_chatgpt_unreadable",
        call = NULL
      )
    }
  )
}

chatgpt_save <- function(saved) {
  path <- chatgpt_path()
  partial <- tempfile("account-", tmpdir = dirname(path))
  on.exit(unlink(partial))
  # Close the empty file to everyone else before anything goes in it.
  if (!file.create(partial) || !Sys.chmod(partial, "0600", use_umask = FALSE)) {
    cli::cli_abort(
      "Rill couldn't make a private file for its ChatGPT sign-in.",
      class = "rill_chatgpt_not_saved"
    )
  }
  jsonlite::write_json(saved, partial, auto_unbox = TRUE)
  if (!file.rename(partial, path)) {
    cli::cli_abort(
      "Rill couldn't save its ChatGPT sign-in.",
      class = "rill_chatgpt_not_saved"
    )
  }
  invisible(NULL)
}
