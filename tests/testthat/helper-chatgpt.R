# A stand-in for OpenAI. The browser's redirect still reaches the real listener
# that a sign-in starts on this computer.
local_chatgpt <- function(frame = parent.frame()) {
  withr::local_envvar(
    R_USER_CONFIG_DIR = withr::local_tempdir(.local_envir = frame),
    RILL_SERVICE = NA,
    .local_envir = frame
  )
  openai <- new.env()
  openai$scope <- paste(
    "openid offline_access resource.invoke chatgpt.tokens.use.direct"
  )
  openai$subject <- "account-1"
  openai$expires_in <- 3600
  openai$callback <- list(code = "one-use-code", client_id = "issued-id")
  openai$grants <- list()
  openai$requests <- list()
  openai$visits <- 0L
  key <- openssl::rsa_keygen()
  public <- jsonlite::parse_json(jose::write_jwk(as.list(key)$pubkey))
  public$kid <- "test"

  reply <- function(...) httr2::response_json(body = list(...))
  issue_id_token <- function() {
    jose::jwt_encode_sig(
      jose::jwt_claim(
        iss = "https://auth.openai.com",
        aud = openai$audience %||% "issued-id",
        sub = openai$subject,
        nonce = openai$nonce %||% openai$asked$nonce,
        exp = Sys.time() + 3600
      ),
      key,
      header = list(kid = "test")
    )
  }
  withr::local_options(
    browser = function(url) {
      openai$visits <- openai$visits + 1L
      openai$opened <- url
      openai$asked <- httr2::url_parse(url)$query
      query <- utils::modifyList(
        list(state = openai$asked$state),
        openai$callback
      )
      request <- httr2::request(openai$asked$redirect_uri) |>
        httr2::req_url_query(!!!query) |>
        httr2::req_error(is_error = \(response) FALSE)
      openai$page <- httr2::req_perform_promise(request, mock = NULL)
    },
    rlib_message_verbosity = "quiet",
    .local_envir = frame
  )
  httr2::local_mocked_responses(
    function(req) {
      url <- httr2::req_get_url(req)
      if (identical(url, openai$unreachable)) {
        rlang::abort("Timeout was reached", class = "httr2_failure")
      }
      switch(
        url,
        "https://auth.openai.com/.well-known/openid-configuration" = reply(
          jwks_uri = "https://auth.openai.com/keys",
          revocation_endpoint = "https://auth.openai.com/revoke"
        ),
        "https://auth.openai.com/keys" = reply(keys = list(public)),
        "https://auth.openai.com/api/accounts/oauth/token" = {
          grant <- lapply(httr2::req_get_body(req), as.character)
          openai$grants <- c(openai$grants, list(grant))
          if (!is.null(openai$token_error)) {
            return(openai$token_error)
          }
          if (identical(grant$grant_type, "refresh_token")) {
            return(httr2::response_json(
              body = openai$renewal %||%
                list(
                  access_token = "access-2",
                  refresh_token = "refresh-2",
                  scope = openai$scope,
                  expires_in = 3600
                )
            ))
          }
          reply(
            id_token = issue_id_token(),
            access_token = "access-1",
            refresh_token = "refresh-1",
            scope = openai$scope,
            expires_in = openai$expires_in
          )
        },
        "https://auth.openai.com/revoke" = {
          openai$revoked <- as.character(
            httr2::req_get_body(req)$token
          )
          httr2::response(openai$revoke_status %||% 200L)
        },
        "https://api.openai.com/v1/models" = {
          openai$models_request <- req
          openai$models_error %||%
            reply(
              models = list(
                list(slug = "internal", visibility = "hide"),
                list(
                  slug = "gpt-6.3-astra",
                  display_name = "GPT-6.3 Astra",
                  visibility = "list",
                  context_window = 400000
                )
              )
            )
        },
        "https://api.openai.com/v1/responses" = {
          openai$requests <- c(
            openai$requests,
            list(httr2::req_get_body(req))
          )
          answer <- openai$answers[[length(openai$requests)]]
          if (inherits(answer, "httr2_response")) {
            return(answer)
          }
          stream <- withr::local_tempfile(.local_envir = frame)
          writeLines(answer, stream)
          path <- normalizePath(stream, winslash = "/")
          url <- utils::URLencode(paste0("file:///", sub("^/", "", path)))
          httr2::req_perform_connection(httr2::request(url), mock = NULL)
        },
        stop("Unexpected request: ", url)
      )
    },
    env = frame
  )
  openai
}

chatgpt_event <- function(type, ...) {
  event <- list(type = type, ...)
  paste0("data: ", jsonlite::toJSON(event, auto_unbox = TRUE), "\n")
}

chatgpt_message <- function(text) {
  list(
    type = "message",
    content = list(list(type = "output_text", text = text))
  )
}

chatgpt_tool_call <- function(name, arguments, id) {
  list(
    type = "function_call",
    name = name,
    id = paste0("item-", id),
    call_id = id,
    arguments = as.character(jsonlite::toJSON(arguments, auto_unbox = TRUE))
  )
}

chatgpt_answer <- function(output, status = "completed", ...) {
  text <- if (is.character(output)) output
  if (!is.null(text)) {
    output <- chatgpt_message(text)
  }
  c(
    if (!is.null(text)) {
      chatgpt_event("response.output_text.delta", delta = text)
    },
    chatgpt_event(
      paste0("response.", status),
      response = list(
        status = status,
        output = list(output),
        usage = list(input_tokens = 20, output_tokens = 5),
        ...
      )
    )
  )
}
