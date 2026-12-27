testthat::test_that("the first sign-in registers this computer as Rill", {
  openai <- local_chatgpt()
  testthat::expect_null(chatgpt_login())

  asked <- openai$asked
  testthat::expect_match(
    openai$opened,
    "^https://auth.openai.com/api/accounts/authorize\\?"
  )
  testthat::expect_identical(asked$client_id, "dynamic_agent_client")
  testthat::expect_identical(asked$agent_name_hint, "Rill")
  testthat::expect_match(
    asked$ext_agent_host_id,
    "^urn:uuid:[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$"
  )
  testthat::expect_match(
    asked$redirect_uri,
    "^http://127.0.0.1:[0-9]+/auth/callback$"
  )
  testthat::expect_identical(asked$resource, "https://api.openai.com/v1")
  testthat::expect_null(asked$id_token_hint)
  testthat::expect_null(asked$prompt)

  grant <- openai$grants[[1]]
  testthat::expect_identical(grant$client_id, "issued-id")
  testthat::expect_identical(grant$code, "one-use-code")
  testthat::expect_identical(
    utils::URLdecode(grant$redirect_uri),
    asked$redirect_uri
  )
  testthat::expect_identical(
    asked$code_challenge,
    jose::base64url_encode(openssl::sha256(charToRaw(grant$code_verifier)))
  )

  testthat::expect_identical(chatgpt_saved_token(), "access-1")
  chatgpt_login()
  testthat::expect_identical(openai$visits, 1L)
})

testthat::test_that("only the owner can read the saved sign-in", {
  testthat::skip_on_os("windows")
  local_chatgpt()
  umask <- Sys.umask("000")
  withr::defer(Sys.umask(umask))
  chatgpt_login()

  testthat::expect_identical(
    format(file.mode(c(dirname(chatgpt_path()), chatgpt_path()))),
    c("700", "600")
  )
  testthat::expect_setequal(
    list.files(dirname(chatgpt_path())),
    c("account.json", "account.json.lock")
  )
})

testthat::test_that("a sign-in is refused when the reply isn't for it", {
  openai <- local_chatgpt()
  refused <- function(problem) {
    error <- testthat::expect_error(
      chatgpt_login(),
      class = "rill_chatgpt_sign_in_failed"
    )
    testthat::expect_match(conditionMessage(error), problem, fixed = TRUE)
    testthat::expect_null(chatgpt_saved_token())
  }

  openai$nonce <- "another-sign-in"
  refused("doesn't belong to this sign-in")
  openai$nonce <- NULL
  openai$audience <- "another-app"
  refused("doesn't belong to this sign-in")
  openai$audience <- NULL
  openai$callback$client_id <- "dynamic_agent_client"
  refused("which registration")
  openai$callback <- list(error = "access_denied")
  refused("turned down in the browser")
})

testthat::test_that("Rill ignores a redirect it didn't ask for", {
  openai <- local_chatgpt()
  openai$callback$state <- "forged"
  wait_for_browser <- chatgpt_wait_for_browser
  testthat::local_mocked_bindings(
    chatgpt_wait_for_browser = \(...) wait_for_browser(..., seconds = 1)
  )
  testthat::expect_error(
    chatgpt_login(),
    "Nobody finished signing in",
    class = "rill_chatgpt_sign_in_failed"
  )
  testthat::expect_length(openai$grants, 0L)
})

testthat::test_that("signing out ends the session and keeps the registration", {
  openai <- local_chatgpt()
  chatgpt_login()
  first <- openai$asked
  chatgpt_logout()

  testthat::expect_identical(openai$revoked, "refresh-1")
  testthat::expect_no_match(
    readLines(chatgpt_path(), warn = FALSE),
    "refresh-1|access-1|id_token"
  )
  testthat::expect_error(chatgpt_models(), class = "rill_chatgpt_signed_out")

  chatgpt_login()
  testthat::expect_identical(openai$asked$client_id, "issued-id")
  testthat::expect_null(openai$asked$agent_name_hint)
  testthat::expect_null(openai$asked$id_token_hint)
  testthat::expect_identical(
    openai$asked$ext_agent_host_id,
    first$ext_agent_host_id
  )
  testthat::expect_identical(identical(openai$asked$state, first$state), FALSE)
})

testthat::test_that("signing out says when OpenAI didn't confirm it", {
  openai <- local_chatgpt()
  chatgpt_login()
  openai$revoke_status <- 400L
  testthat::expect_warning(
    chatgpt_logout(),
    class = "rill_chatgpt_not_revoked"
  )
  testthat::expect_null(chatgpt_saved_token())
})

testthat::test_that("switching accounts means forgetting the first one", {
  openai <- local_chatgpt()
  chatgpt_login()
  chatgpt_logout()
  openai$subject <- "account-2"
  testthat::expect_error(
    chatgpt_login(),
    "chatgpt_logout(forget = TRUE)",
    fixed = TRUE,
    class = "rill_chatgpt_sign_in_failed"
  )
  host <- openai$asked$ext_agent_host_id

  chatgpt_logout(forget = TRUE)
  chatgpt_login()
  testthat::expect_identical(openai$asked$client_id, "dynamic_agent_client")
  testthat::expect_identical(openai$asked$ext_agent_host_id, host)
  testthat::expect_identical(chatgpt_saved_token(), "access-1")
})

testthat::test_that("Rill asks again after someone turned plan use down", {
  openai <- local_chatgpt()
  allowed <- openai$scope
  openai$scope <- "openid profile email"
  testthat::expect_error(
    chatgpt_login(),
    class = "rill_chatgpt_plan_not_allowed"
  )
  testthat::expect_null(chatgpt_saved_token())

  openai$scope <- allowed
  chatgpt_login()
  testthat::expect_identical(openai$asked$client_id, "issued-id")
  testthat::expect_identical(openai$asked$prompt, "consent")
  testthat::expect_match(openai$asked$id_token_hint, "^ey")
  testthat::expect_identical(chatgpt_saved_token(), "access-1")
})

testthat::test_that("Rill renews a sign-in once, before it runs out", {
  openai <- local_chatgpt()
  openai$expires_in <- 30
  chatgpt_login()

  testthat::expect_identical(chatgpt_saved_token(), "access-2")
  testthat::expect_identical(chatgpt_saved_token(), "access-2")
  testthat::expect_length(openai$grants, 2L)
  testthat::expect_identical(openai$grants[[2]]$refresh_token, "refresh-1")
  testthat::expect_identical(openai$grants[[2]]$client_id, "issued-id")
  testthat::expect_identical(chatgpt_read()$session$refresh_token, "refresh-2")
})

testthat::test_that("a renewal keeps whatever OpenAI leaves out", {
  openai <- local_chatgpt()
  openai$expires_in <- 30
  chatgpt_login()
  openai$renewal <- list(access_token = "access-2", expires_in = 3600)

  testthat::expect_identical(chatgpt_saved_token(), "access-2")
  testthat::expect_identical(chatgpt_read()$session$refresh_token, "refresh-1")
})

testthat::test_that("only a refusal ends the sign-in, not a bad moment", {
  openai <- local_chatgpt()
  openai$expires_in <- 30
  chatgpt_login()

  openai$token_error <- httr2::response_json(
    503,
    body = list(detail = "Try {stop('evaluated')} later")
  )
  testthat::expect_error(
    chatgpt_saved_token(),
    "Try {stop('evaluated')} later",
    fixed = TRUE,
    class = "rill_chatgpt_unreachable"
  )
  testthat::expect_identical(chatgpt_read()$session$refresh_token, "refresh-1")

  openai$token_error <- httr2::response_json(
    400,
    body = list(error = list(code = "refresh_token_reused"))
  )
  testthat::expect_null(chatgpt_saved_token())
  testthat::expect_null(chatgpt_read()$session)
  testthat::expect_identical(chatgpt_read()$client_id, "issued-id")
})

testthat::test_that("signing in again works after a disconnect at OpenAI", {
  openai <- local_chatgpt()
  chatgpt_login()
  openai$models_error <- httr2::response_json(
    401,
    body = list(detail = "Disconnected")
  )
  chatgpt_login()
  testthat::expect_identical(openai$visits, 2L)
  testthat::expect_identical(openai$asked$client_id, "issued-id")
})

testthat::test_that("errors never hold a credential", {
  openai <- local_chatgpt()
  openai$expires_in <- 30
  chatgpt_login()
  holds_secret <- function(error) {
    # The trace points at this file, which names the tokens itself.
    error$trace <- NULL
    saved <- rawToChar(serialize(error, NULL, ascii = TRUE))
    grepl("refresh-1|access-1", saved)
  }

  openai$unreachable <- chatgpt_token_url
  unreachable <- testthat::expect_error(
    chatgpt_saved_token(),
    class = "rill_chatgpt_unreachable"
  )
  testthat::expect_identical(holds_secret(unreachable), FALSE)

  writeLines("{\"session\": {\"refresh_token\": \"refresh-1\"", chatgpt_path())
  unreadable <- testthat::expect_error(
    chatgpt_saved_token(),
    class = "rill_chatgpt_unreadable"
  )
  testthat::expect_identical(holds_secret(unreadable), FALSE)
})

testthat::test_that("chatgpt_models() lists what the plan lets Rill use", {
  openai <- local_chatgpt()
  withr::local_envvar(
    OPENAI_BASE_URL = "https://gateway.example/v1",
    OPENAI_API_KEY = "unused"
  )
  chatgpt_login()

  testthat::expect_identical(
    chatgpt_models(),
    data.frame(
      id = "gpt-6.3-astra",
      name = "GPT-6.3 Astra",
      context_window = 400000
    )
  )
  headers <- httr2::req_get_headers(openai$models_request, "reveal")
  testthat::expect_identical(headers$Authorization, "Bearer access-1")
})

testthat::test_that("the Reader learns what to do when a plan fails", {
  withr::local_envvar(RILL_SERVICE = NA)
  explain <- function(reason) {
    agent_run_explanation(list(
      terminal_reason = reason,
      pinned_inputs = list(data_destination = "ChatGPT at api.openai.com")
    ))
  }

  testthat::expect_snapshot({
    explain("provider_error:rill_chatgpt_signed_out")
    explain("agent_error:httr2_http_403")
    explain("agent_error:rill_chatgpt_limit")
    explain("agent_error:rill_chatgpt_unreachable")
    explain("agent_error:rill_chatgpt_failed")
    explain("agent_error:httr2_http_500")
    explain("wall_time_limit")
  })

  withr::local_envvar(
    RILL_SERVICE = "/Users/reader/.rill/library/rill/local/rill"
  )
  testthat::expect_match(
    explain("agent_error:httr2_http_401"),
    "run bash '/Users/reader/.rill/library/rill/local/rill' chatgpt login.",
    fixed = TRUE
  )
})
