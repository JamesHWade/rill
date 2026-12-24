testthat::test_that("the owner opens Rill from a phone and from the computer", {
  local_tailscale_identity("Reader@example.com")
  app <- rill_app()
  origin <- "https://mac.tail1234.ts.net:7455"
  requests <- list(
    phone = identity_test_served(),
    phone_socket = identity_test_served(origin = origin, upgrade = "websocket"),
    computer = list(host = "127.0.0.1:7455"),
    computer_socket = list(
      host = "localhost:7455",
      origin = "http://localhost:7455",
      upgrade = "websocket"
    ),
    ipv6 = list(host = "[::1]:7455")
  )

  statuses <- vapply(
    requests,
    \(headers) {
      app$httpHandler(identity_test_tailscale_request(headers))$status
    },
    numeric(1)
  )

  testthat::expect_all_equal(unname(statuses), 200)
})

testthat::test_that("everyone else is refused", {
  local_tailscale_identity()
  app <- rill_app()
  requests <- list(
    another_account = identity_test_served(
      `tailscale-user-login` = "friend@example.com"
    ),
    tagged_device_or_funnel = identity_test_served(
      `tailscale-user-login` = NULL
    ),
    underscore_spoof = identity_test_served(
      `tailscale-user-login` = NULL,
      tailscale_user_login = "reader@example.com"
    ),
    local_host_spoof = identity_test_served(
      host = "127.0.0.1",
      `tailscale-user-login` = NULL
    ),
    plain_http = identity_test_served(`x-forwarded-proto` = "http"),
    rebound_name = identity_test_served(host = "evil.example"),
    rebound_loopback = list(host = "evil.example:7455"),
    no_host = list(accept = "*/*")
  )

  responses <- lapply(
    requests,
    \(headers) app$httpHandler(identity_test_tailscale_request(headers))
  )

  testthat::expect_all_equal(
    unname(vapply(responses, `[[`, numeric(1), "status")),
    403
  )
  testthat::expect_match(
    responses$another_account$content,
    "This Rill opens only for its owner's Tailscale account.",
    fixed = TRUE
  )
  testthat::expect_no_match(
    responses$another_account$content,
    "@example.com",
    fixed = TRUE
  )
  testthat::expect_identical(
    app$httpHandler(identity_test_tailscale_request(
      list(host = "127.0.0.1:7455"),
      remote_addr = "192.168.1.20"
    ))$status,
    403L
  )
})

testthat::test_that("another site cannot open a session as the owner", {
  local_tailscale_identity()
  app <- rill_app()
  session_closes <- function(headers) {
    closed <- FALSE
    session <- list(
      request = identity_test_tailscale_request(c(
        headers,
        upgrade = "websocket"
      )),
      close = function() {
        closed <<- TRUE
        invisible(NULL)
      }
    )
    app$serverFuncSource()(list(), list(), session)
    closed
  }

  testthat::expect_all_true(c(
    session_closes(identity_test_served(origin = "https://evil.example")),
    session_closes(identity_test_served(
      origin = "http://mac.tail1234.ts.net:7455"
    )),
    session_closes(identity_test_served(origin = "null")),
    session_closes(identity_test_served()),
    session_closes(list(
      host = "127.0.0.1:7455",
      origin = "https://evil.example"
    ))
  ))
})

testthat::test_that("the Tailscale gate leaves its health check open", {
  local_tailscale_identity()
  app <- rill_app()

  response <- app$httpHandler(identity_test_tailscale_request(
    list(host = "evil.example"),
    path = "/_rill/health"
  ))

  testthat::expect_identical(response$content, "ok\n")
})

testthat::test_that("the Tailscale gate needs an account", {
  local_tailscale_identity(login = " ")
  testthat::expect_error(rill_config(), class = "rill_identity_config_invalid")

  withr::local_envvar(
    RILL_TAILSCALE_LOGIN = "reader@example.com",
    RILL_ACTOR_ID = " "
  )
  testthat::expect_identical(
    rill_config()[c("actor_id", "tailscale_login")],
    list(actor_id = "reader", tailscale_login = "reader@example.com")
  )
})
