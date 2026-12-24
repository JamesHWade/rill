# Tailscale Serve carries HTTPS from the Reader's own devices to Rill's loopback
# port and names the account behind each request. Rill opens for that account
# and for browsers on the computer itself.
identity_tailscale_admits <- function(request, login) {
  if (!identity_proxy_request_is_trusted(request)) {
    return(FALSE)
  }
  # Raw header names matter here. httpuv also turns `Tailscale_User_Login`, which
  # Serve doesn't promise to remove, into HTTP_TAILSCALE_USER_LOGIN.
  headers <- as.list(request$HEADERS)
  host <- tolower(identity_claim_value(headers[["host"]]) %||% "")
  hostname <- gsub("^\\[|\\]$", "", sub(":[0-9]+$", "", host))

  # Serve passes on whatever Host the visitor sent, even 127.0.0.1. It always
  # adds forwarding headers, so those tell its requests from local ones.
  served <- any(grepl("^(x[-_])?forwarded|^tailscale[-_]", names(headers)))
  admitted <- if (served) {
    endsWith(hostname, ".ts.net") &&
      identical(headers[["x-forwarded-proto"]], "https") &&
      identical(
        tolower(headers[["tailscale-user-login"]] %||% ""),
        tolower(login)
      )
  } else {
    hostname %in% c("127.0.0.1", "localhost", "::1")
  }

  # Shiny before 1.16.0 accepts WebSockets from any page. Another site open in
  # the Reader's browser could use one to drive Rill with the Reader's access.
  origin <- headers[["origin"]]
  same_origin <- if (is.null(origin)) {
    !identical(tolower(headers[["upgrade"]] %||% ""), "websocket")
  } else {
    scheme <- if (served) "https://" else "http://"
    identical(tolower(origin), paste0(scheme, host))
  }
  admitted && same_origin
}
