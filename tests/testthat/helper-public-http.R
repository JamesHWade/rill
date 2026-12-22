# Answers requests without a network. Every name leads to a public address
# unless `addresses` says otherwise.
local_web <- function(
  respond,
  addresses = \(host) "93.184.216.34",
  .env = parent.frame()
) {
  testthat::local_mocked_bindings(resolve_host = addresses, .env = .env)
  httr2::local_mocked_responses(respond, env = .env)
}

redirect <- function(request, location, status = 301L) {
  httr2::response(status, request$url, headers = list(Location = location))
}
