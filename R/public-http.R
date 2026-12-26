# Feeds and their authors choose the addresses Rill fetches, so every connection
# goes to a public address that was looked up and checked beforehand.
validate_public_http_url <- function(url) {
  if (!is.character(url) || length(url) != 1L || is.na(url)) {
    cli::cli_abort(
      "{.arg url} must be a single string.",
      class = "rill_url_invalid"
    )
  }

  parsed <- tryCatch(
    httr2::url_parse(trimws(url)),
    error = function(error) NULL
  )
  if (is.null(parsed)) {
    cli::cli_abort(
      "{.arg url} must be a complete {.code http://} or {.code https://} URL.",
      class = "rill_url_invalid"
    )
  }
  host <- parsed$hostname %||% ""
  idn <- international_host(host)
  if (idn) {
    host <- ascii_host(host)
  }
  host <- tolower(host)
  scheme <- tolower(parsed$scheme %||% "")

  if (!scheme %in% c("http", "https") || !nzchar(host)) {
    cli::cli_abort(
      "{.arg url} must be a complete {.code http://} or {.code https://} URL.",
      class = "rill_url_invalid"
    )
  }

  # curl resolves every `*.localhost` name to loopback and accepts numeric
  # hosts such as `2130706433` or `0x7f.1`, so numeric hosts must be canonical
  # public IPv4 addresses. IPv6 literals are refused outright.
  numeric_host <- grepl(
    "^(0x[0-9a-f]*|[0-9]+)([.](0x[0-9a-f]*|[0-9]+)){0,3}[.]?$",
    host
  )
  blocked <- host %in%
    c("localhost", "localhost.localdomain") ||
    grepl("(^|\\.)(local|localhost)\\.?$", host) ||
    grepl(":|^\\[", host) ||
    (numeric_host && !public_ipv4(host))

  if (blocked) {
    cli::cli_abort(
      "{.arg url} must not refer to a private or local network.",
      class = "rill_url_invalid"
    )
  }
  if (idn) {
    # Rebuilding from decoded path/query fields would change escaped separators.
    return(curl::curl_modify_url(trimws(url), host = host))
  }
  httr2::url_build(parsed)
}

international_host <- function(host) {
  grepl("[^[:ascii:]]|(^|\\.)xn--", host, ignore.case = TRUE, perl = TRUE)
}

# Give the IDNA implementation only the host that curl will connect to.
# adaR's hostname getter decodes Punycode. Its href carries the ASCII spelling.
ascii_host <- function(host) {
  url <- paste0("https://", host, "/")
  href <- adaR::ada_get_href(url, decode = FALSE)
  valid <- !is.na(href) && grepl("^https://[a-z0-9.-]+/$", href)
  if (valid) {
    ascii <- sub("^https://(.+)/$", "\\1", href)
    labels <- strsplit(ascii, ".", fixed = TRUE)[[1L]]
    # Invalid A-labels may be returned unchanged by a URL parser.
    decoded <- adaR::ada_get_hostname(href)
    valid <- nchar(ascii) <= 253L &&
      !endsWith(ascii, ".") &&
      all(grepl("^[a-z0-9]([a-z0-9-]{0,61}[a-z0-9])?$", labels)) &&
      !is.na(decoded) &&
      !grepl("(^|\\.)xn--", decoded, ignore.case = TRUE)
  }
  if (!valid) {
    cli::cli_abort(
      "This internationalized host name is invalid.",
      class = "rill_url_invalid"
    )
  }
  ascii
}

# xml2 can't resolve a Unicode authority. Resolve it before discovery or a
# redirect, then let the usual destination checks run on every new request.
public_absolute_url <- function(url, base) {
  vapply(
    url,
    function(value) {
      if (is.na(value) || !grepl("[^[:ascii:]]", value, perl = TRUE)) {
        return(xml2::url_absolute(value, base))
      }
      tryCatch(
        {
          target <- curl::curl_parse_url(
            value,
            baseurl = base,
            decode = FALSE,
            params = FALSE
          )
          if (international_host(target$host)) {
            curl::curl_modify_url(target$url, host = ascii_host(target$host))
          } else {
            target$url
          }
        },
        error = \(error) NA_character_
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

public_ipv4 <- function(address) {
  if (!is.character(address) || length(address) != 1L || is.na(address)) {
    return(FALSE)
  }
  if (!grepl("^[0-9]+[.][0-9]+[.][0-9]+[.][0-9]+$", address)) {
    return(FALSE)
  }
  parts <- suppressWarnings(as.integer(strsplit(address, ".", fixed = TRUE)[[
    1L
  ]]))
  if (
    anyNA(parts) ||
      any(parts > 255L) ||
      !identical(paste(parts, collapse = "."), address)
  ) {
    return(FALSE)
  }
  first <- parts[[1L]]
  second <- parts[[2L]]
  !(first %in%
    c(0L, 10L, 127L) ||
    first >= 224L ||
    (first == 100L && second >= 64L && second <= 127L) ||
    (first == 169L && second == 254L) ||
    (first == 172L && second >= 16L && second <= 31L) ||
    (first == 192L &&
      (second == 168L ||
        (second == 0L && parts[[3L]] %in% c(0L, 2L)))) ||
    (first == 198L &&
      (second %in% c(18L, 19L) || (second == 51L && parts[[3L]] == 100L))) ||
    (first == 203L && second == 0L && parts[[3L]] == 113L))
}

resolve_host <- function(host) {
  curl::nslookup(host, ipv4_only = TRUE, multiple = TRUE)
}

public_destination <- function(url) {
  url <- validate_public_http_url(url)
  parsed <- httr2::url_parse(url)
  host <- tolower(parsed$hostname)
  # curl looks up any other spelling itself and would ignore the pinned address.
  if (!grepl("^[a-z0-9_]([a-z0-9._-]*[a-z0-9])?$", host)) {
    cli::cli_abort(
      "{.val {host}} is not a host name Rill can look up.",
      class = "rill_url_invalid"
    )
  }
  addresses <- resolve_host(host)
  if (
    !length(addresses) ||
      !all(vapply(addresses, public_ipv4, logical(1)))
  ) {
    cli::cli_abort(
      "{.val {host}} must not refer to a private or local network.",
      class = "rill_url_invalid"
    )
  }
  port <- parsed$port %||%
    if (identical(parsed$scheme, "https")) "443" else "80"
  list(
    url = url,
    port = as.character(port),
    resolve = paste(host, port, paste(addresses, collapse = ","), sep = ":")
  )
}

# A proxy would look the host up again, so pinned connections never use one.
pinned_connection_options <- function(destination) {
  list(
    resolve = destination$resolve,
    ipresolve = 1L,
    proxy = "",
    noproxy = "*",
    followlocation = FALSE
  )
}

public_request <- function(url, headers, max_bytes) {
  destination <- public_destination(url)
  httr2::request(destination$url) |>
    httr2::req_user_agent(rill_user_agent()) |>
    httr2::req_headers(!!!headers) |>
    httr2::req_timeout(20) |>
    httr2::req_options(
      !!!pinned_connection_options(destination),
      maxfilesize = max_bytes
    ) |>
    # Requests made together ignore `max_tries`, so a site that kept asking for
    # a retry would be asked forever. perform_public() retries once instead.
    httr2::req_retry(max_tries = 2, is_transient = \(response) FALSE)
}

perform_public <- function(requests) {
  responses <- perform_together(requests)
  waits <- vapply(responses, retry_wait, numeric(1))
  again <- which(!is.na(waits))
  if (length(again)) {
    retry_pause(max(waits[again]))
    responses[again] <- perform_together(requests[again])
  }
  responses
}

perform_together <- function(requests) {
  httr2::req_perform_parallel(
    requests,
    on_error = "continue",
    progress = FALSE
  )
}

# Seconds to wait before asking again, or `NA` when Rill shouldn't.
retry_wait <- function(response) {
  if (inherits(response, "httr2_http")) {
    response <- response$resp
  }
  if (inherits(response, "error") || !short_retry_is_allowed(response)) {
    return(NA_real_)
  }
  max(1, httr2::resp_retry_after(response), na.rm = TRUE)
}

# Retry only when the server asks for a short wait. Waiting for a full
# `Retry-After` would stall the app or hold the polling lock.
short_retry_is_allowed <- function(response) {
  status <- httr2::resp_status(response)
  after <- httr2::resp_retry_after(response)
  status %in% c(429L, 503L) && (is.na(after) || after <= 10)
}

retry_pause <- function(seconds) {
  Sys.sleep(seconds)
}

# Fetches addresses together. Each result is either the condition that stopped
# it or the response, the address the site says is permanent, and the addresses
# that permanently moved there. Redirects are followed one hop at a time so that
# every destination is checked before Rill requests it.
fetch_public <- function(
  urls,
  headers = lapply(urls, \(url) list()),
  max_bytes = 20 * 1024^2,
  max_redirects = 5L
) {
  results <- vector("list", length(urls))
  current <- as.character(urls)
  permanent <- as.list(current)
  settled <- rep(FALSE, length(urls))
  pending <- seq_along(urls)
  for (hop in 0:max_redirects) {
    requests <- lapply(pending, function(index) {
      tryCatch(
        public_request(current[[index]], headers[[index]], max_bytes),
        error = identity
      )
    })
    refused <- vapply(requests, inherits, logical(1), "error")
    results[pending[refused]] <- requests[refused]
    requests <- requests[!refused]
    responses <- perform_public(requests)
    requested <- pending[!refused]
    pending <- integer()
    for (position in seq_along(requested)) {
      index <- requested[[position]]
      response <- responses[[position]]
      # Use the spelling that was checked for the Feed's identity and aliases,
      # without renaming existing ASCII Feeds when curl adjusts the path.
      sent <- requests[[position]]$url
      if (
        !settled[[index]] &&
          !identical(sent, current[[index]]) &&
          international_host(
            httr2::url_parse(trimws(current[[index]]))$hostname
          )
      ) {
        permanent[[index]][length(permanent[[index]])] <- sent
      }
      location <- redirect_location(response)
      if (is.null(location)) {
        results[[index]] <- public_result(
          response,
          permanent[[index]],
          max_bytes
        )
        next
      }
      current[[index]] <- location
      settled[[index]] <- settled[[index]] ||
        !httr2::resp_status(response) %in% c(301L, 308L)
      if (!settled[[index]]) {
        permanent[[index]] <- c(permanent[[index]], location)
      }
      pending <- c(pending, index)
    }
    if (!length(pending)) {
      return(results)
    }
  }
  results[pending] <- list(tryCatch(
    cli::cli_abort(
      "The address redirected more than {max_redirects} times.",
      class = "rill_redirect_limit"
    ),
    error = identity
  ))
  results
}

redirect_location <- function(response) {
  if (
    inherits(response, "error") ||
      !httr2::resp_status(response) %in% c(301L, 302L, 303L, 307L, 308L)
  ) {
    return(NULL)
  }
  location <- httr2::resp_header(response, "location")
  if (is.null(location)) {
    return(NULL)
  }
  public_absolute_url(location, httr2::resp_url(response))
}

public_result <- function(response, permanent, max_bytes) {
  if (inherits(response, "error")) {
    return(response)
  }
  # curl limits the bytes sent, which compression can hide.
  if (length(response$body) > max_bytes) {
    return(tryCatch(
      cli::cli_abort(
        "The response is larger than {max_bytes / 1024^2} MB.",
        class = "rill_response_too_large"
      ),
      error = identity
    ))
  }
  list(
    response = response,
    url = utils::tail(permanent, 1L),
    moved_from = unique(utils::head(permanent, -1L))
  )
}
