# Gets the text of Sent Links (ADR 0033). A worker process reads the page and is
# given only its address. The process that claimed the link saves what came back.

# `url` is where the link led, when that says more than the link.
sent_link_failure <- function(
  reason,
  again = FALSE,
  title = NULL,
  url = NULL
) {
  list(reason = reason, again = again, title = title, url = url)
}

# What a page that wants the Reader to sign in, or to prove they're a person,
# calls itself. Rill must not keep it as the article.
sent_link_gate <- function(title) {
  store_scalar_string(title) &&
    (link_preview_looks_blocked(title) ||
      grepl("^(log|sign)[ -]?in\\b", title, ignore.case = TRUE))
}

# Whether a site answered with such a page in place of an error.
gated_response <- function(raw) {
  if (identical(tolower(raw$headers[["cf-mitigated"]] %||% ""), "challenge")) {
    return(TRUE)
  }
  title <- tryCatch(
    link_preview_extract_meta(
      read_markup(decode_markup(raw$content, raw$content_type), as_html = TRUE),
      raw$url
    )$title,
    error = \(error) NULL
  )
  sent_link_gate(title)
}

is_front_page <- \(url) grepl("^https?://[^/?#]+/?$", url)

# Where a link led. Many links can end at the same sign-in or error page, so
# those don't count.
sent_link_destination <- function(url, final_url) {
  bare <- \(url) sub("#.*$", "", url)
  final_url <- bare(final_url %||% url)
  shared <- paste0(
    "[/.](log[-_]?in|sign[-_]?in|sso|oauth2?|auth|accounts?|consent|captcha|",
    "challenge|errors?|denied|blocked|unavailable)(?=[/.]|$)"
  )
  address <- sub("[?].*$", "", final_url)
  if (
    identical(final_url, bare(url)) ||
      is_front_page(without_tracking(final_url)) ||
      grepl(shared, address, ignore.case = TRUE, perl = TRUE)
  ) {
    return(NULL)
  }
  final_url
}

# Whether an address names a port that Rill doesn't fetch from.
names_other_port <- function(url) {
  port <- httr2::url_parse(url)$port
  !is.null(port) && !port %in% c("80", "443")
}

# Reads the page a link leads to. Gives its `copy`, or the `reason` there's no
# text and whether trying `again` may help.
fetch_sent_link <- function(url) {
  raw <- tryCatch(
    link_preview_fetch_raw(url, mode = "modal"),
    error = function(error) error
  )
  if (inherits(raw, "rill_url_invalid")) {
    return(sent_link_failure(if (names_other_port(url)) "port" else "private"))
  }
  # A site that sends the same browser in circles wants a cookie first.
  if (inherits(raw, "rill_redirect_limit")) {
    return(sent_link_failure("blocked"))
  }
  if (inherits(raw, "error")) {
    return(sent_link_failure("unreachable", again = TRUE))
  }
  status <- raw$status_code
  failure <- function(...) {
    sent_link_failure(..., url = sent_link_destination(url, raw$url))
  }
  if (status %in% c(404L, 410L)) {
    return(sent_link_failure("missing"))
  }
  if (status < 200L || status >= 300L) {
    if (gated_response(raw)) {
      return(sent_link_failure("blocked"))
    }
    # A busy site can send every link to one page, so where this one led says
    # nothing yet.
    if (status %in% c(408L, 425L, 429L) || (status >= 500L && status < 600L)) {
      return(sent_link_failure("busy", again = TRUE))
    }
    return(failure("blocked"))
  }
  if (!link_preview_content_kind(raw$content_type) %in% c("html", "text")) {
    return(failure("file"))
  }

  # A Reader can send a private sharing address, so only this installation reads
  # the page. The hosted extractor would need the address.
  page <- tryCatch(
    link_preview_build_from_response(
      raw,
      url,
      "modal",
      list(defuddle_backend = "local")
    ),
    error = \(error) NULL
  )
  title <- page$payload$title
  copy <- page$copy
  short <- is.null(copy) ||
    lengths(strsplit(copy$markdown, "[[:space:]]+")) < 180L
  if (short && sent_link_gate(title)) {
    return(sent_link_failure("blocked"))
  }
  if (!is.null(copy) && nzchar(trimws(copy$markdown))) {
    copy$canonical_url <- page_canonical_url(page$cached_page$html, copy$url)
    return(list(copy = copy))
  }
  if (names_only_site(title, page$payload)) {
    title <- NULL
  }
  failure(
    if (isTRUE(raw$truncated)) "too_long" else "no_article",
    title = title
  )
}

# The address says more than a title such as "X".
names_only_site <- function(title, payload) {
  title <- tolower(title %||% "")
  title %in%
    tolower(c(payload$host, payload$site)) ||
    startsWith(sub("^www[.]", "", payload$host %||% ""), paste0(title, "."))
}

# The address a page gives as its own, without what a redirect added to it. A
# page can't speak for another site, and some give their front page for all.
page_canonical_url <- function(html, url) {
  if (!store_scalar_string(html)) {
    return(NULL)
  }
  link <- xml2::xml_find_first(
    read_markup(html, as_html = TRUE),
    "//link[translate(@rel, 'CANOIL', 'canoil') = 'canonical'][@href]"
  )
  href <- xml2::xml_attr(link, "href")
  if (is.na(href)) {
    return(NULL)
  }
  canonical <- tryCatch(
    sub("#.*$", "", validate_public_http_url(public_absolute_url(href, url))),
    error = \(error) NULL
  )
  site <- \(url) sub("^www[.]", "", link_preview_host(url))
  if (
    is.null(canonical) ||
      nchar(canonical) > 4096L ||
      !identical(site(canonical), site(url)) ||
      is_front_page(canonical)
  ) {
    return(NULL)
  }
  canonical
}

launch_sent_link_worker <- function(url, package_path) {
  callr::r_bg(
    function(url, package_path) {
      if (file.exists(file.path(package_path, "R", "sent-link-fetch.R"))) {
        pkgload::load_all(
          package_path,
          export_all = FALSE,
          helpers = FALSE,
          quiet = TRUE
        )
      } else {
        loadNamespace("rill", lib.loc = dirname(package_path))
      }
      get("fetch_sent_link", asNamespace("rill"))(url)
    },
    args = list(url, package_path),
    supervise = TRUE,
    user_profile = FALSE
  )
}

start_sent_link_job <- function(link) {
  process <- launch_sent_link_worker(
    link$url,
    getNamespaceInfo(asNamespace("rill"), "path")
  )
  list(link = link, process = process, started_at = Sys.time())
}

# NULL while the worker is still reading.
poll_sent_link_job <- function(job, timeout = 60) {
  tryCatch(
    {
      if (!job$process$is_alive()) {
        job$process$get_result()
      } else if (
        difftime(Sys.time(), job$started_at, units = "secs") >= timeout
      ) {
        job$process$kill()
        sent_link_failure("unreachable", again = TRUE)
      }
    },
    error = function(error) {
      telemetry_log(
        "warn",
        "link.worker_failed",
        list("error.type" = class(error)[[1L]])
      )
      sent_link_failure("unreachable", again = TRUE)
    }
  )
}

# Saves what a worker found. Gives the entry ID of the story that the link is now,
# and the reason it has no text, if it doesn't.
finish_sent_link <- function(store, link, result) {
  fail <- function(result) {
    left <- store_fail_sent_link(
      store,
      link,
      result$reason,
      again = result$again,
      title = result$title,
      url = result$url
    )
    if (isTRUE(left$merged)) {
      return(list(entry_id = left$entry_id))
    }
    telemetry_log("info", "link.no_text", list("link.reason" = result$reason))
    list(entry_id = link$entry_id, reason = result$reason)
  }
  if (is.null(result$copy)) {
    return(fail(result))
  }
  unusable <- \(error) fail(sent_link_failure("no_article"))
  tryCatch(
    {
      filled <- store_fill_sent_link(
        store,
        link,
        link_preview_capture(result$copy, result$copy$url)
      )
      list(entry_id = filled$entry_id %||% link$entry_id)
    },
    rill_capture_too_large = \(error) fail(sent_link_failure("too_long")),
    rill_capture_invalid = unusable,
    rill_document_invalid = unusable
  )
}

# Reads several links at once. `finished(link, result)` runs as each one ends. A
# link that can't be saved keeps its claim, which runs out, so a later check
# tries it again.
sent_link_workers <- function(store, finished, capacity = 2L) {
  workers <- new.env(parent = emptyenv())
  workers$jobs <- list()
  workers$slots <- \() capacity - length(workers$jobs)
  attempt <- function(link, work) {
    result <- tryCatch(work(), error = function(error) {
      telemetry_log(
        "warn",
        "link.fetch_failed",
        list("error.type" = class(error)[[1L]])
      )
      list(entry_id = link$entry_id, reason = "unreachable")
    })
    if (!is.null(result)) {
      finished(link, result)
    }
  }
  workers$start <- function(link) {
    attempt(link, function() {
      # The Reader may have deleted a link that waited, and a long wait uses up
      # its lease.
      if (store_renew_sent_link(store, link)) {
        workers$jobs <- c(workers$jobs, list(start_sent_link_job(link)))
      }
      NULL
    })
  }
  workers$collect <- function(timeout = 60) {
    jobs <- workers$jobs
    results <- lapply(jobs, poll_sent_link_job, timeout = timeout)
    done <- !vapply(results, is.null, logical(1))
    workers$jobs <- jobs[!done]
    for (i in which(done)) {
      link <- jobs[[i]]$link
      attempt(link, \() finish_sent_link(store, link, results[[i]]))
    }
  }
  workers$close <- function() {
    for (job in workers$jobs) {
      job$process$kill()
    }
    workers$jobs <- list()
  }
  workers
}

# Fetches links while the app runs, whichever session or device sent them, so
# closing a page doesn't stop one. `changed()` lets every open page of the
# Reader's hear about it.
sent_link_fetcher <- function(store) {
  state <- new.env(parent = emptyenv())
  state$queue <- list()
  state$scheduled <- FALSE
  state$closed <- FALSE
  state$changes <- 0L
  changes <- shiny::reactiveValues()
  # Several links can change before a page looks, so each change is kept for a
  # while. `now_at` is the story that has the link's page, when that's another.
  announce <- function(reader_id, entry_id, now_at = entry_id) {
    state$changes <- state$changes + 1L
    changes[[reader_id]] <- utils::tail(
      c(
        shiny::isolate(changes[[reader_id]]),
        list(list(
          number = state$changes,
          entry_id = entry_id,
          now_at = now_at
        ))
      ),
      50L
    )
  }
  workers <- sent_link_workers(store, function(link, result) {
    announce(link$reader_id, link$entry_id, result$entry_id)
  })
  schedule <- function(delay = 0.25) {
    if (!state$scheduled && !state$closed) {
      state$scheduled <- TRUE
      shiny::withReactiveDomain(NULL, later::later(poll, delay))
    }
    invisible(NULL)
  }
  poll <- function() {
    state$scheduled <- FALSE
    if (state$closed) {
      return(invisible(NULL))
    }
    workers$collect()
    while (length(state$queue) && workers$slots() > 0L) {
      link <- state$queue[[1L]]
      state$queue <- state$queue[-1L]
      workers$start(link)
    }
    if (length(state$queue) || length(workers$jobs)) {
      schedule()
    }
    invisible(NULL)
  }
  list(
    # Claims the link now, so that it says it's being fetched, and starts once
    # the caller has answered. FALSE when it's being fetched already, and NA when
    # the database didn't answer. The hourly check can still fetch it then.
    request = function(reader_id, entry_id, retry = FALSE) {
      link <- tryCatch(
        store_claim_sent_link(store, reader_id, entry_id, retry = retry),
        error = function(error) {
          telemetry_log(
            "warn",
            "link.claim_failed",
            list("error.type" = class(error)[[1L]])
          )
          NA
        }
      )
      announce(reader_id, entry_id)
      if (!is.list(link)) {
        return(if (is.null(link)) FALSE else NA)
      }
      state$queue <- c(state$queue, list(link))
      schedule(0)
      TRUE
    },
    # What changed after change number `since`.
    changed = function(reader_id, since = 0L) {
      Filter(\(change) change$number > since, changes[[reader_id]])
    },
    poll = poll,
    idle = \() !length(state$queue) && !length(workers$jobs),
    close = function() {
      state$closed <- TRUE
      state$queue <- list()
      workers$close()
      invisible(NULL)
    }
  )
}

# The hourly check tries links that failed for now, or that a restart cut off.
fetch_due_sent_links <- function(store, limit = 50L, budget = 300) {
  counts <- new.env(parent = emptyenv())
  counts$read <- counts$failed <- 0L
  workers <- sent_link_workers(store, function(link, result) {
    if (is.null(result$reason)) {
      counts$read <- counts$read + 1L
    } else {
      counts$failed <- counts$failed + 1L
    }
  })
  on.exit(workers$close(), add = TRUE)
  due <- store_due_sent_links(store, limit)
  deadline <- Sys.time() + budget
  repeat {
    while (length(due) && workers$slots() > 0L && Sys.time() < deadline) {
      link <- store_claim_sent_link(
        store,
        due[[1L]]$reader_id,
        due[[1L]]$entry_id
      )
      due <- due[-1L]
      if (!is.null(link)) {
        workers$start(link)
      }
    }
    if (!length(workers$jobs)) {
      break
    }
    workers$jobs[[1L]]$process$wait(timeout = 50)
    workers$collect()
  }
  list(read = counts$read, failed = counts$failed)
}
