# Gets the text of Sent Links (ADR 0033). A worker process reads the page and is
# given only its address and the extraction settings. The process that claimed
# the link saves what came back.

sent_link_failure <- function(reason, again = FALSE, title = NULL) {
  list(reason = reason, again = again, title = title)
}

# What a page that wants the Reader to sign in, or to prove they're a person,
# calls itself. Rill must not keep it as the article.
sent_link_gate <- function(title) {
  store_scalar_string(title) &&
    (link_preview_looks_blocked(title) ||
      grepl("^(log|sign)[ -]?in\\b", title, ignore.case = TRUE))
}

# Reads the page a link leads to. Gives its `copy`, or the `reason` there's no
# text and whether trying `again` may help.
fetch_sent_link <- function(url, config) {
  raw <- tryCatch(
    link_preview_fetch_raw(url, mode = "modal"),
    error = function(error) error
  )
  if (inherits(raw, "rill_url_invalid")) {
    return(sent_link_failure("private"))
  }
  # A site that sends the same browser in circles wants a cookie first.
  if (inherits(raw, "rill_redirect_limit")) {
    return(sent_link_failure("blocked"))
  }
  if (inherits(raw, "error")) {
    return(sent_link_failure("unreachable", again = TRUE))
  }
  status <- raw$status_code
  if (status %in% c(404L, 410L)) {
    return(sent_link_failure("missing"))
  }
  if (status %in% c(408L, 425L, 429L) || (status >= 500L && status < 600L)) {
    return(sent_link_failure("busy", again = TRUE))
  }
  if (status < 200L || status >= 300L) {
    return(sent_link_failure("blocked"))
  }
  if (!link_preview_content_kind(raw$content_type) %in% c("html", "text")) {
    return(sent_link_failure("file"))
  }

  page <- tryCatch(
    link_preview_build_from_response(raw, url, "modal", config),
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
  sent_link_failure(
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
    validate_public_http_url(public_absolute_url(href, url)),
    error = \(error) NULL
  )
  site <- \(url) sub("^www[.]", "", link_preview_host(url))
  front_page <- \(url) grepl("^https?://[^/?#]+/?$", url)
  if (
    is.null(canonical) ||
      !identical(site(canonical), site(url)) ||
      front_page(canonical)
  ) {
    return(NULL)
  }
  canonical
}

launch_sent_link_worker <- function(url, settings, package_path) {
  callr::r_bg(
    function(url, settings, package_path) {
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
      get("fetch_sent_link", asNamespace("rill"))(url, settings)
    },
    args = list(url, settings, package_path),
    supervise = TRUE,
    user_profile = FALSE
  )
}

start_sent_link_job <- function(link, config) {
  process <- launch_sent_link_worker(
    link$url,
    config[intersect(
      names(config),
      c("defuddle_backend", "defuddle_base_url", "defuddle_api_key")
    )],
    getNamespaceInfo(asNamespace("rill"), "path")
  )
  list(link = link, process = process, started_at = Sys.time())
}

# NULL while the worker is still reading.
poll_sent_link_job <- function(job, timeout = 60) {
  if (job$process$is_alive()) {
    elapsed <- as.numeric(difftime(Sys.time(), job$started_at, units = "secs"))
    if (elapsed < timeout) {
      return(NULL)
    }
    job$process$kill()
    return(sent_link_failure("unreachable", again = TRUE))
  }
  tryCatch(job$process$get_result(), error = function(error) {
    telemetry_log(
      "warn",
      "link.worker_failed",
      list("error.type" = class(error)[[1L]])
    )
    sent_link_failure("unreachable", again = TRUE)
  })
}

# Saves what a worker found. Gives the story's entry ID and the reason it has no
# text, if it doesn't.
finish_sent_link <- function(store, link, result) {
  fail <- function(result) {
    store_fail_sent_link(
      store,
      link,
      result$reason,
      again = result$again,
      title = result$title
    )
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
    rill_capture_invalid = unusable,
    rill_document_invalid = unusable
  )
}

# Reads several links at once. `finished(link, result)` runs as each one ends. A
# link that can't be saved keeps its claim, which runs out, so a later check
# tries it again.
sent_link_workers <- function(store, config, finished, capacity = 2L) {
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
      job <- start_sent_link_job(link, config)
      workers$jobs <- c(workers$jobs, list(job))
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
sent_link_fetcher <- function(store, config) {
  state <- new.env(parent = emptyenv())
  state$queue <- list()
  state$scheduled <- FALSE
  state$closed <- FALSE
  state$changes <- 0L
  changes <- shiny::reactiveValues()
  # `now_at` is the story that has the page, when it was in the Library already.
  announce <- function(reader_id, entry_id, now_at = entry_id) {
    state$changes <- state$changes + 1L
    changes[[reader_id]] <- list(
      entry_id = entry_id,
      now_at = now_at,
      change = state$changes
    )
  }
  workers <- sent_link_workers(store, config, function(link, result) {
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
      # Another process may take a link that waited too long.
      if (sent_link_time(link$next_attempt_at) > Sys.time() + 60) {
        workers$start(link)
      }
    }
    if (length(state$queue) || length(workers$jobs)) {
      schedule()
    }
    invisible(NULL)
  }
  list(
    # Claims the link now, so that it says it's being fetched, and starts once
    # the caller has answered.
    request = function(reader_id, entry_id, retry = FALSE) {
      link <- tryCatch(
        store_claim_sent_link(store, reader_id, entry_id, retry = retry),
        error = function(error) {
          # The link is saved. The hourly check can still fetch it.
          telemetry_log(
            "warn",
            "link.claim_failed",
            list("error.type" = class(error)[[1L]])
          )
          NULL
        }
      )
      if (!is.null(link)) {
        state$queue <- c(state$queue, list(link))
        schedule(0)
      }
      announce(reader_id, entry_id)
      !is.null(link)
    },
    changed = \(reader_id) changes[[reader_id]],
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
fetch_due_sent_links <- function(store, config, limit = 50L, budget = 300) {
  counts <- new.env(parent = emptyenv())
  counts$read <- counts$failed <- 0L
  workers <- sent_link_workers(store, config, function(link, result) {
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
