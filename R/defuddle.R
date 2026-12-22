parse_markdown_frontmatter <- function(markdown) {
  lines <- strsplit(markdown, "\n", fixed = TRUE)[[1]]
  if (!length(lines) || trimws(lines[[1]]) != "---") {
    return(list(metadata = list(), markdown = markdown))
  }

  closing <- which(trimws(lines[-1]) %in% c("---", "..."))
  if (!length(closing)) {
    return(list(metadata = list(), markdown = markdown))
  }
  closing <- closing[[1]] + 1L

  yaml_text <- paste(lines[seq.int(2L, closing - 1L)], collapse = "\n")
  metadata <- tryCatch(
    yaml::yaml.load(yaml_text) %||% list(),
    error = function(error) list()
  )
  body <- if (closing < length(lines)) {
    paste(lines[seq.int(closing + 1L, length(lines))], collapse = "\n")
  } else {
    ""
  }

  list(metadata = metadata, markdown = body)
}

defuddle_endpoint <- function(base_url, source_url) {
  source_url <- validate_public_http_url(source_url)
  stripped <- sub("^https?://", "", source_url, ignore.case = TRUE)
  paste0(sub("/$", "", base_url), "/", stripped)
}

fetch_defuddled_markdown <- function(source_url, config) {
  backend <- normalize_defuddle_backend(config$defuddle_backend %||% "hosted")
  telemetry_span(
    "article.extract",
    if (identical(backend, "local")) {
      fetch_defuddled_markdown_local(source_url)
    } else {
      fetch_defuddled_markdown_hosted(source_url, config)
    },
    attributes = list("extractor.engine" = paste0("defuddle-", backend))
  )
}

fetch_defuddled_markdown_hosted <- function(source_url, config) {
  request <- httr2::request(defuddle_endpoint(
    config$defuddle_base_url,
    source_url
  )) |>
    httr2::req_user_agent(rill_user_agent()) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 2)

  if (nzchar(config$defuddle_api_key)) {
    request <- httr2::req_url_query(request, key = config$defuddle_api_key)
  }

  response <- telemetry_span("article.extract.http", {
    span <- if (requireNamespace("otel", quietly = TRUE)) {
      otel::get_active_span()
    } else {
      NULL
    }
    request <- httr2::req_error(request, is_error = function(response) {
      telemetry_attributes(span, extraction_response_attributes(response))
      httr2::resp_status(response) >= 400L
    })
    response <- withCallingHandlers(
      httr2::req_perform(request),
      httr2_fetch = function(event) {
        telemetry_attributes(
          span,
          list("http.request.resend_count" = max(0L, event$n - 1L))
        )
      },
      httr2_http = function(error) {
        telemetry_attributes(
          span,
          list("http.response.status_code" = error$status)
        )
      }
    )
    telemetry_attributes(
      span,
      list("http.response.status_code" = httr2::resp_status(response))
    )
    response
  })
  httr2::resp_body_string(response)
}

extraction_response_attributes <- function(response) {
  type <- tolower(sub(
    ";.*$",
    "",
    httr2::resp_header(response, "content-type") %||% ""
  ))
  server <- tolower(httr2::resp_header(response, "server") %||% "")
  list(
    "http.response.status_code" = httr2::resp_status(response),
    "http.response.content_type" = if (
      type %in%
        c(
          "text/html",
          "text/plain",
          "text/markdown",
          "application/json"
        )
    ) {
      type
    } else {
      "other"
    },
    "http.response.gateway" = if (
      server %in%
        c(
          "cloudflare",
          "cloudfront",
          "envoy",
          "nginx"
        )
    ) {
      server
    } else {
      "other"
    },
    "http.response.challenge" = identical(
      httr2::resp_header(response, "cf-mitigated"),
      "challenge"
    )
  )
}

fetch_defuddled_markdown_local <- function(
  source_url,
  runner = run_bundled_defuddle
) {
  page <- fetch_article_page(source_url)
  file <- tempfile("rill-article-", fileext = ".html")
  on.exit(unlink(file), add = TRUE)
  writeLines(page$html, file, useBytes = TRUE)
  result <- runner(c(file, page$url), timeout = 30)

  if (!identical(result$status, 0L)) {
    detail <- trimws(result$stderr %||% result$stdout %||% "")
    detail <- substr(gsub("[\r\n]+", " ", detail), 1L, 500L)
    if (!nzchar(detail)) {
      detail <- paste0("The command exited with status ", result$status, ".")
    }
    cli::cli_abort(
      c("Local Defuddle extraction failed.", "x" = "{detail}"),
      class = "rill_defuddle_cli_failed"
    )
  }
  result$stdout
}

# The extractor gets a file rather than the address, so it never connects to a
# host that Rill has not checked.
fetch_article_page <- function(url) {
  fetched <- fetch_public(
    url,
    headers = list(list(Accept = "text/html,application/xhtml+xml")),
    max_bytes = 5 * 1024^2
  )[[1L]]
  if (inherits(fetched, "error")) {
    stop(fetched)
  }
  content_type <- httr2::resp_header(fetched$response, "content-type") %||% ""
  if (!grepl("html", content_type, ignore.case = TRUE)) {
    cli::cli_abort(
      "The story's address leads to a file, not a web page.",
      class = "rill_document_invalid"
    )
  }
  list(
    html = response_markup(fetched$response),
    url = httr2::resp_url(fetched$response)
  )
}

run_bundled_defuddle <- function(args, timeout) {
  invocation <- bundled_defuddle_invocation()
  processx::run(
    invocation$command,
    c(invocation$args, args),
    timeout = timeout,
    error_on_status = FALSE,
    encoding = "UTF-8"
  )
}

bundled_defuddle_invocation <- function(
  runtimes = Sys.which(c("node", "deno")),
  version = defuddle_runtime_major
) {
  bundle <- rill_package_file("defuddle", "defuddle.cjs")
  if (
    nzchar(runtimes[["node"]]) && isTRUE(version(runtimes[["node"]]) >= 18L)
  ) {
    return(list(command = unname(runtimes[["node"]]), args = bundle))
  }
  if (nzchar(runtimes[["deno"]]) && isTRUE(version(runtimes[["deno"]]) >= 2L)) {
    return(list(
      command = unname(runtimes[["deno"]]),
      args = c(
        "run",
        "--cached-only",
        "--no-prompt",
        "--allow-read",
        "--allow-net",
        paste0(
          "--allow-env=HTTP_PROXY,HTTPS_PROXY,ALL_PROXY,NO_PROXY,",
          "http_proxy,https_proxy,all_proxy,no_proxy"
        ),
        bundle
      )
    ))
  }
  cli::cli_abort(
    "Bundled Defuddle requires Node.js 18 or later, or Deno 2 or later.",
    class = "rill_defuddle_cli_missing"
  )
}

defuddle_runtime_major <- function(command) {
  result <- tryCatch(
    processx::run(command, "--version", timeout = 5, error_on_status = FALSE),
    error = function(error) NULL
  )
  if (is.null(result) || !identical(result$status, 0L)) {
    return(NA_integer_)
  }
  lines <- strsplit(result$stdout, "\n", fixed = TRUE)[[1L]]
  if (!length(lines) || !grepl("^(v|deno )[0-9]+\\.", lines[[1L]])) {
    return(NA_integer_)
  }
  as.integer(sub("^(v|deno )([0-9]+).*", "\\2", lines[[1L]]))
}

bundled_defuddle_version <- function() {
  readLines(rill_package_file("defuddle", "version.txt"), warn = FALSE)[[1L]]
}

word_count <- function(markdown) {
  html <- as.character(render_document(list(markdown = markdown)))
  parsed <- xml2::read_html(paste0("<div>", html, "</div>"))
  blocks <- xml2::xml_find_all(
    parsed,
    paste(
      ".//address | .//article | .//aside | .//blockquote | .//br | .//dd |",
      ".//div | .//dl | .//dt | .//fieldset | .//figcaption | .//figure |",
      ".//footer | .//h1 | .//h2 | .//h3 | .//h4 | .//h5 | .//h6 |",
      ".//header | .//hr | .//li | .//main | .//nav | .//ol | .//p |",
      ".//pre | .//section | .//table | .//td | .//th | .//tr | .//ul"
    )
  )
  for (index in rev(seq_along(blocks))) {
    node <- blocks[[index]]
    text <- xml2::xml_new_root("span")
    xml2::xml_text(text) <- paste0(" ", xml2::xml_text(node), " ")
    xml2::xml_replace(node, text)
  }
  words <- strsplit(trimws(xml2::xml_text(parsed)), "\\s+")[[1]]
  as.integer(sum(nzchar(words)))
}

first_metadata_value <- function(value, fallback = NA_character_) {
  as_values <- function(item) {
    if (is.null(item)) {
      return(character())
    }
    if (is.list(item)) {
      return(unlist(lapply(item, as_values), use.names = FALSE))
    }
    as.character(item)
  }

  values <- c(as_values(value), as_values(fallback))
  values <- values[!is.na(values) & nzchar(trimws(values))]
  if (length(values)) values[[1]] else NA_character_
}

first_publication_value <- function(value, fallback = NA_character_) {
  for (candidate in c(as.list(value), as.list(fallback))) {
    published <- first_metadata_value(candidate)
    if (is.na(published) || !grepl("\\b[0-9]{4}\\b", published)) {
      next
    }
    published <- strsplit(
      published,
      ",\\s*(?=\\d{4}-\\d{2}-\\d{2}[T ])",
      perl = TRUE
    )[[1]][[1]]
    parsed <- suppressWarnings(parsedate::parse_date(published))
    if (!is.na(parsed)) {
      return(format(parsed, "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"))
    }
  }
  NA_character_
}

document_from_defuddle <- function(entry, config) {
  raw <- fetch_defuddled_markdown(entry$url, config)
  parsed <- parse_markdown_frontmatter(raw)
  metadata <- parsed$metadata
  backend <- normalize_defuddle_backend(config$defuddle_backend %||% "hosted")
  captured_at <- utc_now()

  document <- new_rill_document(
    entry_id = entry$entry_id,
    source_url = entry$url,
    canonical_url = entry$canonical_url %||% NA_character_,
    acquisition_method = "web_extraction",
    producer = paste0("defuddle-", backend),
    producer_version = if (identical(backend, "local")) {
      bundled_defuddle_version()
    } else {
      first_metadata_value(metadata$defuddle_version, metadata$version)
    },
    title = first_metadata_value(metadata$title, entry$title),
    author = first_metadata_value(metadata$author, entry$author),
    site = first_metadata_value(
      metadata$site,
      metadata$domain %||%
        first_metadata_value(entry$source_feed_title, entry$feed_title)
    ),
    published_at = first_publication_value(
      c(as.list(metadata$published), as.list(metadata$date)),
      entry$published_at
    ),
    markdown = parsed$markdown,
    captured_at = captured_at,
    received_at = captured_at,
    provenance = list(
      backend = backend,
      extractor_metadata = metadata
    )
  )
  check_extraction_is_complete(document, entry)
  document
}

# A page can answer with a bot check, a cookie notice, or only the opening of
# the story. What the feed supplied then serves the Reader better.
check_extraction_is_complete <- function(document, entry) {
  notice <- document$word_count < 150L &&
    grepl(
      paste0(
        "just a moment|checking your browser|verify(ing)? (that )?you are|",
        "enable javascript|enable cookies|accept (all )?cookies|",
        "(are|you're) not a robot|access denied|unusual traffic"
      ),
      document$markdown,
      ignore.case = TRUE
    )
  feed_words <- if (is.na(entry$feed_content %||% entry$summary %||% NA)) {
    0L
  } else {
    tryCatch(
      document_fallback(entry)$word_count,
      rill_document_invalid = \(error) 0L
    )
  }
  if (notice || document$word_count < feed_words / 2) {
    cli::cli_abort(
      "The page held less of the story than the feed did.",
      class = "rill_extraction_incomplete"
    )
  }
}

document_fallback <- function(entry, reason = "feed-content") {
  content <- entry$feed_content %||%
    entry$summary %||%
    "No readable content was supplied by this feed."
  content <- feed_content_markdown(content, entry$url)

  captured_at <- utc_now()
  new_rill_document(
    entry_id = entry$entry_id,
    source_url = entry$url,
    canonical_url = entry$canonical_url %||% NA_character_,
    acquisition_method = "feed_fallback",
    producer = reason,
    producer_version = "2",
    title = entry$title,
    author = entry$author %||% NA_character_,
    site = first_metadata_value(entry$source_feed_title, entry$feed_title),
    published_at = entry$published_at %||% NA_character_,
    markdown = content,
    captured_at = captured_at,
    received_at = captured_at,
    provenance = list(kind = "feed_content_fallback")
  )
}

feed_content_markdown <- function(content, source_url) {
  has_html <- grepl("<[A-Za-z][A-Za-z0-9-]*([[:space:]][^<>]*)?/?>", content)
  html <- if (has_html && !has_markdown_syntax(content)) {
    content
  } else {
    commonmark::markdown_html(
      content,
      footnotes = TRUE,
      extensions = c("table", "strikethrough", "autolink", "tasklist")
    )
  }
  relative <- has_relative_destinations(html)
  html <- sanitize_rendered_html(html, source_url)
  parsed <- xml2::read_html(paste0("<div>", html, "</div>"))
  if (
    !nzchar(trimws(xml2::xml_text(parsed))) &&
      !length(xml2::xml_find_all(
        parsed,
        paste(
          ".//img[@src] | .//iframe[@src] | .//video[@src] | .//audio[@src] |",
          ".//video//source[@src] | .//audio//source[@src]"
        )
      ))
  ) {
    cli::cli_abort(
      "The feed contains no readable text or supported media.",
      class = "rill_document_invalid"
    )
  }
  if (!has_html && !relative) {
    return(content)
  }
  html_as_markdown_block(html)
}

# Feeds carry HTML, but some publish Markdown with HTML embedded in it. Text
# that opens with a tag is always HTML.
has_markdown_syntax <- function(content) {
  !grepl("^\\s*<[A-Za-z!]", content) &&
    grepl(
      "(^|\n) {0,3}(#{1,6}|[-*+]|>|```)( |\\w|$)|\\]\\(|\\]\\[|\\*\\*\\w|<(https?|mailto):",
      content,
      perl = TRUE
    )
}

has_relative_destinations <- function(html) {
  parsed <- xml2::read_html(paste0("<div>", html, "</div>"))
  destinations <- xml2::xml_text(xml2::xml_find_all(
    parsed,
    ".//@href | .//@src | .//@poster"
  ))
  any(!grepl("^([A-Za-z][A-Za-z0-9+.-]*:|#)", trimws(destinations)))
}

save_prepared_document <- function(store, reader_id, previous, document) {
  store_save_document(store, document)
  if (
    !is.null(previous) &&
      identical(previous$acquisition_method, "feed_fallback")
  ) {
    store_replace_selected_document(
      store,
      reader_id,
      previous$document_id,
      document$document_id,
      selected_at = document$received_at
    )
  }
  document
}

prepare_today_documents <- function(
  store,
  config,
  reader_id = config$actor_id,
  progress = function(index, total, title) invisible(NULL),
  now = Sys.time(),
  timezone = Sys.timezone()
) {
  inputs <- tryCatch(
    {
      entries <- store_list_entries(
        store,
        reader_id,
        view = "today",
        limit = 500L,
        now = now,
        timezone = timezone
      )
      list(
        entries = entries,
        documents = store_list_documents(store, reader_id, entries$entry_id)
      )
    },
    error = function(error) {
      failure <- preparation_failure(error, "library", config)
      cli::cli_abort(
        c(failure$message, "i" = paste("Reference:", failure$reference)),
        class = "rill_preparation_failed",
        diagnostic = failure
      )
    }
  )
  entries <- inputs$entries
  documents <- inputs$documents
  ready <- vapply(
    documents,
    \(document) !identical(document$acquisition_method, "feed_fallback"),
    logical(1)
  )
  cached_ids <- names(documents)[ready]
  pending <- entries[
    !as.character(entries$entry_id) %in% cached_ids,
    ,
    drop = FALSE
  ]
  errors <- character()
  failures <- list()
  prepared <- 0L

  for (index in seq_len(nrow(pending))) {
    entry <- as.list(pending[index, , drop = FALSE])
    progress(index, nrow(pending), entry$title)
    stage <- "extraction"
    result <- tryCatch(
      {
        document <- document_from_defuddle(entry, config)
        stage <- "storage"
        save_prepared_document(
          store,
          reader_id,
          documents[[entry$entry_id]] %||% NULL,
          document
        )
      },
      error = function(error) error
    )
    if (inherits(result, "error")) {
      failure <- preparation_failure(result, stage, config)
      failure$entry_id <- entry$entry_id
      failure$title <- entry$title
      failures[[entry$entry_id]] <- failure
      errors[[entry$entry_id]] <- failure$message
    } else {
      prepared <- prepared + 1L
    }
  }

  list(
    total = nrow(entries),
    cached = length(cached_ids),
    prepared = prepared,
    failed = length(errors),
    errors = errors,
    failures = failures
  )
}

preparation_failure <- function(error, stage, config, emit = TRUE) {
  classes <- character()
  for (depth in seq_len(20L)) {
    classes <- c(classes, class(error))
    error <- error$parent
    if (!inherits(error, "condition")) {
      break
    }
  }
  http_class <- grep("^httr2_http_[45][0-9]{2}$", classes, value = TRUE)
  http_status <- if (length(http_class)) {
    as.integer(sub("httr2_http_", "", http_class[[1]]))
  } else {
    NA_integer_
  }
  known_classes <- c(
    "rill_defuddle_cli_missing",
    "rill_defuddle_cli_failed",
    "rill_document_invalid",
    "rill_extraction_incomplete",
    "curl_error_operation_timedout",
    "httr2_failure",
    "simpleError",
    "rlang_error"
  )
  known <- intersect(known_classes, classes)
  error_type <- if (length(http_class)) {
    http_class[[1]]
  } else if (length(known)) {
    known[[1]]
  } else {
    "unknown_error"
  }
  code <- if (stage == "storage") {
    "storage_failed"
  } else if (stage == "library") {
    "library_failed"
  } else if (!is.na(http_status)) {
    "http_failed"
  } else {
    switch(
      error_type,
      rill_defuddle_cli_missing = "extractor_missing",
      rill_defuddle_cli_failed = "extractor_failed",
      rill_document_invalid = "invalid_document",
      rill_extraction_incomplete = "feed_copy_kept",
      curl_error_operation_timedout = "request_timeout",
      httr2_failure = "request_failed",
      "extraction_failed"
    )
  }
  message <- switch(
    code,
    storage_failed = "The reading copy was extracted but couldn't be saved.",
    library_failed = "Today's stories or saved reading copies couldn't be loaded.",
    http_failed = paste0(
      "The extraction request returned HTTP ",
      http_status,
      "."
    ),
    extractor_missing = "Local extraction needs Node.js or Deno on this host.",
    extractor_failed = "The local extraction tool couldn't prepare this story.",
    invalid_document = "The extracted content couldn't be used as a reading copy.",
    feed_copy_kept = paste(
      "The article page offered less than the feed did, so Rill kept the feed's",
      "copy."
    ),
    request_timeout = "The extraction request timed out.",
    request_failed = "The extraction service couldn't be reached.",
    extraction_failed = "The reading copy couldn't be extracted."
  )
  backend <- config$defuddle_backend %||% "hosted"
  if (!backend %in% c("hosted", "local")) {
    backend <- "unknown"
  }
  diagnostic <- list(
    reference = substr(
      rill_id("preparation", Sys.time(), stats::runif(1)),
      1L,
      16L
    ),
    stage = stage,
    code = code,
    error_type = error_type,
    http_status = http_status,
    backend = backend
  )
  if (emit) {
    telemetry_log("warn", "article.prepare_failed", diagnostic)
    # Connect captures stderr even when no OpenTelemetry exporter is configured.
    message(
      "article.prepare_failed ",
      jsonlite::toJSON(diagnostic, auto_unbox = TRUE, na = "null")
    )
  }
  c(diagnostic, list(message = message))
}

format_prepare_today_status <- function(result) {
  parts <- character()
  if (result$prepared > 0L) {
    parts <- c(
      parts,
      paste(
        "Prepared",
        result$prepared,
        if (result$prepared == 1L) "reading copy" else "reading copies"
      )
    )
  }
  if (result$cached > 0L) {
    parts <- c(parts, paste(result$cached, "already ready"))
  }
  if (result$failed > 0L) {
    parts <- c(parts, paste(result$failed, "couldn't be prepared"))
  }
  if (!length(parts)) {
    return("No stories were published today")
  }
  paste(parts, collapse = " \u00b7 ")
}
