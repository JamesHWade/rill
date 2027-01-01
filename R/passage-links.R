passage_link_base <- function(value = Sys.getenv("RILL_LINK_BASE_URL")) {
  if (!nzchar(value)) {
    return("")
  }
  parsed <- tryCatch(httr2::url_parse(value), error = function(e) NULL)
  if (
    !identical(parsed$scheme, "https") ||
      !nzchar(parsed$hostname %||% "") ||
      any(grepl("[?#@\\\\[:space:]]", value)) ||
      nzchar(parsed$username %||% "") ||
      nzchar(parsed$password %||% "")
  ) {
    cli::cli_abort(
      "Set {.envvar RILL_LINK_BASE_URL} to the HTTPS address of your reader without credentials, query or fragment.",
      class = "rill_link_base_invalid"
    )
  }
  httr2::url_build(parsed)
}

# Browser Notes is opt-in. Only an operator-configured origin may receive text.
notes_link_base <- function(value = Sys.getenv("RILL_NOTES_BASE_URL")) {
  if (!nzchar(value)) {
    return("")
  }
  url <- tryCatch(httr2::url_parse(value), error = function(e) NULL)
  local <- identical(url$scheme, "http") &&
    (url$hostname %||% "") %in% c("localhost", "127.0.0.1")
  if (
    !(identical(url$scheme, "https") || local) ||
      !nzchar(url$hostname %||% "") ||
      any(grepl("[?#@\\\\[:space:]]", value))
  ) {
    cli::cli_abort(
      "Set {.envvar RILL_NOTES_BASE_URL} to the HTTPS address of Notes without credentials, query or fragment.",
      class = "rill_notes_base_invalid"
    )
  }
  httr2::url_build(url)
}

# A highlight can grow or disappear. Only the original reading copy and the
# occurrence of the quoted words identify what someone cited.
passage_link_create <- function(store, reader_id, highlight_id) {
  if (!store_scalar_string(highlight_id)) {
    abort_highlight_not_found()
  }
  h <- highlight_get(store, reader_id, highlight_id)
  id <- passage_link_save(
    store,
    reader_id,
    h$document_id,
    h$passage,
    h$occurrence
  )
  passage_link_read(store, reader_id, id)
}

# The link to a passage that an answer quotes. Its place is a character of the
# text that the page shows.
passage_link_quote <- function(store, reader_id, document_id, quote) {
  document <- store_get_document_by_id(store, reader_id, document_id)
  if (is.null(document)) {
    abort_highlight_not_found()
  }
  story <- highlight_story(document)
  if (is.null(quote$start)) {
    # Older answers kept only the words.
    quote <- evidence_location(quote$quote, story$text)
  }
  found <- highlight_passage(
    match(quote$start, story$at),
    match(quote$end, story$at),
    story
  )
  passage_link_save(
    store,
    reader_id,
    document_id,
    found$passage,
    found$occurrence
  )
}

passage_link_save <- function(
  store,
  reader_id,
  document_id,
  passage,
  occurrence
) {
  id <- rill_id("passage", reader_id, document_id, occurrence, passage)
  record <- list(
    passage_id = id,
    document_id = document_id,
    passage = passage,
    occurrence = occurrence
  )
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "INSERT INTO passage_links (reader_id, passage_id, document_id, passage, occurrence)",
        "VALUES ($1, $2, $3, $4, $5) ON CONFLICT (reader_id, passage_id) DO NOTHING"
      ),
      params = c(list(reader_id), unname(record))
    )
  } else {
    store$memory$passage_links[[reader_id]][[id]] <- record
  }
  id
}

passage_link_read <- function(store, reader_id, id) {
  if (!store_scalar_string(id) || !grepl("^[a-f0-9]{64}$", id)) {
    abort_highlight_not_found()
  }
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT passage_id, document_id, passage, occurrence FROM passage_links",
        "WHERE reader_id = $1 AND passage_id = $2"
      ),
      params = list(reader_id, id)
    )
    record <- if (nrow(rows)) lapply(rows, \(x) x[[1L]])
  } else {
    record <- store$memory$passage_links[[reader_id]][[id]]
  }
  if (is.null(record)) {
    abort_highlight_not_found()
  }
  doc <- store_get_document_by_id(store, reader_id, record$document_id)
  if (is.null(doc)) {
    abort_highlight_not_found()
  }
  c(
    record,
    list(
      entry_id = doc$entry_id,
      title = doc$title,
      reader = digest::digest(reader_id, algo = "xxhash64"),
      source = if (store_scalar_string(doc$canonical_url)) {
        doc$canonical_url
      } else {
        doc$source_url
      }
    )
  )
}

passage_links_server <- function(input, session, store, reader_id) {
  shiny::observeEvent(input$passage_link, {
    request <- input$passage_link
    if (!is.list(request)) {
      return()
    }
    record <- tryCatch(
      if (identical(request$action, "create")) {
        passage_link_create(store, reader_id, request$highlight_id)
      } else if (identical(request$action, "open")) {
        passage_link_read(store, reader_id, request$passage_id)
      },
      error = function(e) NULL
    )
    session$sendCustomMessage(
      "rill-passage-link",
      list(
        action = request$action,
        record = record,
        passage_id = request$passage_id
      )
    )
  })
}
