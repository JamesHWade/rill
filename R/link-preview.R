# Hover previews and in-page reading modals for links inside stories.
# External links are fetched only when they appear in a Document the Reader can
# open, and every connection goes through Rill's public-address checks.

link_preview_card_max_bytes <- 512L * 1024L
link_preview_modal_max_bytes <- 5L * 1024L * 1024L
link_preview_image_max_bytes <- 2L * 1024L * 1024L
link_preview_text_max_bytes <- 512L * 1024L
link_preview_max_redirects <- 5L

# UI shells -------------------------------------------------------------------

link_preview_ui <- function() {
  shiny::tagList(
    shiny::tags$aside(
      id = "rill-link-preview-card",
      class = "link-preview-card",
      `aria-label` = "Link preview",
      hidden = NA,
      shiny::tags$div(
        class = "link-preview-card-head",
        shiny::tags$span(class = "source-mark", `aria-hidden` = "true"),
        shiny::tags$span(class = "link-preview-site"),
        shiny::tags$span(class = "link-preview-badge", hidden = NA)
      ),
      shiny::tags$div(
        class = "link-preview-card-loading",
        role = "status",
        `aria-live` = "polite",
        hidden = NA,
        shiny::tags$span(class = "visually-hidden", "Loading preview"),
        shiny::tags$span(class = "link-preview-shimmer is-title"),
        shiny::tags$span(class = "link-preview-shimmer is-line"),
        shiny::tags$span(class = "link-preview-shimmer is-short")
      ),
      shiny::tags$div(
        class = "link-preview-card-content",
        shiny::tags$button(
          type = "button",
          class = "link-preview-card-title",
          `data-link-preview-action` = "open-modal"
        ),
        shiny::tags$p(class = "link-preview-card-excerpt", hidden = NA),
        shiny::tags$div(class = "link-preview-card-footnote", hidden = NA),
        shiny::tags$p(class = "link-preview-card-meta", hidden = NA)
      ),
      shiny::tags$div(
        class = "link-preview-card-actions",
        shiny::tags$button(
          type = "button",
          class = "link-preview-btn-primary",
          `data-link-preview-action` = "open-modal",
          bsicons::bs_icon("book"),
          shiny::tags$span("Read here")
        ),
        shiny::tags$button(
          type = "button",
          class = "link-preview-btn-secondary",
          `data-link-preview-action` = "open-in-rill",
          hidden = NA,
          shiny::tags$span("Open in Rill")
        ),
        shiny::tags$button(
          type = "button",
          class = "link-preview-btn-primary",
          `data-link-preview-action` = "jump-anchor",
          hidden = NA,
          bsicons::bs_icon("arrow-down-short"),
          shiny::tags$span("Jump to footnote")
        ),
        shiny::tags$a(
          class = "link-preview-btn-link",
          target = "_blank",
          rel = "noopener noreferrer",
          `data-link-preview-action` = "open-original",
          shiny::tags$span("New tab"),
          bsicons::bs_icon("box-arrow-up-right")
        )
      )
    ),
    shiny::tags$dialog(
      id = "rill-link-preview-dialog",
      class = "link-preview-dialog",
      `aria-labelledby` = "link-preview-dialog-title",
      shiny::tags$header(
        class = "link-preview-dialog-header",
        shiny::tags$div(
          class = "link-preview-dialog-source",
          shiny::tags$span(class = "source-mark", `aria-hidden` = "true"),
          shiny::tags$span(class = "link-preview-dialog-site"),
          shiny::tags$span(class = "link-preview-badge", hidden = NA)
        ),
        shiny::tags$div(
          class = "link-preview-dialog-controls",
          shiny::tags$button(
            type = "button",
            class = "reader-action link-preview-add",
            `data-link-preview-action` = "add-to-library",
            hidden = NA,
            bsicons::bs_icon("plus-lg"),
            shiny::tags$span(
              shiny::tags$span(class = "link-preview-add-label", "Add"),
              shiny::tags$span(class = "link-preview-add-where", " to Library")
            )
          ),
          shiny::tags$button(
            type = "button",
            class = "reader-action link-preview-open-rill",
            `data-link-preview-action` = "open-in-rill",
            hidden = NA,
            bsicons::bs_icon("book"),
            shiny::tags$span(class = "tool-label", "Open in Rill")
          ),
          shiny::tags$button(
            type = "button",
            class = "reader-action link-preview-copy",
            `data-link-preview-action` = "copy-link",
            title = "Copy link",
            `aria-label` = "Copy link",
            bsicons::bs_icon("link-45deg"),
            shiny::tags$span(class = "tool-label", "Copy link")
          ),
          shiny::tags$a(
            class = "reader-action link-preview-external",
            target = "_blank",
            rel = "noopener noreferrer",
            title = "Open original in a new tab",
            bsicons::bs_icon("box-arrow-up-right"),
            shiny::tags$span(class = "tool-label", "Original")
          ),
          icon_button(
            "Close preview",
            "x-lg",
            class = "link-preview-close",
            `data-link-preview-action` = "close-modal"
          )
        )
      ),
      shiny::tags$div(
        class = "link-preview-dialog-scroll",
        tabindex = "-1",
        shiny::tags$article(
          class = "link-preview-article",
          shiny::tags$header(
            class = "link-preview-article-header",
            shiny::tags$h2(
              id = "link-preview-dialog-title",
              class = "link-preview-dialog-title"
            ),
            shiny::tags$div(class = "link-preview-dialog-byline", hidden = NA)
          ),
          shiny::tags$p(class = "link-preview-dialog-excerpt", hidden = NA),
          shiny::tags$div(
            class = "link-preview-dialog-loading",
            role = "status",
            `aria-live` = "polite",
            hidden = NA,
            shiny::tags$p(
              class = "link-preview-loading-label",
              "Loading reading view\u2026"
            ),
            shiny::tags$span(class = "link-preview-shimmer is-line"),
            shiny::tags$span(class = "link-preview-shimmer is-line"),
            shiny::tags$span(class = "link-preview-shimmer is-short")
          ),
          shiny::tags$div(
            class = "link-preview-dialog-body reader-document",
            hidden = NA
          ),
          shiny::tags$div(
            class = "link-preview-dialog-fallback",
            hidden = NA,
            shiny::tags$p(class = "link-preview-fallback-note"),
            shiny::tags$a(
              class = "btn btn-primary link-preview-fallback-open",
              target = "_blank",
              rel = "noopener noreferrer",
              shiny::tags$span("Open in new tab"),
              bsicons::bs_icon("box-arrow-up-right")
            )
          )
        )
      ),
      shiny::tags$footer(
        class = "link-preview-dialog-footer",
        shiny::tags$span(class = "link-preview-provenance"),
        shiny::tags$span(
          class = "link-preview-copy-status",
          role = "status",
          `aria-live` = "polite"
        )
      )
    )
  )
}

# Authorization and link discovery --------------------------------------------

source_hue <- function(source) {
  strtoi(substr(digest::digest(source, "xxhash32"), 1L, 4L), 16L) %% 360L
}

link_preview_host <- function(url) {
  parsed <- tryCatch(httr2::url_parse(trimws(url)), error = \(error) NULL)
  host <- tolower(parsed$hostname %||% "")
  host <- sub("^www\\.", "", host)
  if (nzchar(host)) host else "Link"
}

link_preview_path_hint <- function(url) {
  parsed <- tryCatch(httr2::url_parse(trimws(url)), error = \(error) NULL)
  if (is.null(parsed)) {
    return(NULL)
  }
  path <- parsed$path %||% ""
  if (!nzchar(path) || identical(path, "/")) {
    return(NULL)
  }
  shorten(path, 60L)
}

link_preview_fragment <- function(url) {
  parsed <- tryCatch(httr2::url_parse(trimws(url)), error = \(error) NULL)
  fragment <- parsed$fragment %||% ""
  if (nzchar(fragment)) fragment else NULL
}

# Only links present in the sanitized Document the Reader can access may be
# fetched. The server never acts as an open proxy for arbitrary URLs.
document_rendered_links <- function(document) {
  html <- as.character(render_document(document))
  parsed <- read_markup(paste0("<div>", html, "</div>"), as_html = TRUE)
  hrefs <- xml2::xml_attr(xml2::xml_find_all(parsed, ".//a[@href]"), "href")
  hrefs <- hrefs[!is.na(hrefs) & grepl("^https?://", hrefs, ignore.case = TRUE)]
  unique(hrefs)
}

link_preview_destination <- function(url) {
  clean <- entry_preview_url(url)
  if (is.na(clean)) {
    return(NULL)
  }
  # A name that can't be looked up is a failed connection, not a private address.
  destination <- tryCatch(
    public_destination(clean),
    rill_url_invalid = \(error) NULL
  )
  if (!is.null(destination) && !destination$port %in% c("80", "443")) {
    cli::cli_abort(
      "Rill doesn't open pages on port {destination$port}.",
      class = c("rill_port_refused", "rill_url_invalid")
    )
  }
  destination
}

# Library matching (local, zero external HTTP) --------------------------------

link_preview_url_variants <- function(url) {
  base <- sub("#.*$", "", trimws(url))
  address <- sub("\\?.*$", "", base)
  query <- substring(base, nchar(address) + 1L)
  without_slash <- sub("/+$", "", address)
  unique(c(url, base, paste0(without_slash, c("", "/"), query)))
}

link_preview_find_library_entry <- function(
  store,
  reader_id,
  url,
  except = NULL
) {
  variants <- link_preview_url_variants(url)
  for (candidate in variants) {
    entry <- store_find_entry_by_url(
      store,
      reader_id,
      candidate,
      except = except
    )
    if (!is.null(entry)) {
      return(store_get_entry(store, reader_id, entry$entry_id) %||% entry)
    }
  }
  NULL
}

link_preview_from_library <- function(
  store,
  reader_id,
  entry,
  document = NULL,
  mode = "card",
  original_url = NULL
) {
  doc <- document %||%
    store_get_document(store, reader_id, entry$entry_id)
  url <- original_url %||%
    if (!is.null(doc)) rill_document_original_source_url(doc) else entry$url
  if (is.na(url %||% NA_character_)) {
    url <- entry$url %||% ""
  }
  is_capture <- identical(entry$feed_id, capture_feed()$feed_id)
  site <- Find(
    store_scalar_string,
    list(
      if (!is_capture) entry$feed_title,
      if (!is.null(doc)) doc$site else NULL,
      link_preview_host(url)
    )
  ) %||%
    "Library"
  title <- Find(
    store_scalar_string,
    list(if (!is.null(doc)) doc$title else NULL, entry$title, url)
  )
  author <- Find(
    store_scalar_string,
    list(if (!is.null(doc)) doc$author else NULL, entry$author)
  )
  if (identical(author, site)) {
    author <- NULL
  }
  published <- format_story_time(
    if (!is.null(doc) && store_scalar_string(doc$published_at)) {
      doc$published_at
    } else {
      entry$published_at
    }
  )
  if (!nzchar(published)) {
    published <- NULL
  }
  words <- if (!is.null(doc)) as.integer(doc$word_count %||% 0L) else 0L
  reading_minutes <- if (words > 0L) max(1L, ceiling(words / 225)) else NULL
  description <- if (store_scalar_string(entry$summary)) {
    shorten(entry$summary, 280L)
  } else if (!is.null(doc)) {
    plain_summary(as.character(render_document(doc)), 280L)
  } else {
    NULL
  }
  html <- NULL
  if (identical(mode, "modal")) {
    reading_doc <- doc %||% reading_document(store, reader_id, entry)
    if (!is.null(reading_doc)) {
      html <- preview_render_document(reading_doc)
      words <- as.integer(reading_doc$word_count %||% words)
      if (words > 0L) {
        reading_minutes <- max(1L, ceiling(words / 225))
      }
    }
  }
  list(
    ok = TRUE,
    mode = mode,
    url = url,
    original_url = original_url %||% url,
    fragment = link_preview_fragment(original_url %||% url),
    host = link_preview_host(url),
    path_hint = link_preview_path_hint(url),
    site = site,
    initials = source_initials(site),
    hue = source_hue(site),
    title = title,
    description = description,
    author = author,
    published = published,
    reading_minutes = reading_minutes,
    kind = "library",
    in_library = TRUE,
    entry_id = entry$entry_id,
    document_id = if (!is.null(doc)) doc$document_id else NULL,
    can_peek = TRUE,
    html = html,
    provenance = paste("Reading copy from your Library \u00b7", site)
  )
}

# Safe rendering for modal content --------------------------------------------

# Prefix preview fragment IDs separately from `#reader-document`'s
# `user-content-*` IDs so a modal never collides with the story behind it.
preview_isolate_ids <- function(html) {
  if (!store_scalar_string(html)) {
    return("")
  }
  parsed <- read_markup(
    paste0("<div id='rill-preview-root'>", html, "</div>"),
    as_html = TRUE
  )
  root <- xml2::xml_find_first(parsed, "//*[@id='rill-preview-root']")
  for (node in xml2::xml_find_all(root, ".//*[@id]")) {
    id <- xml2::xml_attr(node, "id")
    if (startsWith(id, article_id_prefix)) {
      xml2::xml_attr(node, "id") <- paste0(
        "preview-content-",
        substring(id, nchar(article_id_prefix) + 1L)
      )
    }
  }
  for (link in xml2::xml_find_all(root, ".//a[@href]")) {
    href <- xml2::xml_attr(link, "href")
    if (startsWith(href, paste0("#", article_id_prefix))) {
      xml2::xml_attr(link, "href") <- paste0(
        "#preview-content-",
        substring(href, nchar(article_id_prefix) + 2L)
      )
    }
  }
  paste(as.character(xml2::xml_contents(root)), collapse = "")
}

preview_render_document <- function(document) {
  preview_isolate_ids(as.character(render_document(document)))
}

preview_render_html <- function(html, base_url = NULL) {
  preview_isolate_ids(sanitize_rendered_html(html, base_url))
}

# SSRF-safe streaming download ------------------------------------------------

link_preview_stream <- function(url, callback, handle) {
  curl::curl_fetch_stream(url, callback, handle = handle)
}

link_preview_handle_data <- function(handle) {
  curl::handle_data(handle)
}

link_preview_content_kind <- function(content_type) {
  type <- tolower(trimws(sub(";.*$", "", content_type %||% "")))
  if (
    !nzchar(type) ||
      type %in% c("text/html", "application/xhtml+xml")
  ) {
    return("html")
  }
  if (startsWith(type, "image/")) {
    return("image")
  }
  if (type %in% c("text/plain", "text/markdown", "text/x-markdown")) {
    return("text")
  }
  if (identical(type, "application/pdf")) {
    return("pdf")
  }
  if (startsWith(type, "audio/")) {
    return("audio")
  }
  if (startsWith(type, "video/")) {
    return("video_file")
  }
  "file"
}

link_preview_download <- function(destination, mode = "card") {
  max_bytes <- if (identical(mode, "card")) {
    link_preview_card_max_bytes
  } else {
    link_preview_modal_max_bytes
  }
  timeout <- if (identical(mode, "card")) 5L else 10L
  connect_timeout <- if (identical(mode, "card")) 3L else 4L
  accept <- if (identical(mode, "card")) {
    "text/html,application/xhtml+xml;q=0.9,*/*;q=0.5"
  } else {
    paste0(
      "text/html,application/xhtml+xml,text/plain,text/markdown,",
      "image/png,image/jpeg,image/webp,image/gif;q=0.8,*/*;q=0.3"
    )
  }
  state <- new.env(parent = emptyenv())
  state$body <- raw()
  state$truncated <- FALSE
  state$too_large <- FALSE
  state$detected_kind <- NULL
  handle <- curl::new_handle(
    .list = pinned_connection_options(destination),
    timeout = timeout,
    connecttimeout = connect_timeout,
    useragent = rill_user_agent()
  )
  curl::handle_setheaders(handle, Accept = accept)

  response <- tryCatch(
    link_preview_stream(
      destination$url,
      function(chunk) {
        if (is.null(state$detected_kind)) {
          info <- link_preview_handle_data(handle)
          headers <- curl::parse_headers_list(info$headers %||% raw())
          ct <- headers[["content-type"]] %||% info$type %||% ""
          state$detected_kind <- link_preview_content_kind(ct)
          if (
            identical(mode, "card") &&
              !state$detected_kind %in% c("html", "text")
          ) {
            state$truncated <- TRUE
            cli::cli_abort(
              "Stop non-HTML card stream.",
              class = "rill_link_preview_stop"
            )
          }
          if (
            identical(mode, "modal") &&
              !state$detected_kind %in% c("html", "text", "image")
          ) {
            state$truncated <- TRUE
            cli::cli_abort(
              "Stop binary modal stream.",
              class = "rill_link_preview_stop"
            )
          }
        }
        limit <- if (identical(state$detected_kind, "image")) {
          link_preview_image_max_bytes
        } else if (identical(state$detected_kind, "text")) {
          link_preview_text_max_bytes
        } else {
          max_bytes
        }
        if (length(state$body) + length(chunk) > limit) {
          remaining <- limit - length(state$body)
          if (remaining > 0L) {
            state$body <- c(state$body, chunk[seq_len(remaining)])
          }
          state$truncated <- TRUE
          if (identical(state$detected_kind, "image")) {
            state$too_large <- TRUE
          }
          cli::cli_abort(
            "Preview byte bound reached.",
            class = "rill_link_preview_stop"
          )
        }
        state$body <- c(state$body, chunk)
        TRUE
      },
      handle = handle
    ),
    rill_link_preview_stop = function(condition) {
      link_preview_handle_data(handle)
    }
  )
  headers <- curl::parse_headers_list(response$headers %||% raw())
  list(
    status_code = as.integer(response$status_code %||% 0L),
    headers = headers,
    content_type = headers[["content-type"]] %||% response$type %||% "",
    content = state$body,
    truncated = state$truncated,
    too_large = state$too_large
  )
}

link_preview_fetch_raw <- function(url, mode = "card") {
  current <- url
  for (hop in seq_len(link_preview_max_redirects + 1L)) {
    destination <- link_preview_destination(current)
    if (is.null(destination)) {
      cli::cli_abort(
        "Private or local addresses can't be previewed.",
        class = "rill_url_invalid"
      )
    }
    response <- link_preview_download(destination, mode = mode)
    if (response$status_code %in% c(301L, 302L, 303L, 307L, 308L)) {
      location <- response$headers[["location"]]
      if (!store_scalar_string(location)) {
        cli::cli_abort(
          "The site sent an incomplete redirect.",
          class = "rill_preview_redirect_invalid"
        )
      }
      next_url <- public_absolute_url(location, destination$url)
      if (is.na(next_url)) {
        cli::cli_abort(
          "The redirect target couldn't be read.",
          class = "rill_url_invalid"
        )
      }
      current <- next_url
      next
    }
    return(c(
      response,
      list(url = destination$url, fetched_at = link_preview_now())
    ))
  }
  cli::cli_abort(
    "The link redirected too many times.",
    class = "rill_redirect_limit"
  )
}

# HTML metadata and fallback extraction ---------------------------------------

link_preview_clean_text <- function(value) {
  if (!is.character(value) || !length(value) || is.na(value[[1L]])) {
    return(NULL)
  }
  text <- trimws(gsub("[[:space:]\u00a0]+", " ", value[[1L]]))
  if (nzchar(text)) text else NULL
}

link_preview_json_ld <- function(doc) {
  nodes <- xml2::xml_find_all(
    doc,
    "//script[translate(@type, 'ABCDEFGHIJKLMNOPQRSTUVWXYZ', 'abcdefghijklmnopqrstuvwxyz') = 'application/ld+json']"
  )
  out <- list()
  for (node in utils::head(nodes, 3L)) {
    raw <- xml2::xml_text(node)
    if (!nzchar(raw) || nchar(raw, type = "bytes") > 100L * 1024L) {
      next
    }
    # fromJSON() would open text that looks like an address or a file.
    parsed <- tryCatch(
      jsonlite::parse_json(raw),
      error = \(error) NULL
    )
    if (!is.list(parsed)) {
      next
    }
    candidates <- if (
      !is.null(parsed[["@graph"]]) && is.list(parsed[["@graph"]])
    ) {
      parsed[["@graph"]]
    } else if (is.null(names(parsed))) {
      parsed
    } else {
      list(parsed)
    }
    for (item in candidates) {
      if (!is.list(item)) {
        next
      }
      out$title <- out$title %||%
        link_preview_clean_text(first_metadata_value(list(
          item$headline,
          item$name
        )))
      out$description <- out$description %||%
        link_preview_clean_text(first_metadata_value(item$description))
      if (is.null(out$author) && !is.null(item$author)) {
        author <- if (is.character(item$author)) {
          item$author
        } else if (is.list(item$author) && !is.null(item$author$name)) {
          item$author$name
        } else if (
          is.list(item$author) &&
            length(item$author) &&
            is.list(item$author[[1L]])
        ) {
          item$author[[1L]]$name
        }
        out$author <- link_preview_clean_text(first_metadata_value(author))
      }
      if (is.null(out$site) && is.list(item$publisher)) {
        out$site <- link_preview_clean_text(first_metadata_value(
          item$publisher$name
        ))
      }
      out$published <- out$published %||%
        first_publication_value(item$datePublished)
    }
  }
  out
}

link_preview_strip_site_suffix <- function(title, site) {
  if (!store_scalar_string(title) || !store_scalar_string(site)) {
    return(title)
  }
  escaped <- gsub("([][{}()+*^$.|\\\\?])", "\\\\\\1", site)
  pattern <- paste0(
    "(?:\\s+(?:\\||-|\u2013|\u2014|\u00b7)\\s+|\\s*:\\s+)",
    escaped,
    "$"
  )
  trimmed <- trimws(sub(pattern, "", title, ignore.case = TRUE, perl = TRUE))
  if (nzchar(trimmed) && nchar(trimmed) >= 4L) trimmed else title
}

link_preview_opening_excerpt <- function(doc) {
  root <- xml2::xml_find_first(
    doc,
    "//article | //main | //*[@role='main'] | //body"
  )
  if (inherits(root, "xml_missing")) {
    return(NULL)
  }
  paragraphs <- xml2::xml_find_all(
    root,
    paste(
      ".//p[not(ancestor::nav) and not(ancestor::header) and",
      "not(ancestor::footer) and not(ancestor::aside) and",
      "not(ancestor::form) and not(ancestor::noscript) and",
      "not(ancestor::template)]"
    )
  )
  for (p in utils::head(paragraphs, 12L)) {
    text <- link_preview_clean_text(xml2::xml_text(p))
    if (!is.null(text) && nchar(text) >= 45L) {
      return(shorten(text, 280L))
    }
  }
  NULL
}

link_preview_extract_meta <- function(doc, final_url) {
  metas <- xml2::xml_find_all(doc, "//meta[@content]")
  meta_value <- function(keys) {
    if (!length(metas)) {
      return(NULL)
    }
    names_attr <- tolower(trimws(xml2::xml_attr(metas, "name") %||% ""))
    props_attr <- tolower(trimws(xml2::xml_attr(metas, "property") %||% ""))
    for (key in keys) {
      idx <- which(props_attr == key | names_attr == key)
      for (i in idx) {
        val <- link_preview_clean_text(xml2::xml_attr(metas[[i]], "content"))
        if (!is.null(val)) {
          return(val)
        }
      }
    }
    NULL
  }

  ld <- link_preview_json_ld(doc)
  host <- link_preview_host(final_url)
  site <- meta_value(c("og:site_name", "application-name")) %||%
    ld$site %||%
    host
  raw_title <- meta_value(c("og:title", "twitter:title")) %||%
    ld$title %||%
    link_preview_clean_text(xml2::xml_text(xml2::xml_find_first(
      doc,
      "//title"
    ))) %||%
    link_preview_clean_text(xml2::xml_text(xml2::xml_find_first(doc, "//h1")))
  title <- link_preview_strip_site_suffix(raw_title, site) %||% host
  description <- meta_value(c(
    "og:description",
    "twitter:description",
    "description"
  )) %||%
    ld$description %||%
    link_preview_opening_excerpt(doc)
  if (!is.null(description)) {
    description <- shorten(description, 280L)
  }
  author <- meta_value(c("author", "article:author", "twitter:creator")) %||%
    ld$author
  if (identical(author, site) || grepl("^https?://", author %||% "")) {
    author <- NULL
  }
  published_iso <- first_publication_value(list(
    meta_value(c(
      "article:published_time",
      "og:published_time",
      "pubdate",
      "date"
    )),
    ld$published,
    link_preview_clean_text(
      xml2::xml_attr(xml2::xml_find_first(doc, "//time[@datetime]"), "datetime")
    )
  ))
  published <- if (!is.na(published_iso)) {
    label <- format_story_time(published_iso)
    if (nzchar(label)) label else NULL
  } else {
    NULL
  }

  list(
    host = host,
    site = site,
    title = title,
    description = description,
    author = author,
    published = published,
    published_at = published_iso
  )
}

link_preview_looks_blocked <- function(text) {
  if (!store_scalar_string(text)) {
    return(TRUE)
  }
  words <- lengths(strsplit(text, "[[:space:]]+"))
  words < 180L &&
    grepl(
      paste0(
        "just a moment|checking your browser|verify(ing)? (that )?you are|",
        "enable javascript|javascript is required|please turn javascript on|",
        "enable cookies|accept (all )?cookies|(are|you're) not a robot|",
        "access denied|unusual traffic|ddos protection|attention required"
      ),
      text,
      ignore.case = TRUE
    )
}

link_preview_extract_fallback_html <- function(html, final_url) {
  doc <- read_markup(html, as_html = TRUE)
  root <- xml2::xml_find_first(
    doc,
    "//article | //main | //*[@role='main'] | //body"
  )
  if (inherits(root, "xml_missing")) {
    return(NULL)
  }
  noise <- paste0(
    ".//",
    c(
      "nav",
      "header",
      "footer",
      "aside",
      "form",
      "script",
      "style",
      "noscript",
      "template"
    ),
    collapse = " | "
  )
  xml2::xml_remove(xml2::xml_find_all(root, noise))
  content <- paste(as.character(xml2::xml_contents(root)), collapse = "")
  rendered <- preview_render_html(content, final_url)
  text <- readable_text(rendered)
  if (is.na(text) || link_preview_looks_blocked(text)) {
    return(NULL)
  }
  words <- lengths(strsplit(text, " ", fixed = TRUE))
  if (words < 25L) {
    return(NULL)
  }
  list(
    html = rendered,
    word_count = as.integer(words),
    markdown = link_preview_html_markdown(content, final_url),
    producer = "rill-link-preview"
  )
}

link_preview_defuddle_html <- function(html, final_url, config) {
  backend <- normalize_defuddle_backend(config$defuddle_backend %||% "hosted")
  raw <- if (identical(backend, "local")) {
    file <- tempfile("rill-link-preview-", fileext = ".html")
    on.exit(unlink(file), add = TRUE)
    writeLines(html, file, useBytes = TRUE)
    result <- run_bundled_defuddle(c(file, final_url), timeout = 12)
    if (!identical(result$status, 0L)) {
      cli::cli_abort(
        "Local Defuddle failed.",
        class = "rill_defuddle_cli_failed"
      )
    }
    result$stdout
  } else {
    fetch_defuddled_markdown_hosted(final_url, config)
  }
  parsed <- parse_markdown_frontmatter(raw)
  markdown <- trimws(parsed$markdown %||% "")
  if (!nzchar(markdown)) {
    return(NULL)
  }
  rendered <- preview_isolate_ids(as.character(render_document(list(
    markdown = markdown,
    source_url = final_url
  ))))
  text <- readable_text(rendered)
  if (is.na(text) || link_preview_looks_blocked(text)) {
    return(NULL)
  }
  words <- lengths(strsplit(text, " ", fixed = TRUE))
  if (words < 25L) {
    return(NULL)
  }
  local <- identical(backend, "local")
  list(
    html = rendered,
    word_count = as.integer(words),
    metadata = parsed$metadata,
    markdown = markdown,
    producer = paste0("defuddle-", backend),
    producer_version = if (local) {
      bundled_defuddle_version()
    } else {
      first_metadata_value(
        parsed$metadata$defuddle_version,
        parsed$metadata$version
      )
    },
    # The hosted service reads the page itself, now and in full.
    captured_at = if (!local) link_preview_now()
  )
}

# What the Reader can add to their Library --------------------------------------

link_preview_now <- function() {
  format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}

link_preview_html_markdown <- function(html, url) {
  feed_content_markdown(paste0("<div>", html, "</div>"), url)
}

# Adding a page keeps the text on screen. Fetching it again could bring back
# something the Reader hasn't seen. It stays on the server until they add it.
link_preview_copy <- function(
  payload,
  markdown,
  captured_at = NULL,
  published_at = NULL,
  producer = "rill-link-preview",
  producer_version = NULL,
  metadata = list()
) {
  list(
    url = payload$url,
    title = payload$title,
    author = payload$author,
    site = payload$site,
    published_at = published_at,
    markdown = markdown,
    captured_at = captured_at %||% link_preview_now(),
    producer = producer,
    producer_version = producer_version,
    metadata = metadata
  )
}

# The copy as a capture of the page it was read from.
link_preview_capture <- function(copy, url, metadata = list()) {
  url <- sub("#.*$", "", url)
  short <- \(value) if (store_scalar_string(value)) substr(value, 1L, 1000L)
  normalize_capture_payload(list(
    capture_id = rill_id("link-preview", url, copy$captured_at, copy$markdown),
    source_url = url,
    canonical_url = copy$canonical_url,
    title = short(copy$title) %||% link_preview_host(url),
    author = short(copy$author),
    site = short(copy$site),
    published_at = copy$published_at,
    markdown = copy$markdown,
    captured_at = copy$captured_at,
    producer = copy$producer,
    producer_version = short(copy$producer_version),
    metadata = c(metadata, list(extractor_metadata = copy$metadata))
  ))
}

# `document_id` is the story that has the link. A page that's in the Library by
# now stays as it is, unless it's a link without text. NULL means Rill no longer
# has the text.
link_preview_add <- function(store, reader_id, url, copy, document_id) {
  url <- sub("#.*$", "", url)
  final_url <- sub("#.*$", "", copy$url %||% url)
  # Chrome can save the same page while this one is open.
  with_capture_lock(store, reader_id, function(tx) {
    sent <- NULL
    for (address in unique(c(url, final_url))) {
      entry <- find_linked_entry(tx, reader_id, address)
      if (!is.null(entry)) {
        link <- store_get_sent_link(tx, reader_id, entry$entry_id)
        if (is.null(link)) {
          # The link at the first address gives way to its page's story.
          if (!is.null(sent)) {
            merge_sent_link(tx, sent, entry$entry_id)
          }
          return(list(entry_id = entry$entry_id, created = FALSE))
        }
        sent <- sent %||% link
      }
    }
    if (is.null(copy)) {
      return(NULL)
    }
    capture <- link_preview_capture(
      copy,
      final_url,
      list(linked_from_document_id = document_id)
    )
    capture$link_url <- url
    save_capture(
      tx,
      capture,
      reader_id,
      acquisition_method = "link_capture",
      surface = "link_preview",
      entry = if (!is.null(sent)) {
        store_get_entry(tx, reader_id, sent$entry_id)
      }
    )
  })
}

# Preview builders ------------------------------------------------------------

link_preview_base_payload <- function(
  url,
  original_url,
  mode,
  site = link_preview_host(url),
  title = NULL,
  description = NULL,
  author = NULL,
  published = NULL,
  reading_minutes = NULL,
  kind = "page",
  can_peek = TRUE,
  note = NULL,
  html = NULL,
  provenance = NULL,
  ok = TRUE
) {
  host <- link_preview_host(url)
  site <- site %||% host
  list(
    ok = ok,
    mode = mode,
    url = url,
    original_url = original_url,
    fragment = link_preview_fragment(original_url %||% url),
    host = host,
    path_hint = link_preview_path_hint(url),
    site = site,
    initials = source_initials(site),
    hue = source_hue(site),
    title = title %||% host,
    description = description,
    author = author,
    published = published,
    reading_minutes = reading_minutes,
    kind = kind,
    in_library = FALSE,
    entry_id = NULL,
    document_id = NULL,
    can_peek = can_peek,
    note = note,
    html = html,
    provenance = provenance %||%
      paste0("Preview from ", host, " \u00b7 Not saved to your Library")
  )
}

link_preview_file_label <- function(kind, content_type = "") {
  switch(
    kind,
    pdf = "PDF document",
    image = "Image",
    audio = "Audio file",
    video_file = "Video file",
    {
      clean <- tolower(trimws(sub(";.*$", "", content_type %||% "")))
      if (nzchar(clean)) paste("File:", clean) else "Downloadable file"
    }
  )
}

link_preview_video_payload <- function(
  url,
  original_url,
  mode,
  embed_url,
  meta = NULL
) {
  is_youtube <- grepl("youtube-nocookie.com", embed_url, fixed = TRUE)
  site <- meta$site %||% if (is_youtube) "YouTube" else "Vimeo"
  title <- meta$title %||% if (is_youtube) "YouTube video" else "Vimeo video"
  html <- NULL
  if (identical(mode, "modal")) {
    body <- paste0(
      "<iframe src=\"",
      htmltools::htmlEscape(embed_url, attribute = TRUE),
      "\"></iframe>",
      if (store_scalar_string(meta$description)) {
        paste0("<p>", htmltools::htmlEscape(meta$description), "</p>")
      }
    )
    html <- preview_render_html(body, url)
  }
  link_preview_base_payload(
    url = url,
    original_url = original_url,
    mode = mode,
    site = site,
    title = title,
    description = meta$description,
    author = meta$author,
    published = meta$published,
    kind = "video",
    can_peek = TRUE,
    note = if (is_youtube) "YouTube video" else "Vimeo video",
    html = html,
    provenance = paste0(
      "Embedded ",
      site,
      " player \u00b7 Not saved to your Library"
    )
  )
}

# Truncating at a fixed byte limit can split a multibyte UTF-8 sequence.
link_preview_trim_truncated_bytes <- function(bytes, truncated) {
  if (!isTRUE(truncated) || !is.raw(bytes) || length(bytes) < 4L) {
    return(bytes)
  }
  n <- length(bytes)
  tail_vals <- as.integer(bytes[seq.int(max(1L, n - 3L), n)])
  # Walk back past UTF-8 continuation bytes (10xxxxxx) to any incomplete lead.
  lead <- length(tail_vals)
  while (lead >= 1L && bitwAnd(tail_vals[[lead]], 0xC0L) == 0x80L) {
    lead <- lead - 1L
  }
  if (lead < 1L) {
    return(bytes)
  }
  first <- tail_vals[[lead]]
  expected <- if (first < 0x80L) {
    1L
  } else if (bitwAnd(first, 0xE0L) == 0xC0L) {
    2L
  } else if (bitwAnd(first, 0xF0L) == 0xE0L) {
    3L
  } else if (bitwAnd(first, 0xF8L) == 0xF0L) {
    4L
  } else {
    1L
  }
  have <- length(tail_vals) - lead + 1L
  if (have < expected) {
    bytes[seq_len(n - have)]
  } else {
    bytes
  }
}

link_preview_build_from_response <- function(
  raw,
  original_url,
  mode,
  config
) {
  final_url <- raw$url %||% original_url
  host <- link_preview_host(final_url)
  embed <- video_embed_url(final_url) %||% video_embed_url(original_url)
  if (!is.na(embed)) {
    meta <- if (
      identical(raw$status_code, 200L) &&
        identical(link_preview_content_kind(raw$content_type), "html") &&
        length(raw$content)
    ) {
      tryCatch(
        {
          html <- decode_markup(raw$content, raw$content_type)
          link_preview_extract_meta(
            read_markup(html, as_html = TRUE),
            final_url
          )
        },
        error = \(error) NULL
      )
    }
    payload <- link_preview_video_payload(
      final_url,
      original_url,
      mode,
      embed,
      meta
    )
    return(list(
      payload = payload,
      cached_page = NULL,
      copy = if (store_scalar_string(payload$html)) {
        link_preview_copy(
          payload,
          link_preview_html_markdown(payload$html, final_url),
          captured_at = raw$fetched_at,
          published_at = meta$published_at
        )
      }
    ))
  }

  if (raw$status_code < 200L || raw$status_code >= 400L) {
    note <- if (raw$status_code %in% c(401L, 403L)) {
      "This site requires opening the page in a browser."
    } else if (identical(raw$status_code, 404L)) {
      "This page wasn't found (HTTP 404)."
    } else if (identical(raw$status_code, 429L)) {
      "This site asked Rill to slow down. Open it directly instead."
    } else {
      paste0("This site returned HTTP ", raw$status_code, ".")
    }
    return(list(
      payload = link_preview_base_payload(
        url = final_url,
        original_url = original_url,
        mode = mode,
        title = host,
        kind = "page",
        can_peek = FALSE,
        note = note,
        ok = FALSE
      ),
      cached_page = NULL
    ))
  }

  kind <- link_preview_content_kind(raw$content_type)
  if (identical(kind, "image")) {
    raster_type <- if (!isTRUE(raw$too_large)) {
      queue_preview_raster_type(raw$content)
    } else {
      NULL
    }
    filename <- basename(sub("[?#].*$", "", final_url))
    title <- if (nzchar(filename) && !identical(filename, host)) {
      filename
    } else {
      "Image"
    }
    html <- if (identical(mode, "modal") && !is.null(raster_type)) {
      src <- paste0(
        "data:",
        raster_type,
        ";base64,",
        openssl::base64_encode(raw$content)
      )
      paste0(
        "<figure class=\"link-preview-figure\"><img src=\"",
        src,
        "\" alt=\"",
        htmltools::htmlEscape(title, attribute = TRUE),
        "\"></figure>"
      )
    }
    note <- if (identical(mode, "modal") && is.null(html)) {
      if (isTRUE(raw$too_large)) {
        "This image is too large to preview here."
      } else {
        "This image format can't be previewed safely here."
      }
    } else {
      "Image"
    }
    return(list(
      payload = link_preview_base_payload(
        url = final_url,
        original_url = original_url,
        mode = mode,
        title = title,
        kind = "image",
        can_peek = !isTRUE(raw$too_large),
        note = note,
        html = html
      ),
      cached_page = NULL
    ))
  }

  if (identical(kind, "text")) {
    text <- decode_markup(raw$content, raw$content_type)
    filename <- basename(sub("[?#].*$", "", final_url))
    title <- if (nzchar(filename) && !identical(filename, host)) {
      filename
    } else {
      host
    }
    is_md <- grepl("markdown", raw$content_type, ignore.case = TRUE) ||
      grepl("\\.(md|markdown|rmd)$", final_url, ignore.case = TRUE)
    html <- if (identical(mode, "modal") && nzchar(trimws(text))) {
      if (is_md) {
        preview_isolate_ids(as.character(render_document(list(
          markdown = text,
          source_url = final_url
        ))))
      } else {
        paste0("<pre><code>", htmltools::htmlEscape(text), "</code></pre>")
      }
    }
    payload <- link_preview_base_payload(
      url = final_url,
      original_url = original_url,
      mode = mode,
      title = title,
      description = shorten(trimws(gsub("[[:space:]]+", " ", text)), 280L),
      kind = "article",
      can_peek = TRUE,
      html = html
    )
    return(list(
      payload = payload,
      cached_page = NULL,
      copy = if (!is.null(html) && !isTRUE(raw$truncated)) {
        link_preview_copy(
          payload,
          if (is_md) text else link_preview_html_markdown(html, final_url),
          captured_at = raw$fetched_at
        )
      }
    ))
  }

  if (!identical(kind, "html")) {
    label <- link_preview_file_label(kind, raw$content_type)
    filename <- basename(sub("[?#].*$", "", final_url))
    title <- if (nzchar(filename) && !identical(filename, host)) {
      filename
    } else {
      label
    }
    return(list(
      payload = link_preview_base_payload(
        url = final_url,
        original_url = original_url,
        mode = mode,
        title = title,
        kind = "file",
        can_peek = FALSE,
        note = paste0(label, ". Open it in a new tab to view.")
      ),
      cached_page = NULL
    ))
  }

  html_text <- decode_markup(
    link_preview_trim_truncated_bytes(raw$content, raw$truncated),
    raw$content_type
  )
  doc <- read_markup(html_text, as_html = TRUE)
  meta <- link_preview_extract_meta(doc, final_url)
  cached_page <- if (!isTRUE(raw$truncated)) {
    list(
      html = html_text,
      url = final_url,
      content_type = raw$content_type,
      status_code = raw$status_code,
      fetched_at = raw$fetched_at,
      truncated = FALSE
    )
  }

  if (identical(mode, "card")) {
    return(list(
      payload = link_preview_base_payload(
        url = final_url,
        original_url = original_url,
        mode = "card",
        site = meta$site,
        title = meta$title,
        description = meta$description,
        author = meta$author,
        published = meta$published,
        kind = "article",
        can_peek = TRUE
      ),
      cached_page = cached_page
    ))
  }

  extracted <- tryCatch(
    link_preview_defuddle_html(html_text, final_url, config),
    error = \(error) NULL
  )
  if (is.null(extracted)) {
    extracted <- tryCatch(
      link_preview_extract_fallback_html(html_text, final_url),
      error = \(error) NULL
    )
  }

  if (!is.null(extracted)) {
    ext_meta <- extracted$metadata %||% list()
    title <- first_metadata_value(ext_meta$title, meta$title)
    site <- first_metadata_value(ext_meta$site, meta$site)
    author <- first_metadata_value(ext_meta$author, meta$author)
    if (is.na(author) || identical(author, site)) {
      author <- NULL
    }
    published <- meta$published
    published_at <- meta$published_at
    if (is.null(published)) {
      pub_iso <- first_publication_value(list(
        ext_meta$published,
        ext_meta$date
      ))
      if (!is.na(pub_iso)) {
        label <- format_story_time(pub_iso)
        if (nzchar(label)) {
          published <- label
          published_at <- pub_iso
        }
      }
    }
    reading_minutes <- max(1L, ceiling(extracted$word_count / 225))
    payload <- link_preview_base_payload(
      url = final_url,
      original_url = original_url,
      mode = "modal",
      site = site,
      title = link_preview_strip_site_suffix(title, site),
      description = meta$description,
      author = author,
      published = published,
      reading_minutes = reading_minutes,
      kind = "article",
      can_peek = TRUE,
      html = extracted$html
    )
    # Only the hosted service has the rest of a page that Rill cut short.
    whole <- !isTRUE(raw$truncated) || !is.null(extracted$captured_at)
    return(list(
      payload = payload,
      cached_page = cached_page,
      copy = if (whole) {
        link_preview_copy(
          payload,
          extracted$markdown,
          captured_at = extracted$captured_at %||% raw$fetched_at,
          published_at = published_at,
          producer = extracted$producer,
          producer_version = extracted$producer_version,
          metadata = ext_meta
        )
      }
    ))
  }

  list(
    payload = link_preview_base_payload(
      url = final_url,
      original_url = original_url,
      mode = "modal",
      site = meta$site,
      title = meta$title,
      description = meta$description,
      author = meta$author,
      published = meta$published,
      kind = "page",
      can_peek = FALSE,
      note = "Rill couldn't extract a clean reading view from this page."
    ),
    cached_page = cached_page
  )
}

link_preview_fetch_external <- function(
  url,
  mode = "card",
  config = list(
    defuddle_backend = "hosted",
    defuddle_base_url = "https://defuddle.md",
    defuddle_api_key = ""
  ),
  cached_page = NULL
) {
  embed <- video_embed_url(url)
  tryCatch(
    {
      raw <- if (
        !is.null(cached_page) &&
          identical(mode, "modal") &&
          !isTRUE(cached_page$truncated) &&
          is.character(cached_page$html)
      ) {
        list(
          status_code = cached_page$status_code %||% 200L,
          headers = list(),
          content_type = "text/html; charset=utf-8",
          content = charToRaw(enc2utf8(cached_page$html)),
          truncated = FALSE,
          too_large = FALSE,
          url = cached_page$url %||% url,
          fetched_at = cached_page$fetched_at
        )
      } else {
        link_preview_fetch_raw(url, mode = mode)
      }
      link_preview_build_from_response(raw, url, mode, config)
    },
    error = function(error) {
      if (!is.na(embed)) {
        return(list(
          payload = link_preview_video_payload(url, url, mode, embed),
          cached_page = NULL
        ))
      }
      note <- if (inherits(error, "rill_url_invalid")) {
        "Private or local addresses can't be previewed."
      } else if (inherits(error, "rill_redirect_limit")) {
        "This link redirected too many times."
      } else {
        "Rill couldn't reach this page."
      }
      list(
        payload = link_preview_base_payload(
          url = url,
          original_url = url,
          mode = mode,
          title = link_preview_host(url),
          kind = "page",
          can_peek = FALSE,
          note = note,
          ok = FALSE
        ),
        cached_page = NULL
      )
    }
  )
}

# Async worker & Shiny session controller -------------------------------------

link_preview_launch_worker <- function(
  url,
  mode,
  settings,
  cached_page,
  package_path
) {
  callr::r_bg(
    function(url, mode, settings, cached_page, package_path) {
      if (file.exists(file.path(package_path, "R", "link-preview.R"))) {
        pkgload::load_all(
          package_path,
          export_all = FALSE,
          helpers = FALSE,
          quiet = TRUE
        )
      } else {
        loadNamespace("rill", lib.loc = dirname(package_path))
      }
      ns <- asNamespace("rill")
      get("link_preview_fetch_external", ns)(
        url = url,
        mode = mode,
        config = settings,
        cached_page = cached_page
      )
    },
    args = list(url, mode, settings, cached_page, package_path),
    supervise = TRUE,
    user_profile = FALSE
  )
}

link_preview_fetch_async <- function(
  url,
  mode,
  config,
  cached_page = NULL
) {
  package_path <- getNamespaceInfo(asNamespace("rill"), "path")
  settings <- config[intersect(
    names(config),
    c("defuddle_backend", "defuddle_base_url", "defuddle_api_key")
  )]
  process <- link_preview_launch_worker(
    url,
    mode,
    settings,
    cached_page,
    package_path
  )
  started_at <- Sys.time()
  timeout <- if (identical(mode, "card")) 7 else 18
  list(
    process = process,
    started_at = started_at,
    timeout = timeout,
    poll = function() {
      if (!process$is_alive()) {
        result <- tryCatch(
          process$get_result(),
          error = \(error) list(payload = NULL, cached_page = NULL)
        )
        return(result %||% list(payload = NULL, cached_page = NULL))
      }
      elapsed <- as.numeric(difftime(Sys.time(), started_at, units = "secs"))
      if (elapsed >= timeout) {
        process$kill()
        return(list(
          payload = link_preview_base_payload(
            url = url,
            original_url = url,
            mode = mode,
            title = link_preview_host(url),
            kind = "page",
            can_peek = FALSE,
            note = "This page took too long to answer.",
            ok = FALSE
          ),
          cached_page = NULL
        ))
      }
      NULL
    },
    cancel = function() {
      if (process$is_alive()) {
        process$kill()
      }
      invisible(NULL)
    }
  )
}

link_preview_authorize_request <- function(
  store,
  reader_id,
  request,
  allowed_links_cache
) {
  if (!is.list(request)) {
    return(NULL)
  }
  request_id <- request$request_id
  mode <- request$mode
  source <- request$source %||% "article"
  if (
    !store_scalar_string(request_id) ||
      nchar(request_id) > 100L ||
      !isTRUE(mode %in% c("card", "modal")) ||
      !isTRUE(source %in% c("article", "newsletter"))
  ) {
    return(NULL)
  }

  if (identical(source, "newsletter")) {
    entry_id <- request$entry_id
    document_id <- request$document_id
    if (!store_scalar_string(entry_id) && !store_scalar_string(document_id)) {
      return(NULL)
    }
    selection <- newsletter_selection(store, reader_id, entry_id, document_id)
    doc <- if (store_scalar_string(selection$pinned %||% document_id)) {
      store_get_document_by_id(
        store,
        reader_id,
        selection$pinned %||% document_id
      )
    }
    entry <- if (store_scalar_string(selection$entry_id)) {
      store_get_entry(store, reader_id, selection$entry_id)
    }
    if (is.null(entry) && !is.null(doc)) {
      entry <- store_get_entry_for_document_pin(
        store,
        reader_id,
        doc$document_id
      )
    }
    if (is.null(entry)) {
      return(NULL)
    }
    return(list(
      request_id = request_id,
      mode = mode,
      source = "newsletter",
      entry = entry,
      document = doc,
      url = request$url %||% entry$url
    ))
  }

  document_id <- request$document_id
  url <- request$url
  if (
    !store_scalar_string(document_id) ||
      !store_scalar_string(url) ||
      nchar(url) > 4096L ||
      !grepl("^https?://", url, ignore.case = TRUE)
  ) {
    return(NULL)
  }

  allowed <- allowed_links_cache[[document_id]]
  if (is.null(allowed)) {
    doc <- store_get_document_by_id(store, reader_id, document_id)
    if (is.null(doc)) {
      return(NULL)
    }
    allowed <- document_rendered_links(doc)
    allowed_links_cache[[document_id]] <- allowed
    if (length(allowed_links_cache) > 16L) {
      rm(
        list = utils::head(
          names(allowed_links_cache),
          length(allowed_links_cache) - 16L
        ),
        envir = allowed_links_cache
      )
    }
  }
  if (!url %in% allowed) {
    return(NULL)
  }

  list(
    request_id = request_id,
    mode = mode,
    source = "article",
    document_id = document_id,
    url = url
  )
}

link_preview_server <- function(
  input,
  session,
  config,
  store,
  reader_id,
  fetch = link_preview_fetch_async,
  on_added = function(entry_id) NULL
) {
  state <- new.env(parent = emptyenv())
  state$allowed_links <- new.env(parent = emptyenv())
  state$card_cache <- list()
  state$modal_cache <- list()
  state$page_cache <- list()
  state$copies <- list()
  state$active <- list(card = NULL, modal = NULL)
  state$closed <- FALSE

  send_result <- function(request_id, payload) {
    if (state$closed || isTRUE(session$isClosed())) {
      return(invisible(NULL))
    }
    payload$request_id <- request_id
    session$sendCustomMessage("rill-link-preview", payload)
  }

  cancel_slot <- function(slot) {
    current <- state$active[[slot]]
    if (!is.null(current)) {
      state$active[[slot]] <- NULL
      tryCatch(current$job$cancel(), error = \(error) NULL)
    }
  }

  close_all <- function() {
    state$closed <- TRUE
    cancel_slot("card")
    cancel_slot("modal")
    state$card_cache <- list()
    state$modal_cache <- list()
    state$page_cache <- list()
    state$copies <- list()
    invisible(NULL)
  }

  cache_put <- function(cache, key, value, limit) {
    cache[[key]] <- NULL
    cache[[key]] <- value
    if (length(cache) > limit) {
      cache <- utils::tail(cache, limit)
    }
    cache
  }

  poll_slot <- function(slot, token) {
    if (state$closed || isTRUE(session$isClosed())) {
      cancel_slot(slot)
      return(invisible(NULL))
    }
    current <- state$active[[slot]]
    if (is.null(current) || !identical(current$token, token)) {
      return(invisible(NULL))
    }
    result <- tryCatch(current$job$poll(), error = \(error) NULL)
    if (is.null(result)) {
      later::later(
        rill_session_callback(session, \() poll_slot(slot, token)),
        0.05
      )
      return(invisible(NULL))
    }
    state$active[[slot]] <- NULL
    payload <- result$payload %||%
      link_preview_base_payload(
        url = current$url,
        original_url = current$url,
        mode = slot,
        title = link_preview_host(current$url),
        kind = "page",
        can_peek = FALSE,
        note = "Rill couldn't preview this page.",
        ok = FALSE
      )
    if (identical(slot, "modal")) {
      payload$can_add <- !is.null(result$copy)
      if (payload$can_add) {
        state$copies <- cache_put(state$copies, current$key, result$copy, 12L)
      }
    }
    if (isTRUE(payload$ok)) {
      if (identical(slot, "card")) {
        state$card_cache <- cache_put(
          state$card_cache,
          current$key,
          payload,
          40L
        )
      } else {
        state$modal_cache <- cache_put(
          state$modal_cache,
          current$key,
          payload,
          12L
        )
      }
    }
    if (!is.null(result$cached_page)) {
      state$page_cache <- cache_put(
        state$page_cache,
        current$key,
        result$cached_page,
        12L
      )
    }
    send_result(current$request_id, payload)
  }

  shiny::observeEvent(
    input$link_preview_cancel,
    {
      slot <- input$link_preview_cancel$mode %||% ""
      if (slot %in% c("card", "modal")) {
        cancel_slot(slot)
      }
    },
    ignoreInit = TRUE
  )

  # The request, when it's for a link in a story that the Reader can open.
  authorize <- function(request) {
    if (state$closed) {
      return(NULL)
    }
    authorized <- link_preview_authorize_request(
      store,
      reader_id,
      request,
      state$allowed_links
    )
    request_id <- if (is.list(request)) request$request_id
    if (is.null(authorized) && store_scalar_string(request_id)) {
      send_result(request_id, list(ok = FALSE, unauthorized = TRUE))
    }
    authorized
  }

  cache_key <- function(url) {
    digest::digest(sub("#.*$", "", url))
  }

  shiny::observeEvent(
    input$link_preview_add,
    {
      authorized <- authorize(input$link_preview_add)
      # A newsletter only links to stories that are in the Library already.
      if (!identical(authorized$source, "article")) {
        return()
      }
      added <- NULL
      result <- tryCatch(
        {
          added <- link_preview_add(
            store,
            reader_id,
            authorized$url,
            state$copies[[cache_key(authorized$url)]],
            authorized$document_id
          )
          if (is.null(added)) {
            list(
              ok = FALSE,
              expired = TRUE,
              message = paste(
                "Rill no longer has this page.",
                "Close it and open the link again."
              )
            )
          } else {
            link_preview_from_library(
              store,
              reader_id,
              store_get_entry(store, reader_id, added$entry_id),
              original_url = authorized$url
            )
          }
        },
        error = function(error) {
          telemetry_log(
            "warn",
            "link_preview.add_failed",
            list("error.type" = class(error)[[1L]])
          )
          list(ok = FALSE)
        }
      )
      send_result(authorized$request_id, result)
      if (isTRUE(added$created)) {
        on_added(added$entry_id)
      }
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$link_preview_request,
    {
      authorized <- authorize(input$link_preview_request)
      if (is.null(authorized)) {
        return()
      }

      if (identical(authorized$source, "newsletter")) {
        payload <- link_preview_from_library(
          store,
          reader_id,
          authorized$entry,
          document = authorized$document,
          mode = authorized$mode,
          original_url = authorized$url
        )
        send_result(authorized$request_id, payload)
        return()
      }

      library_entry <- link_preview_find_library_entry(
        store,
        reader_id,
        authorized$url
      )
      # Rill has nothing to show for a link without text, so it looks at the page.
      if (
        !is.null(library_entry) &&
          is.null(store_get_sent_link(store, reader_id, library_entry$entry_id))
      ) {
        payload <- link_preview_from_library(
          store,
          reader_id,
          library_entry,
          mode = authorized$mode,
          original_url = authorized$url
        )
        send_result(authorized$request_id, payload)
        return()
      }

      key <- cache_key(authorized$url)
      cached <- if (identical(authorized$mode, "card")) {
        state$card_cache[[key]]
      } else {
        state$modal_cache[[key]]
      }
      if (!is.null(cached)) {
        cached$original_url <- authorized$url
        cached$fragment <- link_preview_fragment(authorized$url)
        send_result(authorized$request_id, cached)
        return()
      }

      slot <- authorized$mode
      cancel_slot(slot)
      job <- tryCatch(
        fetch(
          authorized$url,
          slot,
          config,
          cached_page = if (identical(slot, "modal")) {
            state$page_cache[[key]]
          } else {
            NULL
          }
        ),
        error = \(error) NULL
      )
      if (is.null(job)) {
        send_result(
          authorized$request_id,
          link_preview_base_payload(
            url = authorized$url,
            original_url = authorized$url,
            mode = slot,
            title = link_preview_host(authorized$url),
            kind = "page",
            can_peek = FALSE,
            note = "Rill couldn't preview this page.",
            ok = FALSE
          )
        )
        return()
      }
      token <- rill_id(
        "link-preview",
        slot,
        authorized$request_id,
        stats::runif(1)
      )
      state$active[[slot]] <- list(
        token = token,
        request_id = authorized$request_id,
        url = authorized$url,
        key = key,
        job = job
      )
      poll_slot(slot, token)
    },
    ignoreInit = TRUE
  )

  list(close = close_all)
}
