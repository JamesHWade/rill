# Many feeds declare their encoding only in the XML prolog, which httr2 ignores.
decode_markup <- function(body, content_type = "") {
  charset <- regmatches(
    content_type,
    regexec("charset=\"?([^;\"[:space:]]+)", content_type, ignore.case = TRUE)
  )[[1L]]
  bom <- as.integer(utils::head(body, 2L))
  encoding <- if (length(charset)) {
    charset[[2L]]
  } else if (
    identical(bom, c(0xFFL, 0xFEL)) || identical(bom, c(0xFEL, 0xFFL))
  ) {
    "UTF-16"
  } else {
    opening <- rawToChar(utils::head(body[body != as.raw(0L)], 1024L))
    declared <- regmatches(
      opening,
      regexec(
        paste0(
          "(?:^[^<]*<[?]xml[^>]*encoding=|<meta[^>]*charset=)",
          "[\"']?([A-Za-z0-9._-]+)"
        ),
        opening,
        ignore.case = TRUE,
        perl = TRUE,
        useBytes = TRUE
      )
    )[[1L]]
    if (length(declared)) declared[[2L]] else "UTF-8"
  }
  # iconv() reads the raw bytes directly; readBin() would stop at the first
  # NUL byte, which UTF-16 text contains in nearly every character.
  decode <- function(from, sub = NA) {
    tryCatch(
      iconv(list(body), from = from, to = "UTF-8", sub = sub),
      error = \(error) NA_character_
    )
  }
  text <- decode(encoding)
  if (is.na(text)) {
    text <- decode("UTF-8", sub = "\ufffd")
    damaged <- gregexpr("\ufffd", text, fixed = TRUE)[[1L]]
    # A few damaged bytes are worth marking; when most of the accented text is
    # damaged, the document is really Windows-1252.
    if (sum(damaged > 0L) > sum(body > as.raw(0x7F)) / 2) {
      latin <- decode("windows-1252")
      text <- if (is.na(latin)) text else latin
    }
  }
  sub("^\ufeff", "", text)
}

response_markup <- function(response) {
  decode_markup(
    httr2::resp_body_raw(response),
    httr2::resp_header(response, "content-type") %||% ""
  )
}

looks_like_feed <- function(response, body) {
  is_obvious_html <- grepl(
    "^\\s*(?:<\\?xml[^>]*>\\s*)?(?:<!doctype\\s+html(?:\\s|>)|<html(?:\\s|>))",
    body,
    ignore.case = TRUE,
    perl = TRUE
  )
  if (is_obvious_html) {
    return(FALSE)
  }

  content_type <- tolower(httr2::resp_header(response, "content-type") %||% "")
  if (grepl("(rss|atom|rdf|xml)", content_type)) {
    return(TRUE)
  }
  grepl(
    "^\\s*<\\?xml|^\\s*<(rss|feed|rdf:RDF)(\\s|>)",
    body,
    ignore.case = TRUE
  )
}

# xml2 treats a string without `<` or `>` as a URL or file path and reads it.
# Response bodies and feed fields are untrusted, so always parse them as text.
read_markup <- function(text, as_html = FALSE) {
  bytes <- charToRaw(enc2utf8(text))
  if (as_html) {
    xml2::read_html(bytes, encoding = "UTF-8")
  } else {
    xml2::read_xml(bytes, encoding = "UTF-8")
  }
}

# Published XML is often slightly broken, and one stray character shouldn't cost
# the reader the whole document. Strict parsing goes first, so well-formed
# documents are never altered.
read_lenient_xml <- function(text) {
  tryCatch(
    read_markup(text),
    error = function(error) {
      tryCatch(
        read_markup(repair_xml(text)),
        error = \(repair_error) stop(error)
      )
    }
  )
}

repair_xml <- function(xml) {
  xml <- gsub("[\\x01-\\x08\\x0B\\x0C\\x0E-\\x1F]", "", xml, perl = TRUE)
  xml <- sub("^[^<]+", "", xml)
  # Sites sometimes append scripts or error messages to the document.
  xml <- sub(
    "(?s)^(.*</(?:rss|feed|opml|[A-Za-z]+:RDF)\\s*>).*$",
    "\\1",
    xml,
    perl = TRUE
  )
  # CDATA sections hold text as published, so only what surrounds them changes.
  pieces <- strsplit(xml, "<![CDATA[", fixed = TRUE)[[1L]]
  end <- regexpr("]]>", pieces, fixed = TRUE)
  end[c(1L, which(end < 0L))] <- -2L
  cdata <- substr(pieces, 1L, end + 2L)
  markup <- gsub("]]>", "]]&gt;", substring(pieces, end + 3L), fixed = TRUE)
  names <- unique(unlist(regmatches(
    markup,
    gregexpr("&[A-Za-z][A-Za-z0-9]*;", markup)
  )))
  for (name in setdiff(names, c("&amp;", "&lt;", "&gt;", "&quot;", "&apos;"))) {
    character <- xml2::xml_text(read_markup(
      paste0("<p>", name, "</p>"),
      as_html = TRUE
    ))
    if (!identical(character, name)) {
      markup <- gsub(name, character, markup, fixed = TRUE)
    }
  }
  markup <- gsub(
    "&(?!(?:amp|lt|gt|quot|apos|#[0-9]+|#x[0-9A-Fa-f]+);)",
    "&amp;",
    markup,
    perl = TRUE
  )
  opening <- ifelse(nzchar(cdata), "<![CDATA[", "")
  paste0(opening, cdata, markup, collapse = "")
}

discover_feed_url <- function(page_url, html) {
  document <- read_markup(html, as_html = TRUE)
  link <- xml2::xml_find_first(
    document,
    paste0(
      "//link[contains(translate(@type, 'ABCDEFGHIJKLMNOPQRSTUVWXYZ',",
      " 'abcdefghijklmnopqrstuvwxyz'), 'rss') or ",
      "contains(translate(@type, 'ABCDEFGHIJKLMNOPQRSTUVWXYZ',",
      " 'abcdefghijklmnopqrstuvwxyz'), 'atom')][@href][1]"
    )
  )
  if (inherits(link, "xml_missing")) {
    cli::cli_abort("The page does not advertise an RSS or Atom feed.")
  }
  validate_public_http_url(xml2::url_absolute(
    xml2::xml_attr(link, "href"),
    page_url
  ))
}

# These lookups name no namespaces, which saves xml2 from listing the whole
# document's every time.
xml_first_text <- function(node, xpath) {
  match <- xml2::xml_find_first(node, xpath, ns = character())
  if (inherits(match, "xml_missing")) {
    return(NA_character_)
  }
  value <- trimws(xml2::xml_text(match))
  if (nzchar(value)) value else NA_character_
}

# XPath unions return nodes in document order, not in the order written, so
# preferred fields are looked up one expression at a time.
xml_first_text_of <- function(node, xpaths) {
  for (xpath in xpaths) {
    value <- xml_first_text(node, xpath)
    if (!is.na(value)) {
      return(value)
    }
  }
  NA_character_
}

xml_first_attr <- function(node, xpath, attribute) {
  match <- xml2::xml_find_first(node, xpath, ns = character())
  if (inherits(match, "xml_missing")) {
    return(NA_character_)
  }
  value <- trimws(xml2::xml_attr(match, attribute) %||% "")
  if (nzchar(value)) value else NA_character_
}

plain_summary <- function(value, max_chars = 360L) {
  if (is.null(value) || length(value) == 0L || is.na(value) || !nzchar(value)) {
    return(NA_character_)
  }
  text <- tryCatch(
    xml2::xml_text(xml2::read_html(paste0("<div>", value, "</div>"))),
    error = function(error) gsub("<[^>]+>", " ", value)
  )
  text <- trimws(gsub("\\s+", " ", text))
  if (nchar(text) > max_chars) {
    paste0(substr(text, 1L, max_chars - 1L), "\u2026")
  } else {
    text
  }
}

rfc822_zone_minutes <- function(zone) {
  if (grepl("^[+-][0-9]{4}$", zone)) {
    sign <- if (startsWith(zone, "-")) -1L else 1L
    hours <- as.integer(substr(zone, 2L, 3L))
    minutes <- as.integer(substr(zone, 4L, 5L))
    return(sign * (hours * 60L + minutes))
  }
  zones <- c(
    GMT = 0L,
    UT = 0L,
    UTC = 0L,
    Z = 0L,
    EST = -300L,
    EDT = -240L,
    CST = -360L,
    CDT = -300L,
    MST = -420L,
    MDT = -360L,
    PST = -480L,
    PDT = -420L
  )
  if (!nzchar(zone)) 0L else unname(zones[zone])
}

# parsedate ignores RFC 822 offsets such as `-0700`, which RSS pubDates use.
parse_rfc822_date <- function(value) {
  pattern <- paste0(
    "^\\s*(?:[A-Za-z]+,?\\s+)?([0-9]{1,2})\\s+([A-Za-z]{3})[A-Za-z]*\\.?\\s+",
    "([0-9]{4}|[0-9]{2})\\s+([0-9]{1,2}):([0-9]{2})(?::([0-9]{2}))?",
    "\\s*([+-][0-9]{4}|[A-Za-z]{1,3})?\\s*$"
  )
  parts <- regmatches(value, regexec(pattern, value, perl = TRUE))[[1L]]
  missing <- as.POSIXct(NA_real_, tz = "UTC")
  if (!length(parts)) {
    return(missing)
  }
  month <- match(tolower(parts[[3L]]), tolower(month.abb))
  offset <- rfc822_zone_minutes(toupper(parts[[8L]]))
  if (is.na(month) || is.na(offset)) {
    return(missing)
  }
  year <- as.integer(parts[[4L]])
  if (year < 100L) {
    year <- year + if (year < 50L) 2000L else 1900L
  }
  local <- ISOdatetime(
    year,
    month,
    as.integer(parts[[2L]]),
    as.integer(parts[[5L]]),
    as.integer(parts[[6L]]),
    if (nzchar(parts[[7L]])) as.integer(parts[[7L]]) else 0L,
    tz = "UTC"
  )
  local - offset * 60
}

parse_feed_date <- function(value) {
  if (is.null(value) || length(value) == 0L || is.na(value) || !nzchar(value)) {
    return(NA_character_)
  }
  parsed <- parse_rfc822_date(value)
  if (is.na(parsed)) {
    parsed <- suppressWarnings(parsedate::parse_date(value))
  }
  if (is.na(parsed)) {
    return(NA_character_)
  }
  # An explicit time keeps midnight values from parsing as bare dates.
  format(parsed, "%Y-%m-%d %H:%M:%S", tz = "UTC", usetz = TRUE)
}

empty_entries <- function() {
  data.frame(
    entry_id = character(),
    feed_id = character(),
    external_id = character(),
    url = character(),
    canonical_url = character(),
    title = character(),
    author = character(),
    summary = character(),
    feed_content = character(),
    preview_image_url = character(),
    preview_image_alt = character(),
    published_at = character(),
    inserted_at = character(),
    content_hash = character(),
    stringsAsFactors = FALSE
  )
}

# RSS channels often carry an `atom:link rel="self"` before their `<link>`.
rss_link_xpath <- paste0(
  "./*[local-name()='link' and ",
  "namespace-uri()!='http://www.w3.org/2005/Atom'][1]"
)

# An archive feed can list everything a site ever published. Later polls only
# need its newest items, which most feeds list first.
feed_max_items <- 500L

newest_feed_items <- function(items, date_xpaths) {
  if (length(items) <= feed_max_items) {
    return(items)
  }
  ends <- vapply(
    c(1L, length(items)),
    \(index) parse_feed_date(xml_first_text_of(items[[index]], date_xpaths)),
    character(1)
  )
  if (!anyNA(ends) && ends[[1L]] < ends[[2L]]) {
    utils::tail(items, feed_max_items)
  } else {
    utils::head(items, feed_max_items)
  }
}

parse_feed_document <- function(xml, feed_url, headers = list()) {
  document <- read_lenient_xml(xml)
  is_atom <- identical(xml2::xml_name(document), "feed")
  channel <- xml2::xml_find_first(
    document,
    "/*[local-name()='rss' or local-name()='RDF']/*[local-name()='channel']"
  )
  if (!is_atom && inherits(channel, "xml_missing")) {
    cli::cli_abort(
      "The document is not an RSS or Atom feed.",
      class = "rill_feed_unsupported_document"
    )
  }
  items <- if (is_atom) {
    xml2::xml_find_all(
      document,
      "/*[local-name()='feed']/*[local-name()='entry']"
    )
  } else {
    xml2::xml_find_all(
      document,
      paste0(
        "/*[local-name()='rss']/*[local-name()='channel']/*[local-name()='item']",
        " | /*[local-name()='RDF']/*[local-name()='item']"
      )
    )
  }

  date_xpaths <- c(
    "./*[local-name()='pubDate'][1]",
    "./*[local-name()='published'][1]",
    "./*[local-name()='updated'][1]",
    "./*[local-name()='date'][1]"
  )
  items <- newest_feed_items(items, date_xpaths)

  feed_title <- if (is_atom) {
    xml_first_text(
      document,
      "/*[local-name()='feed']/*[local-name()='title'][1]"
    )
  } else {
    xml_first_text(
      channel,
      "./*[local-name()='title'][1]"
    )
  }
  site_url <- if (is_atom) {
    xml_first_attr(
      document,
      "/*[local-name()='feed']/*[local-name()='link'][@rel='alternate' or not(@rel)][1]",
      "href"
    )
  } else {
    xml_first_text(channel, rss_link_xpath)
  }
  if (!is.na(site_url)) {
    site_url <- xml2::url_absolute(site_url, feed_url)
  }

  feed_id <- rill_id("feed", feed_url)
  entry_rows <- lapply(items, function(item) {
    title <- xml_first_text(item, "./*[local-name()='title'][1]")
    url <- if (is_atom) {
      xml_first_attr(
        item,
        "./*[local-name()='link'][@rel='alternate' or not(@rel)][1]",
        "href"
      )
    } else {
      xml_first_text(item, rss_link_xpath) %||%
        xml_first_text(
          item,
          paste0(
            "./*[local-name()='guid'][not(@isPermaLink='false')]",
            "[starts-with(normalize-space(.), 'http')][1]"
          )
        )
    }
    if (!is.na(url)) {
      url <- xml2::url_absolute(url, feed_url)
    }

    external_id <- xml_first_text(
      item,
      "./*[local-name()='guid' or local-name()='id'][1]"
    )
    if (is.na(external_id)) {
      external_id <- xml_first_text(
        item,
        "./@*[local-name()='about' and namespace-uri()='http://www.w3.org/1999/02/22-rdf-syntax-ns#']"
      )
    }
    published_raw <- xml_first_text_of(item, date_xpaths)
    author <- xml_first_text_of(
      item,
      c(
        "./*[local-name()='author']/*[local-name()='name'][1]",
        "./*[local-name()='creator'][1]",
        "./*[local-name()='author'][not(*)][1]"
      )
    )
    # Media RSS also uses `content`, but carries no text.
    content <- xml_first_text_of(
      item,
      c(
        "./*[local-name()='encoded'][1]",
        paste0(
          "./*[local-name()='content' and ",
          "namespace-uri()!='http://search.yahoo.com/mrss/'][1]"
        ),
        "./*[local-name()='description'][1]",
        "./*[local-name()='summary'][1]"
      )
    )

    if (is.na(url) || !nzchar(url)) {
      return(NULL)
    }
    external_id <- external_id %||% url
    if (is.na(external_id) || !nzchar(external_id)) {
      external_id <- url
    }
    if (is.na(title) || !nzchar(title)) {
      title <- "Untitled"
    }
    published_at <- parse_feed_date(published_raw)
    preview <- entry_preview_image(content, url, item)

    data.frame(
      entry_id = rill_id("entry", feed_id, external_id),
      feed_id = feed_id,
      external_id = external_id,
      url = url,
      canonical_url = NA_character_,
      title = title,
      author = author,
      summary = plain_summary(content),
      feed_content = content,
      preview_image_url = preview$url,
      preview_image_alt = preview$alt,
      published_at = published_at,
      inserted_at = utc_now(),
      content_hash = rill_id("content", content %||% "", title),
      stringsAsFactors = FALSE
    )
  })
  entry_rows <- Filter(Negate(is.null), entry_rows)
  entries <- if (length(entry_rows)) {
    do.call(rbind, entry_rows)
  } else {
    empty_entries()
  }

  feed <- list(
    feed_id = feed_id,
    feed_url = feed_url,
    site_url = site_url,
    title = if (is.na(feed_title)) feed_url else feed_title,
    etag = headers$etag %||% NA_character_,
    last_modified = headers$last_modified %||% NA_character_,
    poll_status = "ok",
    last_polled_at = utc_now()
  )

  list(feed = feed, entries = entries)
}

fetch_feed <- function(url) {
  result <- fetch_feeds(data.frame(
    feed_url = url,
    etag = NA_character_,
    last_modified = NA_character_
  ))[[1L]]
  if (inherits(result, "error")) {
    stop(result)
  }
  result
}

# Returns one result per Feed: what it published, or the condition that stopped
# it, so one broken Feed never affects the others.
fetch_feeds <- function(feeds) {
  telemetry_local_span("feed.fetch")
  headers <- lapply(seq_len(nrow(feeds)), function(index) {
    validators <- list(
      `If-None-Match` = feeds$etag[[index]],
      `If-Modified-Since` = feeds$last_modified[[index]]
    )
    Filter(store_scalar_string, validators)
  })
  lapply(fetch_public(feeds$feed_url, headers), function(fetched) {
    if (inherits(fetched, "error")) {
      return(fetched)
    }
    tryCatch(read_fetched_feed(fetched), error = identity)
  })
}

read_fetched_feed <- function(fetched) {
  if (identical(httr2::resp_status(fetched$response), 304L)) {
    return(list(
      feed = list(feed_url = fetched$url),
      not_modified = TRUE,
      moved_from = fetched$moved_from
    ))
  }
  body <- response_markup(fetched$response)
  discovered <- !looks_like_feed(fetched$response, body)
  if (discovered) {
    fetched <- fetch_public(discover_feed_url(
      httr2::resp_url(fetched$response),
      body
    ))[[1L]]
    if (inherits(fetched, "error")) {
      stop(fetched)
    }
    body <- response_markup(fetched$response)
    if (!looks_like_feed(fetched$response, body)) {
      cli::cli_abort("The discovered URL did not return RSS or Atom XML.")
    }
  }

  parsed <- parse_feed_document(
    body,
    feed_url = fetched$url,
    headers = list(
      etag = httr2::resp_header(fetched$response, "etag"),
      last_modified = httr2::resp_header(fetched$response, "last-modified")
    )
  )
  c(
    parsed,
    list(
      not_modified = FALSE,
      moved_from = fetched$moved_from,
      discovered = discovered
    )
  )
}

ingest_feed_url <- function(store, reader_id, url, folder = NULL) {
  saved <- store_save_fetched_feed(store, fetch_feed(url))
  store_subscribe_feed(store, reader_id, saved$feed_id, folder = folder)
  saved
}
