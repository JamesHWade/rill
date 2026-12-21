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
  if (looks_like_json_feed(body)) {
    return(TRUE)
  }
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

# Minutes east of UTC. Ambiguous names take their most common meaning in feeds.
feed_time_zones <- c(
  GMT = 0L,
  UT = 0L,
  UTC = 0L,
  Z = 0L,
  WET = 0L,
  WEST = 60L,
  BST = 60L,
  CET = 60L,
  MET = 60L,
  CEST = 120L,
  MEST = 120L,
  EET = 120L,
  SAST = 120L,
  EEST = 180L,
  MSK = 180L,
  IST = 330L,
  HKT = 480L,
  SGT = 480L,
  AWST = 480L,
  JST = 540L,
  KST = 540L,
  AEST = 600L,
  AEDT = 660L,
  NZST = 720L,
  NZDT = 780L,
  NST = -210L,
  NDT = -150L,
  AST = -240L,
  ADT = -180L,
  EST = -300L,
  EDT = -240L,
  CST = -360L,
  CDT = -300L,
  MST = -420L,
  MDT = -360L,
  PST = -480L,
  PDT = -420L,
  AKST = -540L,
  AKDT = -480L,
  HST = -600L
)

rfc822_zone_minutes <- function(zone) {
  if (!nzchar(zone)) {
    return(0L)
  }
  if (!grepl("[0-9]", zone)) {
    return(unname(feed_time_zones[zone]))
  }
  digits <- gsub("[^0-9]", "", zone)
  minutes <- as.integer(substr(digits, 1L, 2L)) *
    60L +
    as.integer(substr(digits, 3L, 4L))
  if (grepl("-", zone, fixed = TRUE)) -minutes else minutes
}

# parsedate ignores RFC 822 offsets such as `-0700`, which RSS pubDates use.
parse_rfc822_date <- function(value) {
  pattern <- paste0(
    "^\\s*(?:[A-Za-z]+,?\\s+)?([0-9]{1,2})\\s+([A-Za-z]{3})[A-Za-z]*\\.?\\s+",
    "([0-9]{4}|[0-9]{2})\\s+([0-9]{1,2}):([0-9]{2})(?::([0-9]{2}))?",
    "\\s*((?:GMT|UTC)?[+-][0-9]{2}:?[0-9]{2}|[A-Za-z]{1,5})?\\s*$"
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
  # parsedate reads "0000-00-00" as today and skips over the names of zones.
  if (is.na(parsed) && !startsWith(value, "0000")) {
    zone <- feed_time_zones[sub("^.*[0-9] ?", "", value)] %||% 0L
    parsed <- suppressWarnings(parsedate::parse_date(value)) - unname(zone) * 60
  }
  # A story from the future would stay above everything else, so it sorts by the
  # time Rill found it until its date has come.
  if (is.na(parsed) || parsed > Sys.time()) {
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

# An archive feed can list everything a site ever published. Later polls only
# need its newest items, which most feeds list first.
feed_max_items <- 500L

newest_feed_items <- function(items, published) {
  if (length(items) <= feed_max_items) {
    return(items)
  }
  ends <- vapply(
    items[c(1L, length(items))],
    \(item) parse_feed_date(published(item)),
    character(1)
  )
  if (!anyNA(ends) && ends[[1L]] < ends[[2L]]) {
    utils::tail(items, feed_max_items)
  } else {
    utils::head(items, feed_max_items)
  }
}

# Feeds are untrusted, and an address such as `javascript:` would run in the app.
web_address <- function(value, base_url) {
  if (is.na(value %||% NA)) {
    return(NA_character_)
  }
  url <- xml2::url_absolute(value, base_url)
  if (grepl("^https?://[^/]", url, ignore.case = TRUE)) url else NA_character_
}

xml_bases <- function(node) {
  xml2::xml_text(xml2::xml_find_all(
    node,
    "ancestor-or-self::*/@xml:base",
    ns = character()
  ))
}

xml_base_url <- function(node, base_url) {
  Reduce(
    \(outer, inner) xml2::url_absolute(inner, outer),
    xml_bases(node),
    base_url
  )
}

read_xml_feed <- function(text, feed_url) {
  document <- read_lenient_xml(text)
  is_atom <- identical(xml2::xml_name(document), "feed")
  channel <- if (is_atom) {
    document
  } else {
    xml2::xml_find_first(
      document,
      "/*[local-name()='rss' or local-name()='RDF']/*[local-name()='channel']"
    )
  }
  if (inherits(channel, "xml_missing")) {
    cli::cli_abort(
      "The document is not an RSS or Atom feed.",
      class = "rill_feed_unsupported_document"
    )
  }
  items <- xml2::xml_find_all(
    document,
    if (is_atom) {
      "/*/*[local-name()='entry']"
    } else {
      paste0(
        "/*[local-name()='rss']/*[local-name()='channel']/*[local-name()='item']",
        " | /*[local-name()='RDF']/*[local-name()='item']"
      )
    }
  )
  site_url <- web_address(
    xml_link(channel, is_atom),
    xml_base_url(channel, feed_url)
  )
  # RSS has no rule for relative links, and many feeds are hosted elsewhere.
  base_url <- if (is_atom) feed_url else site_url %||% feed_url
  list(
    title = xml_title(channel, is_atom),
    site_url = site_url,
    items = lapply(
      newest_feed_items(items, xml_published),
      \(item) read_xml_item(item, is_atom, base_url)
    )
  )
}

xml_link <- function(node, is_atom) {
  if (is_atom) {
    return(xml_first_attr(
      node,
      "./*[local-name()='link'][@rel='alternate' or not(@rel)][1]",
      "href"
    ))
  }
  # RSS channels often carry an `atom:link rel="self"` before their `<link>`.
  xml_first_text(
    node,
    paste0(
      "./*[local-name()='link' and ",
      "namespace-uri()!='http://www.w3.org/2005/Atom'][1]"
    )
  )
}

xml_title <- function(node, is_atom) {
  xpath <- "./*[local-name()='title'][1]"
  title <- xml_first_text(node, xpath)
  # Atom says whether a title holds markup, so `<` can be meant literally.
  if (is_atom && !xml_first_attr(node, xpath, "type") %in% c("html", "xhtml")) {
    title <- gsub("<", "&lt;", title, fixed = TRUE)
  }
  title
}

xml_published <- function(item) {
  xml_first_text_of(
    item,
    c(
      "./*[local-name()='pubDate'][1]",
      "./*[local-name()='published'][1]",
      "./*[local-name()='updated'][1]",
      "./*[local-name()='date'][1]"
    )
  )
}

read_xml_item <- function(item, is_atom, base_url) {
  item_base <- xml_base_url(item, base_url)
  url <- web_address(xml_link(item, is_atom), item_base) %||%
    web_address(
      xml_first_text(
        item,
        paste0(
          "./*[local-name()='id' or ",
          "(local-name()='guid' and not(@isPermaLink='false'))]",
          "[starts-with(normalize-space(.), 'http')][1]"
        )
      ),
      item_base
    )
  content <- xml_content(item, base_url)
  attachments <- xml2::xml_find_all(
    item,
    paste0(
      "./*[local-name()='enclosure'] | ",
      "./*[local-name()='link' and @rel='enclosure'] | ",
      ".//*[local-name()='content' and ",
      "namespace-uri()='http://search.yahoo.com/mrss/']"
    ),
    ns = character()
  )
  addresses <- xml2::xml_attr(attachments, "url")
  addresses[is.na(addresses)] <- xml2::xml_attr(attachments, "href")[is.na(
    addresses
  )]
  types <- xml2::xml_attr(attachments, "type")
  types[is.na(types)] <- xml2::xml_attr(attachments, "medium")[is.na(types)]

  list(
    external_id = xml_first_text_of(
      item,
      c(
        "./*[local-name()='guid' or local-name()='id'][1]",
        paste0(
          "./@*[local-name()='about' and ",
          "namespace-uri()='http://www.w3.org/1999/02/22-rdf-syntax-ns#']"
        )
      )
    ),
    url = url,
    title = xml_title(item, is_atom),
    author = xml_first_text_of(
      item,
      c(
        "./*[local-name()='author']/*[local-name()='name'][1]",
        "./*[local-name()='creator'][1]",
        "./*[local-name()='author'][not(*)][1]"
      )
    ),
    published = xml_published(item),
    content = content,
    preview = entry_preview_image(content, url %||% item_base, item),
    media = first_media(addresses, types, item_base)
  )
}

xml_content <- function(item, base_url) {
  # Media RSS names a file `content`, and describes it in plain text.
  xpaths <- c(
    "./*[local-name()='encoded'][1]",
    paste0(
      "./*[local-name()='content' and ",
      "namespace-uri()!='http://search.yahoo.com/mrss/'][1]"
    ),
    "./*[local-name()='description'][1]",
    "./*[local-name()='summary'][1]",
    "./*[local-name()='group']/*[local-name()='description'][1]"
  )
  for (xpath in xpaths) {
    node <- xml2::xml_find_first(item, xpath, ns = character())
    content <- if (inherits(node, "xml_missing")) "" else node_html(node)
    if (!nzchar(content)) {
      next
    }
    if (length(xml_bases(node))) {
      content <- absolute_links(content, xml_base_url(node, base_url))
    }
    return(content)
  }
  NA_character_
}

parse_feed_document <- function(text, feed_url, headers = list()) {
  feed <- if (looks_like_json_feed(text)) {
    read_json_feed(text, feed_url)
  } else {
    read_xml_feed(text, feed_url)
  }
  feed_id <- rill_id("feed", feed_url)
  entries <- lapply(
    feed$items,
    \(item) feed_entry(item, feed_id, feed$site_url %||% feed_url)
  )
  entries <- Filter(Negate(is.null), entries)
  columns <- names(empty_entries())
  list(
    feed = list(
      feed_id = feed_id,
      feed_url = feed_url,
      site_url = feed$site_url,
      title = title_text(feed$title) %||% feed_url,
      etag = headers$etag %||% NA_character_,
      last_modified = headers$last_modified %||% NA_character_,
      poll_status = "ok",
      last_polled_at = utc_now()
    ),
    entries = as.data.frame(lapply(
      stats::setNames(columns, columns),
      \(column) vapply(entries, `[[`, character(1), column)
    ))
  )
}

feed_entry <- function(item, feed_id, site_url) {
  link <- item$url %||% item$media$url
  if (is.na(item$title %||% item$content %||% link %||% NA)) {
    return(NULL)
  }
  # An episode or note without a page of its own still belongs in the Library.
  url <- link %||% site_url
  content <- content_with_player(
    item$content,
    item$media,
    url,
    poster = item$preview$url
  )
  text <- readable_text(content)
  title <- title_text(item$title) %||% opening_words(text) %||% "Untitled"
  external_id <- item$external_id %||%
    link %||%
    rill_id("item", title, item$published, text)

  list(
    entry_id = rill_id("entry", feed_id, external_id),
    feed_id = feed_id,
    external_id = external_id,
    url = url,
    canonical_url = NA_character_,
    title = title,
    author = item$author,
    summary = shorten(text, 360L),
    feed_content = content,
    preview_image_url = item$preview$url,
    preview_image_alt = item$preview$alt,
    published_at = parse_feed_date(item$published),
    inserted_at = utc_now(),
    content_hash = rill_id("content", content %||% "", title)
  )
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
      cli::cli_abort("The feed that this page links to could not be read.")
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
