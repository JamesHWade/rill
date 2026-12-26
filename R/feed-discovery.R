# Where sites keep a feed that their pages don't mention.
common_feed_paths <- c(
  "/feed",
  "/rss.xml",
  "/atom.xml",
  "/index.xml",
  "/feed.xml",
  "/feed.json"
)

# Reads the Feed behind whatever a Reader typed: a feed's address, a page that
# links to one, or just a site's name.
find_feed <- function(address) {
  for (url in feed_addresses(address)) {
    found <- fetch_feeds(unread_feeds(url))[[1L]]
    if (!inherits(found, "httr2_failure")) {
      break
    }
  }
  if (inherits(found, "rill_feed_not_advertised")) {
    guesses <- fetch_feeds(unread_feeds(
      xml2::url_absolute(common_feed_paths, found$page_url)
    ))
    found <- c(Filter(\(guess) !inherits(guess, "error"), guesses), list(found))
    found <- found[[1L]]
  }
  if (inherits(found, "httr2_failure")) {
    cli::cli_abort(
      "Rill could not connect to {.val {address}}. Check the address and try again.",
      class = "rill_feed_unreachable",
      parent = found
    )
  }
  if (inherits(found, "error")) {
    stop(found)
  }
  found
}

unread_feeds <- function(urls) {
  data.frame(
    feed_url = urls,
    etag = NA_character_,
    last_modified = NA_character_
  )
}

# Older sites may only answer over HTTP, so a bare name is tried both ways.
feed_addresses <- function(address) {
  address <- sub("^feed:(//)?", "", trimws(address), ignore.case = TRUE)
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*://", address)) {
    addresses <- address
  } else {
    addresses <- paste0(c("https://", "http://"), address)
  }
  # An email address would otherwise look like a site with a user name.
  if (
    grepl("[[:space:]]|^([a-z]+://)?[^/]*@", address, ignore.case = TRUE) ||
      !grepl("[.\u3002\uff0e\uff61]", address)
  ) {
    cli::cli_abort(
      "Enter the address of a feed or website, such as {.val example.com}.",
      class = "rill_url_invalid"
    )
  }
  addresses
}

advertised_feeds <- function(page_url, html) {
  if (!nzchar(trimws(html))) {
    return(data.frame(title = character(), url = character()))
  }
  document <- read_markup(html, as_html = TRUE)
  base_url <- xml_first_attr(document, "//base[@href]", "href")
  base_url <- public_absolute_url(base_url %||% page_url, page_url)
  links <- xml2::xml_find_all(document, "//link[@href and @type]")
  feeds <- data.frame(
    title = trimws(xml2::xml_attr(links, "title", default = "")),
    url = public_absolute_url(trimws(xml2::xml_attr(links, "href")), base_url)
  )
  type <- tolower(xml2::xml_attr(links, "type"))
  feeds <- feeds[
    grepl("rss|atom|feed[+]json", type) |
      # WordPress also advertises its API as JSON.
      (grepl("application/json", type) & grepl("feed[^/]*[.]json", feeds$url)),
  ]
  feeds <- feeds[!is.na(feeds$url), ]
  comments <- grepl(
    "comments? (feed|rss|atom)|/comments/|feed=comments",
    paste(feeds$title, feeds$url),
    ignore.case = TRUE
  )
  if (!all(comments)) {
    feeds <- feeds[!comments, ]
  }
  # The same stories are often offered in several formats. Without a title, only
  # the address can say so.
  untitled <- !nzchar(feeds$title)
  subject <- ifelse(
    untitled,
    gsub("\\brss2?\\b", "rss", tolower(feeds$url)),
    gsub("\\b[0-9.]+\\b", " ", tolower(feeds$title))
  )
  subject <- gsub(
    "\\b(rss|atom|rdf|json|xml|feed)\\b|[^[:alnum:]]+",
    " ",
    subject
  )
  feeds <- feeds[!duplicated(trimws(gsub(" +", " ", subject))), ]
  feeds[!duplicated(feeds$url), ]
}

discover_feed_url <- function(page_url, html) {
  feeds <- advertised_feeds(page_url, html)
  if (!nrow(feeds)) {
    cli::cli_abort(
      "No feed was found at {.url {page_url}}. Try the feed's own address.",
      class = "rill_feed_not_advertised",
      page_url = page_url
    )
  }
  if (nrow(feeds) > 1L) {
    # Titles are untrusted, so cli must not interpolate them.
    rlang::abort(
      c(
        "This site offers several feeds. Add the address of the one you want.",
        rlang::set_names(
          paste0(feeds$title, ifelse(nzchar(feeds$title), ": ", ""), feeds$url),
          "*"
        )
      ),
      class = "rill_feed_choice",
      feeds = feeds
    )
  }
  feeds$url
}
