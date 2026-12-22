# Builds a stand-in for fetch_feeds() that answers one Feed at a time.
fetch_each <- function(answer) {
  function(feeds) {
    lapply(seq_len(nrow(feeds)), function(index) {
      tryCatch(answer(as.list(feeds[index, , drop = FALSE])), error = identity)
    })
  }
}

unchanged_feed <- function(feed) {
  list(feed = list(feed_url = feed$feed_url), not_modified = TRUE)
}

published_feed <- function(
  ids,
  feed_url = "https://example.com/feed.xml",
  title = "Published feed",
  content = "Words",
  moved_from = character(),
  etag = NA_character_
) {
  items <- sprintf(
    paste0(
      "<item><guid>%s</guid><title>Story %s</title>",
      "<link>https://example.com/%s</link>",
      "<description>%s</description></item>"
    ),
    ids,
    ids,
    ids,
    content
  )
  published <- parse_feed_document(
    paste0(
      "<rss><channel><title>",
      title,
      "</title><link>https://example.com</link>",
      paste(items, collapse = ""),
      "</channel></rss>"
    ),
    feed_url,
    headers = list(etag = etag)
  )
  published$moved_from <- moved_from
  published
}
