looks_like_json_feed <- function(text) {
  grepl("^\\s*\\{", text) && grepl("jsonfeed.org", text, fixed = TRUE)
}

json_text <- function(value) {
  if (length(value) != 1L || is.list(value) || is.na(value)) {
    return(NA_character_)
  }
  # Some sites publish numeric IDs, which would otherwise read "1.7e+09".
  text <- if (is.numeric(value)) {
    format(value, scientific = FALSE, digits = 15L)
  } else {
    trimws(as.character(value))
  }
  if (nzchar(text)) text else NA_character_
}

read_json_feed <- function(text, feed_url) {
  feed <- jsonlite::parse_json(text)
  site_url <- web_address(json_text(feed$home_page_url), feed_url)
  base_url <- site_url %||% feed_url
  items <- newest_feed_items(
    feed$items,
    \(item) json_text(item$date_published)
  )
  list(
    title = json_text(feed$title),
    site_url = site_url,
    items = lapply(items, function(item) {
      url <- web_address(json_text(item$url), base_url) %||%
        web_address(json_text(item$external_url), base_url)
      content <- json_text(item$content_html) %||%
        text_as_html(json_text(item$content_text) %||% json_text(item$summary))
      image <- entry_preview_url(
        json_text(item$image) %||% json_text(item$banner_image),
        url %||% base_url
      )
      attachments <- item$attachments
      list(
        external_id = json_text(item$id),
        url = url,
        title = json_text(item$title),
        author = json_text(
          c(item$authors, feed$authors, list(item$author))[[1L]]$name
        ),
        published = json_text(item$date_published) %||%
          json_text(item$date_modified),
        content = content,
        preview = if (is.na(image)) {
          entry_preview_image(content, url %||% base_url)
        } else {
          list(url = image, alt = "")
        },
        media = first_media(
          vapply(attachments, \(file) json_text(file$url), character(1)),
          vapply(attachments, \(file) json_text(file$mime_type), character(1)),
          base_url
        )
      )
    })
  )
}
