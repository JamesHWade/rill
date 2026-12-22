# The words a Reader would see, without the pieces a page keeps out of sight.
readable_text <- function(html) {
  if (is.na(html %||% NA)) {
    return(NA_character_)
  }
  # Paragraphs and list items often touch in the markup.
  html <- gsub(
    paste0(
      "(</?(?:address|article|aside|blockquote|br|caption|dd|details|div|dl|",
      "dt|figcaption|figure|footer|h[1-6]|header|hr|li|main|nav|ol|p|pre|",
      "section|summary|table|td|th|tr|ul)\\b)"
    ),
    " \\1",
    html,
    ignore.case = TRUE,
    perl = TRUE
  )
  text <- tryCatch(
    {
      document <- read_markup(paste0("<div>", html, "</div>"), as_html = TRUE)
      hidden <- c("audio", "iframe", "noscript", "script", "style", "video")
      xml2::xml_remove(xml2::xml_find_all(
        document,
        paste0("//", hidden, collapse = " | ")
      ))
      xml2::xml_text(document)
    },
    # libxml2 gives up on very deeply nested markup.
    error = \(error) gsub("<[^>]*>", " ", html)
  )
  text <- trimws(gsub("[[:space:]\u00a0]+", " ", text))
  if (nzchar(text)) text else NA_character_
}

shorten <- function(text, max_chars) {
  if (is.na(text) || nchar(text) <= max_chars) {
    return(text)
  }
  text <- substr(text, 1L, max_chars - 1L)
  paste0(sub("[[:space:]][^[:space:]]{0,20}$", "", text), "\u2026")
}

plain_summary <- function(html, max_chars = 360L) {
  shorten(readable_text(html), max_chars)
}

# Titles hold escaped entities and the odd `<em>`. Any other `<` belongs to the
# title, as in "Vec<T>".
title_text <- function(title) {
  if (is.na(title %||% NA)) {
    return(NA_character_)
  }
  title <- gsub(
    paste0(
      "</?(?:a|abbr|b|br|cite|code|del|em|font|i|img|ins|kbd|mark|p|q|s|",
      "small|span|strike|strong|sub|sup|tt|u|wbr)(?:\\s[^<>]*)?/?>"
    ),
    "",
    title,
    ignore.case = TRUE,
    perl = TRUE
  )
  readable_text(gsub("<", "&lt;", title, fixed = TRUE))
}

# Short posts often have no title, so their opening words stand in for one.
opening_words <- function(text) {
  shorten(sub("^(.{20,79}?[.!?]) .*$", "\\1", text, perl = TRUE), 80L)
}

# What follows the words that `opening_words()` made a title of.
text_after_opening <- function(text) {
  if (is.na(text)) {
    return(NA_character_)
  }
  opening <- opening_words(text)
  shortened <- endsWith(opening, "\u2026") && !startsWith(text, opening)
  rest <- trimws(substring(text, nchar(opening) + if (shortened) 0L else 1L))
  if (!nzchar(rest)) {
    return(NA_character_)
  }
  paste0(if (shortened) "\u2026", rest)
}

has_markup <- function(text) {
  grepl("<[A-Za-z][^<>]*>", text)
}

text_as_html <- function(text) {
  if (is.na(text %||% NA)) {
    return(NA_character_)
  }
  text <- gsub("&", "&amp;", text, fixed = TRUE)
  text <- gsub("<", "&lt;", text, fixed = TRUE)
  text <- gsub(
    "(https?://[^[:space:]<>\"]*[^[:space:]<>\".,;:!?)'])",
    "<a href=\"\\1\">\\1</a>",
    text
  )
  paragraphs <- strsplit(gsub("\r\n?", "\n", text), "\n[ \t]*\n\\s*")[[1L]]
  paste0(
    "<p>",
    gsub("\n", "<br>\n", trimws(paragraphs), fixed = TRUE),
    "</p>",
    collapse = "\n"
  )
}

# Atom can carry a page's own elements where other feeds carry escaped HTML.
node_html <- function(node) {
  if (!xml2::xml_length(node)) {
    return(trimws(xml2::xml_text(node)))
  }
  html <- vapply(
    xml2::xml_contents(node),
    \(child) as.character(child, options = "require_xhtml"),
    character(1)
  )
  html <- gsub("(</?)[A-Za-z_][\\w.-]*:", "\\1", html, perl = TRUE)
  html <- gsub(" xmlns(:[\\w.-]+)?=\"[^\"]*\"", "", html, perl = TRUE)
  trimws(paste(html, collapse = ""))
}

absolute_links <- function(html, base_url) {
  document <- read_markup(paste0("<div>", html, "</div>"), as_html = TRUE)
  for (attribute in c("href", "src", "poster")) {
    nodes <- xml2::xml_find_all(
      document,
      paste0(
        "//*[@",
        attribute,
        " and not(starts-with(@",
        attribute,
        ", '#'))]"
      )
    )
    xml2::xml_attr(nodes, attribute) <- xml2::url_absolute(
      xml2::xml_attr(nodes, attribute),
      base_url
    )
  }
  contents <- xml2::xml_contents(xml2::xml_find_first(document, "//body/div"))
  paste(as.character(contents), collapse = "")
}

# The first attachment a browser can play.
first_media <- function(urls, types, base_url) {
  for (index in seq_along(urls)) {
    url <- web_address(urls[[index]], base_url)
    type <- tolower(types[[index]] %||% "")
    path <- tolower(sub("[?#].*$", "", url))
    kind <- if (is.na(url)) {
      NULL
    } else if (
      startsWith(type, "audio") ||
        grepl("[.](mp3|m4a|m4b|aac|ogg|oga|opus|wav|flac)$", path)
    ) {
      "audio"
    } else if (
      startsWith(type, "video") || grepl("[.](mp4|m4v|webm|mov)$", path)
    ) {
      "video"
    }
    if (!is.null(kind)) {
      return(list(kind = kind, url = url))
    }
  }
  NULL
}

# Puts what a Feed attached to a story, or the video it links to, where a Reader
# can play it.
content_with_player <- function(content, media, url, poster = NA_character_) {
  embed <- video_embed_url(url)
  player <- if (!is.na(embed)) {
    # A thumbnail becomes the video too, but a link to it doesn't.
    shown <- paste0(
      "(<(iframe|img)\\b[^>]*|!\\[[^]]*\\]\\([^)]*)",
      basename(embed)
    )
    if (!grepl(shown, content %||% "", perl = TRUE)) {
      sprintf("<iframe src=\"%s\"></iframe>", embed)
    }
  } else if (
    !is.null(media) &&
      !grepl("<(audio|video)\\b", content %||% "", ignore.case = TRUE)
  ) {
    paste0(
      "<",
      media$kind,
      " controls=\"controls\" src=\"",
      htmltools::htmlEscape(media$url, attribute = TRUE),
      if (identical(media$kind, "video") && !is.na(poster)) {
        paste0("\" poster=\"", htmltools::htmlEscape(poster, attribute = TRUE))
      },
      "\"></",
      media$kind,
      ">"
    )
  }
  if (is.null(player)) {
    return(content)
  }
  if (has_markdown_syntax(content %||% "")) {
    content <- markdown_as_html(content, hardbreaks = TRUE)
  } else if (!is.na(content %||% NA) && !has_markup(content)) {
    content <- text_as_html(content)
  }
  paste0(
    "<p>",
    player,
    "</p>",
    if (!is.na(content %||% NA)) paste0("\n", content)
  )
}
