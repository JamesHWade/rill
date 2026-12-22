render_document <- function(document) {
  markdown <- normalize_video_embeds(document$markdown %||% "")
  html <- commonmark::markdown_html(
    markdown,
    footnotes = TRUE,
    extensions = c(
      "table",
      "strikethrough",
      "autolink",
      "tagfilter",
      "tasklist"
    )
  )
  htmltools::HTML(sanitize_rendered_html(html, document$source_url))
}

normalize_video_embeds <- function(markdown) {
  pattern <- paste0(
    "(?is)<iframe\\b[^>]*>.*?</iframe\\s*>",
    "|<iframe\\b[^>]*/\\s*>"
  )
  locations <- gregexpr(pattern, markdown, perl = TRUE)[[1]]
  if (identical(locations[[1]], -1L)) {
    return(markdown)
  }

  matches <- regmatches(markdown, list(locations))[[1]]
  replacements <- vapply(
    matches,
    function(value) {
      parsed <- xml2::read_html(value)
      iframe <- xml2::xml_find_first(parsed, ".//iframe")
      embed_url <- video_embed_url(xml2::xml_attr(iframe, "src") %||% "")
      if (is.na(embed_url)) "" else paste0('<img src="', embed_url, '">')
    },
    character(1)
  )
  regmatches(markdown, list(locations)) <- list(replacements)
  markdown
}

video_embed_url <- function(value) {
  # Embed codes often leave the scheme to the page.
  value <- sub("^\\s*//", "https://", value)
  parsed <- tryCatch(
    httr2::url_parse(value),
    error = function(error) NULL
  )
  if (
    is.null(parsed) ||
      !identical(tolower(parsed$scheme %||% ""), "https") ||
      !nzchar(parsed$hostname %||% "")
  ) {
    return(NA_character_)
  }

  host <- tolower(parsed$hostname)
  path <- parsed$path %||% ""
  video_id <- NA_character_
  provider <- NA_character_

  if (
    host %in%
      c(
        "youtube.com",
        "www.youtube.com",
        "m.youtube.com",
        "youtube-nocookie.com",
        "www.youtube-nocookie.com"
      )
  ) {
    provider <- "youtube"
    if (identical(path, "/watch")) {
      video_id <- first_metadata_value(parsed$query$v)
    } else {
      matched <- regmatches(
        path,
        regexec(
          "^/(?:embed|shorts)/([A-Za-z0-9_-]{11})(?:/|$)",
          path
        )
      )[[1]]
      if (length(matched) == 2L) {
        video_id <- matched[[2]]
      }
    }
  } else if (identical(host, "youtu.be")) {
    provider <- "youtube"
    video_id <- sub("^/([^/]+).*$", "\\1", path)
  } else if (identical(host, "i.ytimg.com")) {
    provider <- "youtube"
    matched <- regmatches(
      path,
      regexec(
        "^/vi(?:_webp)?/([A-Za-z0-9_-]{11})(?:/|$)",
        path
      )
    )[[1]]
    if (length(matched) == 2L) {
      video_id <- matched[[2]]
    }
  } else if (host %in% c("vimeo.com", "www.vimeo.com", "player.vimeo.com")) {
    provider <- "vimeo"
    matched <- regmatches(path, regexec("^/(?:video/)?([0-9]+)(?:/|$)", path))[[
      1
    ]]
    if (length(matched) == 2L) {
      video_id <- matched[[2]]
    }
  }

  if (
    identical(provider, "youtube") &&
      !is.na(video_id) &&
      grepl("^[A-Za-z0-9_-]{11}$", video_id)
  ) {
    return(paste0("https://www.youtube-nocookie.com/embed/", video_id))
  }
  if (
    identical(provider, "vimeo") &&
      !is.na(video_id) &&
      grepl("^[0-9]+$", video_id)
  ) {
    return(paste0("https://player.vimeo.com/video/", video_id))
  }
  NA_character_
}

standardize_video_iframe <- function(node, source_url) {
  attributes <- names(xml2::xml_attrs(node))
  for (attribute in attributes) {
    xml2::xml_attr(node, attribute) <- NULL
  }
  xml2::xml_attr(node, "class") <- "video-embed"
  xml2::xml_attr(node, "src") <- source_url
  xml2::xml_attr(node, "title") <- "Embedded video"
  xml2::xml_attr(node, "loading") <- "lazy"
  xml2::xml_attr(node, "sandbox") <- paste(
    "allow-scripts",
    "allow-same-origin",
    "allow-presentation"
  )
  xml2::xml_attr(node, "allow") <- paste(
    "accelerometer; autoplay; encrypted-media; gyroscope;",
    "picture-in-picture; web-share"
  )
  xml2::xml_attr(node, "allowfullscreen") <- "allowfullscreen"
  xml2::xml_attr(node, "referrerpolicy") <- "strict-origin-when-cross-origin"
  invisible(node)
}

# Articles are written by strangers, and Shiny turns ordinary attributes into
# behavior: a class can become a button and an ID can become an input. Only the
# markup listed here reaches the page.
article_elements <- c(
  "a",
  "abbr",
  "address",
  "article",
  "aside",
  "audio",
  "b",
  "bdi",
  "bdo",
  "blockquote",
  "br",
  "caption",
  "cite",
  "code",
  "col",
  "colgroup",
  "dd",
  "del",
  "details",
  "dfn",
  "div",
  "dl",
  "dt",
  "em",
  "figcaption",
  "figure",
  "footer",
  "h1",
  "h2",
  "h3",
  "h4",
  "h5",
  "h6",
  "header",
  "hr",
  "i",
  "iframe",
  "img",
  "ins",
  "kbd",
  "li",
  "main",
  "mark",
  "ol",
  "p",
  "picture",
  "pre",
  "q",
  "rp",
  "rt",
  "ruby",
  "s",
  "samp",
  "section",
  "small",
  "source",
  "span",
  "strong",
  "sub",
  "summary",
  "sup",
  "table",
  "tbody",
  "td",
  "tfoot",
  "th",
  "thead",
  "time",
  "tr",
  "u",
  "ul",
  "var",
  "video",
  "wbr"
)

# Browsers parse the contents of most of these as raw text, so a serialized
# child could close the element early. They are dropped whole.
article_dropped_elements <- c(
  "script",
  "style",
  "object",
  "embed",
  "form",
  "input",
  "button",
  "svg",
  "math",
  "link",
  "meta",
  "base",
  "noscript",
  "noembed",
  "noframes",
  "template",
  "xmp",
  "plaintext",
  "textarea",
  "title",
  "select",
  "frame",
  "frameset",
  "applet"
)

article_attributes <- list(
  a = c("href", "aria-label", "data-footnote-ref", "data-footnote-backref"),
  audio = c("src", "controls"),
  col = "span",
  colgroup = "span",
  details = "open",
  img = c("src", "alt", "width", "height"),
  li = "value",
  ol = c("start", "reversed", "type"),
  source = c("src", "type"),
  td = c("colspan", "rowspan"),
  th = c("colspan", "rowspan", "scope"),
  time = "datetime",
  video = c("src", "poster", "controls", "width", "height")
)

article_classes <- "^(footnotes|footnote-ref|footnote-backref|language-[\\w+#.-]+)$"

# Generated IDs keep links inside an article working without letting an article
# name one of the app's own elements.
article_id_prefix <- "user-content-"

sanitize_rendered_html <- function(html, base_url = NULL) {
  parsed <- xml2::read_html(paste0(
    "<div id='rill-sanitizer-root'>",
    html,
    "</div>"
  ))
  root <- xml2::xml_find_first(parsed, "//*[@id='rill-sanitizer-root']")

  # Browsers and libxml2 disagree about where comments end (`<!-->`), so a
  # comment can hide markup that only becomes live in the browser.
  xml2::xml_remove(xml2::xml_find_all(
    root,
    ".//comment() | .//processing-instruction()"
  ))

  replace_task_checkboxes(root)
  xml2::xml_remove(xml2::xml_find_all(
    root,
    paste0(".//", article_dropped_elements, collapse = " | ")
  ))
  replace_video_embeds(root)

  nodes <- xml2::xml_find_all(root, ".//*[not(self::iframe)]")
  unknown <- !xml2::xml_name(nodes) %in% article_elements
  xml2::xml_set_name(nodes[unknown], "span")
  for (node in nodes) {
    sanitize_article_attributes(node, base_url)
  }

  # An image one pixel wide or tall reports that the article was opened.
  xml2::xml_remove(xml2::xml_find_all(
    root,
    ".//img[@width = '0' or @width = '1' or @height = '0' or @height = '1']"
  ))

  root <- article_content_root(root)
  paste(as.character(xml2::xml_contents(root)), collapse = "")
}

replace_task_checkboxes <- function(root) {
  boxes <- xml2::xml_find_all(root, ".//input[@type = 'checkbox']")
  for (box in boxes) {
    mark <- if (is.na(xml2::xml_attr(box, "checked"))) "\u2610 " else "\u2611 "
    xml2::xml_name(box) <- "span"
    xml2::xml_text(box) <- mark
  }
}

replace_video_embeds <- function(root) {
  for (node in xml2::xml_find_all(root, ".//img[@src] | .//iframe")) {
    embed_url <- video_embed_url(xml2::xml_attr(node, "src") %||% "")
    if (!is.na(embed_url)) {
      xml2::xml_remove(xml2::xml_contents(node))
      xml2::xml_name(node) <- "iframe"
      standardize_video_iframe(node, embed_url)
    } else if (identical(xml2::xml_name(node), "iframe")) {
      xml2::xml_remove(node)
    }
  }
}

sanitize_article_attributes <- function(node, base_url) {
  name <- xml2::xml_name(node)
  given <- as.list(xml2::xml_attrs(node))
  kept <- given[
    names(given) %in% c("title", "lang", "dir", article_attributes[[name]])
  ]

  for (attribute in intersect(names(kept), c("href", "src", "poster"))) {
    kept[[attribute]] <- article_destination(
      kept[[attribute]],
      base_url,
      image = !identical(attribute, "href") &&
        name %in% c("img", "video")
    )
  }

  id <- given$id %||% if (identical(name, "a")) given$name
  if (!is.null(id) && nzchar(id)) {
    kept$id <- article_fragment(id)
  }
  classes <- strsplit(given$class %||% "", "[[:space:]]+")[[1L]]
  classes <- classes[grepl(article_classes, classes, perl = TRUE)]
  if (length(classes)) {
    kept$class <- paste(classes, collapse = " ")
  }

  if (identical(name, "img")) {
    kept$loading <- "lazy"
    kept$decoding <- "async"
    kept$referrerpolicy <- "no-referrer"
  }
  if (grepl("^https?:", kept$href %||% "", ignore.case = TRUE)) {
    kept$target <- "_blank"
    kept$rel <- "noopener noreferrer"
  }
  if (!identical(given, kept)) {
    xml2::xml_set_attrs(node, unlist(kept) %||% character())
  }
}

article_fragment <- function(id) {
  if (startsWith(id, article_id_prefix)) id else paste0(article_id_prefix, id)
}

article_destination <- function(value, base_url, image = FALSE) {
  value <- trimws(value)
  if (identical(value, "#")) {
    return(NULL)
  }
  if (startsWith(value, "#")) {
    return(paste0("#", article_fragment(substring(value, 2L))))
  }
  if (
    image &&
      grepl(
        "^data:image/(png|gif|jpeg|webp);base64,",
        value,
        ignore.case = TRUE
      )
  ) {
    return(value)
  }
  if (!is.null(base_url) && !is.na(base_url)) {
    value <- xml2::url_absolute(value, base_url)
  }
  allowed <- if (image) {
    "^(https?:|/|\\./|\\.\\./)"
  } else {
    "^(https?:|mailto:|/|\\./|\\.\\./)"
  }
  if (grepl(allowed, value, ignore.case = TRUE)) value
}

# Many feeds wrap a whole article in nested containers, which hides its first
# heading and last paragraph from the article's own spacing rules.
article_content_root <- function(root) {
  repeat {
    contents <- xml2::xml_contents(root)
    contents <- contents[
      xml2::xml_type(contents) != "text" |
        nzchar(trimws(xml2::xml_text(contents)))
    ]
    if (
      length(contents) != 1L ||
        !xml2::xml_name(contents[[1L]]) %in%
          c("div", "article", "section", "main") ||
        length(xml2::xml_attrs(contents[[1L]]))
    ) {
      return(root)
    }
    root <- contents[[1L]]
  }
}

# CommonMark leaves an HTML block alone until its first blank line. Rendering
# feed HTML as one block keeps indented paragraphs, code samples, and literal
# asterisks from being read as Markdown.
html_as_markdown_block <- function(html) {
  html <- gsub("\r\n?", "\n", html)
  code <- gregexpr("(?is)<pre\\b.*?</pre>", html, perl = TRUE)
  prose <- regmatches(html, code, invert = TRUE)[[1L]]
  samples <- regmatches(html, code)[[1L]]
  prose <- gsub("\n([ \t]*\n)+", "\n", prose)
  samples <- gsub("\n(?=[ \t]*\n)", "&#10;", samples, perl = TRUE)
  paste0("<div>", paste0(prose, c(samples, ""), collapse = ""), "</div>")
}
