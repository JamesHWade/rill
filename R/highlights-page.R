# The Highlights page: every passage a Reader marked, by story, and the Markdown
# file they can take away.

# The most recently marked story first, each with its `highlights` in reading
# order.
highlighted_stories <- function(store, reader_id) {
  highlights <- store_list_highlights(store, reader_id)
  if (!length(highlights)) {
    return(list())
  }
  rows <- store_list_highlighted_entries(store, reader_id)
  entry_ids <- vapply(highlights, `[[`, "", "entry_id")
  stories <- lapply(unique(entry_ids), function(entry_id) {
    row <- as.list(rows[match(entry_id, rows$entry_id), , drop = FALSE])
    list(
      entry_id = entry_id,
      title = newsletter_label(row$title, "Untitled"),
      author = newsletter_label(row$author),
      site = newsletter_label(row$feed_title),
      url = newsletter_label(row$canonical_url, row$url),
      published_at = parse_story_time(row$published_at),
      highlights = highlights[entry_ids == entry_id]
    )
  })
  marked <- vapply(stories, highlighted_at, numeric(1))
  stories[order(-marked)]
}

highlighted_at <- function(story) {
  max(vapply(story$highlights, \(one) as.numeric(one$created_at), numeric(1)))
}

# The highlights that have every word of the search in the passage, its note, or
# the story's title.
search_highlighted_stories <- function(stories, query) {
  words <- strsplit(trimws(highlight_search_text(query)), "\\s+")[[1L]]
  stories <- lapply(stories, function(story) {
    found <- vapply(
      story$highlights,
      function(highlight) {
        text <- highlight_search_text(
          paste(
            c(story$title, highlight$passage, highlight$note),
            collapse = " "
          )
        )
        all(vapply(words, grepl, logical(1), x = text, fixed = TRUE))
      },
      logical(1)
    )
    story$highlights <- story$highlights[found]
    story
  })
  Filter(\(story) length(story$highlights) > 0L, stories)
}

# A keyboard types straight quotation marks where most stories have curly ones.
highlight_search_text <- function(text) {
  tolower(chartr("\u2018\u2019\u201c\u201d", "''\"\"", enc2utf8(text)))
}

count_highlights <- function(stories) {
  sum(lengths(lapply(stories, `[[`, "highlights")))
}

# What choosing a passage on the page opens: the story as it is now, or the copy
# the Reader marked when only that one has the passage. It is `pinned` then.
highlight_selection <- function(store, reader_id, highlight_id) {
  highlight <- highlight_get(store, reader_id, highlight_id)
  entry <- store_get_entry(store, reader_id, highlight$entry_id)
  current <- if (!is.null(entry)) reading_document(store, reader_id, entry)
  stays <- !is.null(current) &&
    length(highlights_in_copy(list(highlight), current)$here) > 0L
  list(
    entry_id = highlight$entry_id,
    pinned = if (!stays) highlight$document_id,
    outside_library = is.null(entry)
  )
}

# The Markdown file -----------------------------------------------------------

highlights_markdown <- function(
  stories,
  query = "",
  timezone = "UTC",
  now = Sys.time()
) {
  day <- function(time) {
    gsub(" +", " ", format(time, "%B %e, %Y", tz = timezone))
  }
  blocks <- lapply(stories, function(story) {
    title <- markdown_literal(story$title)
    about <- c(
      if (nzchar(story$author)) markdown_literal(story$author),
      if (nzchar(story$site) && !identical(story$site, story$author)) {
        markdown_literal(story$site)
      },
      if (!is.na(story$published_at)) day(story$published_at)
    )
    c(
      if (grepl("^https?://", story$url, ignore.case = TRUE)) {
        sprintf("## [%s](%s)", title, markdown_address(story$url))
      } else {
        paste("##", title)
      },
      if (length(about)) paste(about, collapse = " \u00b7 "),
      unlist(lapply(story$highlights, function(highlight) {
        c(
          paste(">", markdown_literal(highlight$passage)),
          if (!is.null(highlight$note)) markdown_literal(highlight$note)
        )
      }))
    )
  })
  about <- paste0("Saved from Rill on ", day(now), ".")
  if (nzchar(query)) {
    about <- paste0(
      about,
      " These are the ones that match \u201c",
      markdown_literal(query),
      "\u201d."
    )
  }
  paste0(
    paste(c("# Highlights", about, unlist(blocks)), collapse = "\n\n"),
    "\n"
  )
}

# Text that Markdown shows as it was written, with its line breaks. Punctuation
# is only escaped where Markdown would act on it, so the file still reads well.
markdown_literal <- function(text) {
  lines <- strsplit(enc2utf8(text), "\n", fixed = TRUE)[[1L]]
  indent <- nchar(sub("\\S.*$", "", lines))
  words <- trimws(lines)
  escape <- function(pattern, with = "\\\\\\1") {
    words <<- gsub(pattern, with, words, perl = TRUE)
  }
  escape("([\\\\`*\\[\\]<~$|])")
  escape("((?<![\\p{L}\\p{N}])_|_(?![\\p{L}\\p{N}]))")
  escape("(&)(?=#?\\w+;)")
  escape("((?<!\\S)#)")
  escape("^([>+=-])")
  escape("^(\\d{1,9})(?=[.)](\\s|$))", "\\1\\\\")
  # Four spaces would start a code block, and one more line would lose them.
  words <- paste0(strrep("\u00a0", indent * nzchar(words)), words)
  text <- paste(words, collapse = "\n")
  gsub("(?<=[^\n])\n(?=[^\n])", "  \n", text, perl = TRUE)
}

markdown_address <- function(url) {
  for (character in c(" ", "(", ")", "<", ">", "\\")) {
    url <- gsub(
      character,
      utils::URLencode(character, reserved = TRUE),
      url,
      fixed = TRUE
    )
  }
  url
}

# Storage ---------------------------------------------------------------------

# The stories a Reader highlighted, whatever they did with the feeds since.
store_list_highlighted_entries <- function(store, reader_id) {
  if (identical(store$mode, "postgres")) {
    return(DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT e.entry_id, e.title, e.author, e.url, e.canonical_url,",
        "e.published_at,",
        "COALESCE(NULLIF(sub.display_title, ''), f.title) AS feed_title",
        "FROM entries e JOIN feeds f ON f.feed_id = e.feed_id",
        "LEFT JOIN subscriptions sub ON sub.feed_id = e.feed_id",
        "AND sub.reader_id = $1",
        "WHERE e.entry_id IN (SELECT d.entry_id FROM highlights h",
        "JOIN documents d ON d.document_id = h.document_id",
        "WHERE h.reader_id = $1)"
      ),
      params = list(reader_id)
    ))
  }
  entry_ids <- vapply(
    store_list_highlights(store, reader_id),
    `[[`,
    "",
    "entry_id"
  )
  entries <- store$memory$entries
  memory_entry_details(
    store,
    reader_id,
    entries[entries$entry_id %in% entry_ids, , drop = FALSE]
  )
}
