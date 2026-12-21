# Library search. A query is a list of words, quoted phrases, and exclusions
# written with a leading minus. Every term must match, and a word also matches
# longer words that start with it, so results appear while the Reader types.
# Both stores follow these rules. PostgreSQL answers from an index that
# `rill_search_words()` in migration 019 builds from the same words.

search_query_limit <- 200L

search_words <- function(text) {
  regmatches(text, gregexpr("[\\p{L}\\p{N}\\p{M}]+", text, perl = TRUE))[[1L]]
}

# Ignores case and common accents. Every character keeps its position.
search_fold <- function(text) {
  chartr(
    "\u00e0\u00e1\u00e2\u00e3\u00e4\u00e5\u00e7\u00e8\u00e9\u00ea\u00eb\u00ec\u00ed\u00ee\u00ef\u00f1\u00f2\u00f3\u00f4\u00f5\u00f6\u00f8\u00f9\u00fa\u00fb\u00fc\u00fd\u00ff\u0161\u017e\u010d",
    "aaaaaaceeeeiiiinoooooouuuuyyszc",
    tolower(enc2utf8(text))
  )
}

parse_search_query <- function(query) {
  if (!store_scalar_string(query)) {
    return(list())
  }
  query <- search_fold(substr(query, 1L, search_query_limit))
  query <- gsub("[\u201c\u201d]", '"', query)
  pieces <- regmatches(
    query,
    gregexpr('-?"[^"]*"?|[^\\s"]+', query, perl = TRUE)
  )[[1L]]
  terms <- lapply(pieces, function(piece) {
    words <- search_words(piece)
    if (!length(words)) {
      return(NULL)
    }
    # Words in one piece, such as "node.js", have to be neighbors too. The last
    # word may be incomplete until a phrase is closed. One and two letter words
    # match exactly, or "C++" would match every word that starts with "c".
    closed <- grepl('^-?".*"$', piece)
    list(
      words = words,
      exclude = startsWith(piece, "-"),
      prefix = !closed && nchar(words[[length(words)]]) > 2L
    )
  })
  terms <- Filter(Negate(is.null), terms)
  # Exclusions narrow a search but can't start one.
  if (all(vapply(terms, `[[`, logical(1), "exclude"))) {
    return(list())
  }
  terms
}

search_terms <- function(terms, exclude = FALSE) {
  Filter(\(term) term$exclude == exclude, terms)
}

search_tsquery <- function(terms, operator = "&") {
  parts <- vapply(
    terms,
    function(term) {
      paste0(
        "(",
        paste0("'", term$words, "'", collapse = " <-> "),
        if (term$prefix) ":*",
        ")"
      )
    },
    character(1)
  )
  paste(parts, collapse = paste0(" ", operator, " "))
}

search_pattern <- function(term) {
  paste0(
    "(?<![\\p{L}\\p{N}\\p{M}])",
    paste(term$words, collapse = "[^\\p{L}\\p{N}\\p{M}]+"),
    if (!term$prefix) "(?![\\p{L}\\p{N}\\p{M}])"
  )
}

# Stories that match in what the feed sent or in the copy Rill would show,
# which is never another Reader's Capture.
search_entries_sql <- function(slot) {
  query <- sprintf("to_tsquery('simple', $%d)", slot)
  paste(
    "(SELECT found.entry_id FROM entries found WHERE found.search_vector @@",
    query,
    "UNION SELECT d.entry_id FROM documents d",
    "LEFT JOIN reader_document_selections selected",
    "ON selected.reader_id = $1 AND selected.entry_id = d.entry_id",
    "LEFT JOIN public_document_heads public ON public.entry_id = d.entry_id",
    "WHERE d.search_vector @@",
    query,
    "AND (d.reader_id = $1 OR (d.reader_id IS NULL AND",
    "d.document_id = COALESCE(selected.document_id, public.document_id))))"
  )
}

search_filter_sql <- function(terms, parameters) {
  wanted <- search_terms(terms)
  unwanted <- search_terms(terms, exclude = TRUE)
  clauses <- character()
  if (length(wanted)) {
    parameters[[length(parameters) + 1L]] <- search_tsquery(wanted)
    clauses <- paste(
      "e.entry_id IN",
      search_entries_sql(length(parameters))
    )
  }
  if (length(unwanted)) {
    parameters[[length(parameters) + 1L]] <- search_tsquery(unwanted, "|")
    clauses <- c(
      clauses,
      paste("e.entry_id NOT IN", search_entries_sql(length(parameters)))
    )
  }
  list(sql = clauses, parameters = parameters)
}

search_text <- function(values) {
  values <- unlist(values, use.names = FALSE)
  search_fold(paste(values[!is.na(values)], collapse = "\n"))
}

memory_search_entries <- function(store, reader_id, entries, terms) {
  documents <- store_list_documents(store, reader_id, entries$entry_id)
  patterns <- function(exclude) {
    vapply(search_terms(terms, exclude), search_pattern, character(1))
  }
  wanted <- patterns(FALSE)
  unwanted <- patterns(TRUE)
  found <- vapply(
    seq_len(nrow(entries)),
    function(index) {
      entry <- as.list(entries[index, , drop = FALSE])
      entry$feed_content <- search_plain_text(entry$feed_content)
      document <- documents[[entry$entry_id]]
      texts <- c(
        search_text(entry[c("title", "author", "summary", "feed_content")]),
        search_text(document[c("title", "author", "site", "markdown")])
      )
      matches <- function(pattern) grepl(pattern, texts, perl = TRUE)
      any(Reduce(`&`, lapply(wanted, matches))) &&
        !any(vapply(unwanted, \(pattern) any(matches(pattern)), logical(1)))
    },
    logical(1)
  )
  entries[found, , drop = FALSE]
}

# Article copies are Markdown and feed text is HTML. A snippet shows only the
# words an article would.
search_plain_text <- function(text) {
  if (!store_scalar_string(text)) {
    return("")
  }
  text <- gsub("<[^>]*>|&[#[:alnum:]]+;", " ", text)
  text <- gsub("!\\[[^]]*\\]\\([^)]*\\)", " ", text)
  text <- gsub("\\[([^]]*)\\]\\([^)]*\\)", "\\1", text)
  # The row of dashes under a table's headings says nothing.
  text <- gsub("(^|\n)[ \t|:-]*---[ \t|:-]*(?=\n|$)", "\\1", text, perl = TRUE)
  text <- gsub("(^|\n)[ \t]*(#{1,6}|>|[-*+]|[0-9]+\\.)[ \t]+", " ", text)
  text <- gsub("[*_`|~]+", " ", text)
  trimws(gsub("[[:space:]]+", " ", text))
}

search_match_pattern <- function(terms) {
  words <- vapply(search_terms(terms), search_pattern, character(1))
  paste0("(?:", paste(words, collapse = "|"), ")[\\p{L}\\p{N}\\p{M}]*")
}

# Splits text so that every second piece is a match.
search_split <- function(text, terms) {
  found <- gregexpr(
    search_match_pattern(terms),
    search_fold(text),
    perl = TRUE
  )[[1L]]
  if (found[[1L]] < 0L) {
    return(text)
  }
  from <- as.integer(found)
  to <- from + attr(found, "match.length") - 1L
  pieces <- character(2L * length(from) + 1L)
  between <- seq(1L, length(pieces), by = 2L)
  pieces[between] <- substring(
    text,
    c(1L, to + 1L),
    c(from - 1L, nchar(text))
  )
  pieces[-between] <- substring(text, from, to)
  pieces
}

# The words around the first match.
search_snippet <- function(text, terms, width = 160L) {
  text <- search_plain_text(text)
  first <- regexpr(
    search_match_pattern(terms),
    search_fold(text),
    perl = TRUE
  )
  if (first < 0L) {
    return(NULL)
  }
  start <- max(1L, first - width %/% 3L)
  window <- substr(text, start, start + width)
  # Cut at spaces, so a snippet never starts or ends inside a word.
  if (start > 1L) {
    window <- sub("^\\S*\\s+", "\u2026", window)
  }
  if (start + width < nchar(text)) {
    window <- sub("\\s+\\S*$", "\u2026", window)
  }
  search_split(window, terms)
}

# The queue never loads article text, so this reads it for the few stories
# about to appear, preferring words the Reader would see on the card anyway.
store_search_snippets <- function(store, reader_id, entry_ids, terms) {
  entry_ids <- unique(as.character(entry_ids))
  if (!length(entry_ids) || !length(terms)) {
    return(list())
  }
  entries <- store_list_entries(
    store,
    reader_id,
    view = "all",
    limit = length(entry_ids),
    entry_ids = entry_ids
  )
  documents <- store_list_documents(store, reader_id, entries$entry_id)
  snippets <- lapply(seq_len(nrow(entries)), function(index) {
    candidates <- list(
      entries$summary[[index]],
      documents[[entries$entry_id[[index]]]]$markdown,
      entries$feed_content[[index]]
    )
    for (text in candidates) {
      snippet <- search_snippet(text, terms)
      if (!is.null(snippet)) {
        return(snippet)
      }
    }
    NULL
  })
  names(snippets) <- entries$entry_id
  Filter(Negate(is.null), snippets)
}

# Matches for the stories on screen. The queue re-renders with every change to
# a story, so each snippet is found once for each search.
search_match_finder <- function(store, reader_id) {
  query <- NULL
  snippets <- list()
  searched <- character()
  function(rows, search) {
    terms <- parse_search_query(search)
    if (!identical(search, query)) {
      query <<- search
      snippets <<- list()
      searched <<- character()
    }
    new_ids <- setdiff(rows$entry_id, searched)
    if (length(terms) && length(new_ids)) {
      snippets[new_ids] <<- NULL
      found <- store_search_snippets(store, reader_id, new_ids, terms)
      snippets[names(found)] <<- found
      searched <<- c(searched, new_ids)
    }
    function(entry) {
      if (!length(terms)) {
        return(NULL)
      }
      list(
        title = search_split(entry$title, terms),
        snippet = snippets[[entry$entry_id]]
      )
    }
  }
}

search_marks_ui <- function(pieces) {
  shiny::tagList(Map(
    function(piece, match) {
      if (match) shiny::tags$mark(piece, .noWS = "outside") else piece
    },
    pieces,
    seq_along(pieces) %% 2L == 0L,
    USE.NAMES = FALSE
  ))
}

search_status_ui <- function(search, count, more, view, feed_title = NULL) {
  place <- switch(
    view,
    starred = "Starred",
    saved = "Saved",
    today = "Today",
    week = "This week",
    month = "This month"
  )
  place <- c(place, feed_title)
  shiny::tags$p(
    class = "search-status",
    `data-search` = search,
    paste0(
      if (more) {
        paste("More than", count)
      } else if (count) {
        count
      } else {
        "No"
      },
      if (identical(count, 1L)) " match" else " matches",
      " in ",
      if (length(place)) paste(place, collapse = " \u00b7 ") else "all stories"
    )
  )
}
