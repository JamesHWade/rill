# Source Evidence: passages Rill can show to be in a story.
#
# An agent copies its quotations from Markdown, and a Reader copies theirs from
# the page. Rill looks both up in the text the page shows. A passage therefore
# has no markup in it, and the browser can find it again.

evidence_text <- function(markdown) {
  html <- as.character(render_document(list(markdown = markdown)))
  # A page shows these apart even when nothing in the source separates them.
  html <- gsub(
    paste0(
      "(<br\\b[^>]*>|</(address|article|aside|blockquote|caption|dd|details|div|",
      "dt|figcaption|figure|footer|h[1-6]|header|li|main|p|pre|section|summary|",
      "table|td|th|tr)>)"
    ),
    "\\1 ",
    html
  )
  text <- if (nzchar(trimws(html))) {
    xml2::xml_text(xml2::read_html(html, encoding = "UTF-8"))
  }
  trimws(gsub("[\\s\\p{Z}]+", " ", text %||% "", perl = TRUE))
}

# The text without what copying tends to change: spacing, invisible characters,
# and the style of quotation marks, dashes, and ellipses. `at` says where each
# remaining character stood.
evidence_fold <- function(text) {
  characters <- strsplit(enc2utf8(text), "")[[1L]]
  kept <- grep("[^\\s\\p{Z}\\p{Cf}]", characters, perl = TRUE)
  folded <- chartr(
    "-\u2010\u2011\u2013\u2018\u2019\u201c\u201d",
    "\u2014\u2014\u2014\u2014''\"\"",
    characters[kept]
  )
  folded <- gsub("\u2026", "...", folded, fixed = TRUE)
  list(
    text = paste(folded, collapse = ""),
    at = rep(kept, nchar(folded))
  )
}

# The passage of `story` that `quote` copies, exactly as the story has it, or
# NULL. `story` comes from evidence_text().
evidence_passage <- function(quote, story) {
  folded <- evidence_fold(story)
  for (candidate in unique(c(quote, evidence_text(quote)))) {
    wanted <- evidence_fold(candidate)$text
    if (!nzchar(wanted)) {
      next
    }
    start <- regexpr(wanted, folded$text, fixed = TRUE)[[1L]]
    if (start > 0L) {
      return(substr(
        story,
        folded$at[[start]],
        folded$at[[start + nchar(wanted) - 1L]]
      ))
    }
  }
  NULL
}

evidence_quote_max_characters <- function() {
  600L
}

# The passages one answer cites. `cite()` looks quotations up in the story and
# numbers the ones it finds.
answer_evidence <- function(document) {
  story <- evidence_text(document$markdown)
  quotes <- character()
  cite_one <- function(quote) {
    if (nchar(quote) > evidence_quote_max_characters()) {
      return("Too long. Quote one or two sentences.")
    }
    passage <- evidence_passage(quote, story)
    if (is.null(passage)) {
      return(paste(
        "Not in the story. Copy the words exactly, without skipping any, or",
        "leave the point out."
      ))
    }
    quotes <<- union(quotes, passage)
    paste0("[^", match(passage, quotes), "]")
  }
  list(
    cite = function(requested) {
      results <- vapply(as.character(requested), cite_one, character(1))
      paste0("Quotation ", seq_along(results), ": ", results, collapse = "\n")
    },
    passages = function() {
      lapply(seq_along(quotes), \(id) list(id = id, quote = quotes[[id]]))
    }
  )
}

cite_passages_tool <- function(evidence) {
  ellmer::tool(
    \(quotes) evidence$cite(quotes),
    name = "cite_passages",
    description = paste(
      "Look up quotations in the story. Each one that is there gets a marker,",
      "such as [^1], to put after the point it supports."
    ),
    arguments = list(
      quotes = ellmer::type_array(ellmer::type_string(
        "One or two sentences of the story, copied word for word."
      ))
    )
  )
}

# The passages an answer ended up using.
cited_evidence <- function(text, passages) {
  Filter(
    \(passage) grepl(paste0("[^", passage$id, "]"), text, fixed = TRUE),
    passages
  )
}

# Some models also list their footnotes at the end.
without_footnotes <- function(text) {
  gsub("(?m)^\\[\\^[0-9]+\\]:.*\\n?", "", text, perl = TRUE)
}

# The answer without its markers.
answer_plain_text <- function(text) {
  trimws(gsub(" *\\[\\^[0-9]+\\]", "", without_footnotes(text), perl = TRUE))
}

# The answer as Markdown for the chat, with each marker turned into a numbered
# button that opens its passage. A marker without a passage disappears.
answer_markdown <- function(text, passages, streaming = FALSE) {
  # The story can talk a model into writing tags or images that call another
  # server, or that pass for a passage Rill checked.
  text <- gsub("<(?=[A-Za-z/!?])", "<\u2060", text, perl = TRUE)
  text <- gsub("!(?=\\[)", "", text, perl = TRUE)
  text <- without_footnotes(text)
  if (streaming) {
    # Hold back what could be the start of a marker.
    text <- sub("\\s*(\\[(\\^[0-9]*)?)?$", "", text, perl = TRUE)
  }
  markers <- gregexpr(" *\\[\\^[0-9]+\\]", text, perl = TRUE)
  ids <- as.integer(gsub("[^0-9]", "", regmatches(text, markers)[[1L]]))
  written <- regmatches(text, markers, invert = TRUE)[[1L]]
  asides <- vapply(
    seq_along(written),
    function(index) {
      passage <- Filter(\(passage) isTRUE(passage$id == ids[index]), passages)
      if (length(passage)) {
        evidence_aside(
          passage[[1L]]$quote,
          answer_claim(paste(written[seq_len(index)], collapse = ""))
        )
      } else {
        ""
      }
    },
    character(1)
  )
  paste0(written, asides, collapse = "")
}

# The sentence a marker follows, as the chat shows it. shinychat highlights it
# while the passage is open.
answer_claim <- function(text) {
  line <- sub("(?s)^.*\\n", "", text, perl = TRUE)
  line <- sub("^\\s*([-+*>#]+|[0-9]+[.)])\\s+", "", line, perl = TRUE)
  line <- gsub("[*_`]", "", line)
  sub("^.*[.!?][\"'\u2019\u201d)]*\\s+(?=\\S)", "", line, perl = TRUE)
}

# The chat treats an answer as untrusted and drops any button in it, so
# passage.js puts the one that opens the passage inside <rill-passage>.
evidence_aside <- function(quote, claim) {
  quote <- evidence_encode(quote)
  paste0(
    "<shiny-aside display=\"compact\" label=\"Quoted from the story\"",
    " grounded-span=\"",
    evidence_encode(claim),
    "\"><q>",
    quote,
    "</q> <rill-passage data-quote=\"",
    quote,
    "\"></rill-passage></shiny-aside>"
  )
}

# Entities keep a passage from being read as Markdown or HTML.
evidence_encode <- function(text) {
  characters <- strsplit(enc2utf8(text), "")[[1L]]
  special <- grepl("[!-/:-@\\[-`{-~]", characters, perl = TRUE)
  characters[special] <- sprintf(
    "&#%d;",
    vapply(characters[special], utf8ToInt, integer(1))
  )
  paste(characters, collapse = "")
}

# A finished answer as the chat shows it.
answer_message <- function(run) {
  if (!store_scalar_string(run$response_text)) {
    return("*No answer.*")
  }
  paste0(
    answer_markdown(run$response_text, run$evidence),
    if (!length(run$evidence)) "\n\n*No passage cited.*"
  )
}

passage_question_max_characters <- function() {
  2000L
}

# A question about a passage the Reader selected.
passage_question <- function(passage, question) {
  paste0("> ", passage, "\n\n", trimws(question))
}
