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
  evidence_location(quote, story)$quote
}

# One-based character positions in the visible text, inclusive at both ends.
# Look again one character later so even overlapping matches count.
evidence_location <- function(
  quote,
  story,
  folded = evidence_fold(story),
  unique_only = FALSE
) {
  for (candidate in unique(c(quote, evidence_text(quote)))) {
    wanted <- evidence_fold(candidate)$text
    if (!nzchar(wanted)) {
      next
    }
    start <- regexpr(wanted, folded$text, fixed = TRUE)[[1L]]
    if (start > 0L) {
      if (
        unique_only &&
          grepl(wanted, substring(folded$text, start + 1L), fixed = TRUE)
      ) {
        return(NULL)
      }
      first <- folded$at[[start]]
      last <- folded$at[[start + nchar(wanted) - 1L]]
      return(list(
        quote = substr(story, first, last),
        start = first,
        end = last
      ))
    }
  }
  NULL
}

evidence_quote_max_characters <- function() {
  600L
}

# A quote must occur exactly once in the whole copy and be within the text
# sent to the agent. Truncating Markdown can change what the last block shows.
answer_locator <- function(document) {
  source <- rill_agent_document_text(document$markdown)
  story <- evidence_text(document$markdown)
  folded <- evidence_fold(story)
  supplied <- if (source$share < 1) evidence_text(source$text) else story
  function(quote) {
    location <- evidence_location(quote, story, folded, unique_only = TRUE)
    if (
      is.null(location) ||
        !identical(
          substr(supplied, location$start, location$end),
          location$quote
        )
    ) {
      return(NULL)
    }
    location
  }
}

answer_evidence <- function(document) {
  locate <- answer_locator(document)
  saved <- new.env(parent = emptyenv())
  saved$passages <- list()
  saved$requested <- 0L
  saved$matched <- 0L
  cite_one <- function(quote) {
    saved$requested <- saved$requested + 1L
    if (nchar(quote) > evidence_quote_max_characters()) {
      return("Too long. Quote one or two sentences.")
    }
    passage <- locate(quote)
    if (is.null(passage)) {
      return(paste(
        "Not in the story. Copy the words exactly, without skipping any, or",
        "leave the point out."
      ))
    }
    saved$matched <- saved$matched + 1L
    id <- match(passage$quote, vapply(saved$passages, `[[`, "", "quote"))
    if (is.na(id)) {
      id <- length(saved$passages) + 1L
      saved$passages[[id]] <- c(list(id = id), passage)
    }
    paste0("[^", id, "]")
  }
  list(
    cite = function(requested) {
      results <- vapply(as.character(requested), cite_one, character(1))
      paste0("Quotation ", seq_along(results), ": ", results, collapse = "\n")
    },
    passages = \() saved$passages,
    lookups = \() c(requested = saved$requested, matched = saved$matched)
  )
}

cite_passages_tool <- function(evidence) {
  ellmer::tool(
    \(quotes) evidence$cite(quotes),
    name = "cite_passages",
    annotations = ellmer::tool_annotations(
      read_only_hint = TRUE,
      open_world_hint = FALSE,
      destructive_hint = FALSE
    ),
    description = paste(
      "Look up unique quotations in the supplied text. Include enough",
      "surrounding words to distinguish repeated text. Each match gets a marker,",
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

answer_quotations <- function(text) {
  gregexpr('"[^"]+"|\u201c[^\u201d]+\u201d', text, perl = TRUE)
}

# Keep trailing markers with their sentence, including "Point. [^1] [^2]".
# Preserve the whitespace between statements so lists and paragraphs survive.
answer_boundaries <- function(text) {
  # Keep the spaces before markers such as “Point. [^1]” so the closing
  # quote still ends the sentence. Mask other spaces without moving offsets.
  quoted <- answer_quotations(text)
  regmatches(text, quoted) <- list(gsub(
    "\\s(?!\\s*[*_~]*\\[\\^)",
    "x",
    regmatches(text, quoted)[[1L]],
    perl = TRUE
  ))
  closing <- "[\"'\u2019\u201d)*_~]*+"
  marker <- "[ \t]*(?:\\r?\\n[ \t]*)?[*_~]*\\[\\^[0-9]+\\]"
  gregexpr(
    paste0(
      "[.!?]",
      closing,
      "(?:",
      marker,
      closing,
      ")*+\\K\\s+",
      # A soft wrap inside a paragraph is still the same sentence.
      "|\\r?\\n[ \t]*\\r?\\n+",
      "|\\r?\\n(?=[ \t]*(?:[-*+]|[0-9]+[.)]|#+|>)\\s)",
      "|(?<=  )\\r?\\n"
    ),
    text,
    perl = TRUE
  )
}

answer_unwrap <- function(text) {
  gsub("[ \t]*\\r?\\n[ \t]*", " ", text, perl = TRUE)
}

answer_is_reading <- function(text) {
  grepl("^my reading\\b", text, ignore.case = TRUE)
}

# What the Reader did isn't in the story, so no passage can back it.
answer_is_note <- function(text) {
  grepl(
    "^(your (notes?|highlights?)|you (wrote|noted|marked|highlighted))\\b",
    text,
    ignore.case = TRUE
  )
}

answer_is_gap <- function(text) {
  text == answer_unavailable() |
    grepl(
      paste0(
        "^(the|this) (story|copy|excerpt)\\b.*\\b(doesn['\u2019]t|does not|",
        "didn['\u2019]t|never) (say|tell|mention|give|include|specify|provide|",
        "answer|explain|state|report|show)\\b"
      ),
      text,
      ignore.case = TRUE,
      perl = TRUE
    )
}

answer_unavailable <- function() {
  "I couldn't verify this statement **[Passage unavailable]**."
}

# Include a separate key for a value with a recognizable unit. Matching
# individual numbers alone lets a claim swap "120 people" and "18 minutes".
# Keep quantities within one passage and do not infer unit conversions.
answer_quantities <- function(text) {
  number <- "[+\\-\u2212]?[\\p{Sc}]?\\p{Nd}+(?:[.,]\\p{Nd}+)*%?"
  units <- c(
    "second",
    "minute",
    "hour",
    "day",
    "week",
    "month",
    "year",
    "person",
    "passenger",
    "seat",
    "mile",
    "kilometer",
    "meter",
    "centimeter",
    "millimeter",
    "gram",
    "kilogram",
    "liter",
    "pound",
    "dollar",
    "cent",
    "percent",
    "million",
    "billion",
    "trillion"
  )
  aliases <- c(
    people = "person",
    sec = "second",
    min = "minute",
    hr = "hour",
    km = "kilometer",
    kg = "kilogram",
    cm = "centimeter",
    mm = "millimeter"
  )
  unit <- paste(c(units, names(aliases)), collapse = "|")
  pattern <- paste0(
    "(",
    number,
    ")(?:[-\u2010\u2011]|[\\s\\p{Zs}]*+)((?:",
    unit,
    ")s?)\\b"
  )
  text <- tolower(gsub("[*_`]", "", text))
  values <- unlist(regmatches(text, gregexpr(number, text, perl = TRUE)))
  pairs <- unlist(regmatches(text, gregexpr(pattern, text, perl = TRUE)))
  if (!length(pairs)) {
    return(values)
  }
  amounts <- sub(pattern, "\\1", pairs, perl = TRUE)
  labels <- sub("s$", "", sub(pattern, "\\2", pairs, perl = TRUE))
  short <- labels %in% names(aliases)
  labels[short] <- aliases[labels[short]]
  c(values, paste(amounts, labels))
}

# A cited passage can have the right numbers and still say the opposite.
# With mixed passages, don't let an unrelated negative clause justify a
# negative claim or suppress an affirmative one about something else.
answer_negation_matches <- function(statement, quotes) {
  clauses <- function(text) {
    text <- tolower(gsub("[*_`\\p{Cf}]", "", text, perl = TRUE))
    text <- gsub("[\\s\\p{Z}]+", " ", text, perl = TRUE)
    parts <- strsplit(
      text,
      paste0(
        "[.!?;] +| +(?:but|whereas|however) +",
        # Split before a new subject or auxiliary, not a list of objects
        # such as "does not carry bicycles and cars".
        "| +and +(?=(?:i|you|he|she|it|we|they|there|no|not|never|",
        "do(?:es)?|did|is|are|was|were|has|have|had|can|cannot|could|",
        "will|would|should|must|[a-z]+n['\u2019]t)\\b)"
      ),
      perl = TRUE
    )
    trimws(
      unlist(parts, use.names = FALSE),
      whitespace = "[[:space:][:punct:]]"
    )
  }
  negated <- function(text) {
    grepl(
      paste0(
        "\\b(?:no|not(?! only\\b)|never|neither|nor|none|nobody|nothing|",
        "nowhere|cannot|without)\\b|n['\u2019]t\\b"
      ),
      text,
      perl = TRUE
    )
  }
  claim <- clauses(statement)
  source <- clauses(quotes)
  negative <- negated(source)
  if (all(negative) || !any(negative)) {
    return(all(negated(claim) == any(negative)))
  }
  claim <- sub("^(the|this) (story|copy|excerpt) says (that )?", "", claim)
  claim <- trimws(claim, whitespace = "[[:space:][:punct:]\u201c\u201d]")
  # Compare whole words inside a single clause. A quotation can stop
  # before the end, but dropping a preceding "not" changes its meaning.
  # Literal spelling and punctuation are checked separately below.
  phrase <- function(text) paste0(" ", gsub("[^[:alnum:]]+", " ", text), " ")
  sources <- phrase(source)
  matched <- vapply(
    claim,
    function(part) {
      candidates <- sources[negative == negated(part)]
      any(grepl(phrase(part), candidates, fixed = TRUE))
    },
    TRUE,
    USE.NAMES = FALSE
  )
  unmatched <- claim[!matched]
  words <- function(text) {
    tokens <- unlist(strsplit(text, "[^[:alnum:]]+"), use.names = FALSE)
    setdiff(
      tokens,
      c("", "a", "an", "the", "it", "is", "are", "of", "and", "to")
    )
  }
  !any(negated(unmatched)) &&
    !any(words(unmatched) %in% words(source[negative]))
}

# Check only the passages cited in this statement. Passing these checks
# cannot prove that an arbitrary paraphrase is faithful.
answer_evidence_matches <- function(statement, passages) {
  answer_evidence_check(statement, passages) %in% c("unmarked", "accepted")
}

# Report the first check that failed, before the chat replaces the statement.
answer_evidence_check <- function(statement, passages) {
  markers <- gregexpr("\\[\\^[0-9]+\\]", statement, perl = TRUE)
  ids <- unique(regmatches(statement, markers)[[1L]])
  if (!length(ids)) {
    return("unmarked")
  }
  cited <- cited_evidence(statement, passages)
  if (
    length(cited) != length(ids) ||
      anyDuplicated(vapply(cited, \(x) as.character(x$id), "")) > 0L
  ) {
    return("marker")
  }
  quotes <- vapply(cited, `[[`, "", "quote")
  plain <- sub(
    "^\\s*[0-9]+[.)]\\s+",
    "",
    answer_plain_text(answer_unwrap(statement))
  )
  if (!answer_negation_matches(plain, quotes)) {
    return("negation")
  }
  if (!all(answer_quantities(plain) %in% answer_quantities(quotes))) {
    return("quantity")
  }
  quoted <- answer_quotations(plain)
  outside <- regmatches(plain, quoted, invert = TRUE)[[1L]]
  if (any(grepl('["\u201c\u201d]', outside))) {
    return("quotation")
  }
  for (literal in regmatches(plain, quoted)[[1L]]) {
    words <- substr(literal, 2L, nchar(literal) - 1L)
    if (!any(grepl(words, quotes, fixed = TRUE))) {
      return("quotation")
    }
  }
  "accepted"
}

answer_checked_text <- function(text, passages) {
  text <- without_footnotes(text)
  if (!grepl("\\[\\^[0-9]+\\]", text)) {
    return(text)
  }
  boundaries <- answer_boundaries(text)
  statements <- regmatches(text, boundaries, invert = TRUE)[[1L]]
  valid <- vapply(statements, answer_evidence_matches, NA, passages = passages)
  statements[!valid] <- answer_unavailable()
  regmatches(text, boundaries, invert = TRUE) <- list(statements)
  text
}

answer_missing_citations <- function(statements, marked) {
  plain <- trimws(gsub("^\\s*[-*+>#_ ]+", "", answer_unwrap(statements)))
  !marked &
    grepl("[\\p{L}\\p{N}]", plain, perl = TRUE) &
    !answer_is_reading(plain) &
    !answer_is_note(plain) &
    !answer_is_gap(plain) &
    !grepl("^[0-9]+\\.$", plain)
}

# In a mixed answer the footer for a wholly uncited reply isn't enough.
# This identifies missing markers, not whether the prose follows from a quote.
answer_with_gaps <- function(text, passages, document, plain_text = FALSE) {
  boundaries <- answer_boundaries(text)
  statements <- regmatches(text, boundaries, invert = TRUE)[[1L]]
  marked <- grepl("\\[\\^[0-9]+\\]", statements)
  missing <- answer_missing_citations(statements, marked)
  if (any(missing)) {
    label <- if (plain_text) " [No passage cited]" else " *[No passage cited]*"
    statements[missing] <- paste0(statements[missing], label)
  }
  if (plain_text) {
    regmatches(text, boundaries, invert = TRUE) <- list(statements)
    return(answer_plain_text(text))
  }
  statements[marked] <- vapply(
    statements[marked],
    answer_markers,
    "",
    passages = passages,
    document = document,
    show_gaps = TRUE,
    USE.NAMES = FALSE
  )
  regmatches(text, boundaries, invert = TRUE) <- list(statements)
  text
}

# Keep the warning beside the same sentence when removing interactive
# citation controls from a checked answer.
answer_reuse_text <- function(run) {
  if (!length(run$evidence)) {
    return(answer_plain_text(run$response_text))
  }
  answer_with_gaps(run$response_text, run$evidence, NULL, plain_text = TRUE)
}

# The answer as Markdown for the chat, with each marker turned into a numbered
# button that opens its passage. A marker without a passage disappears.
answer_markdown <- function(
  text,
  passages,
  streaming = FALSE,
  document = NULL,
  show_gaps = FALSE
) {
  # The story can talk a model into writing tags or images that call another
  # server, or that pass for a passage Rill checked.
  text <- gsub("<(?=[A-Za-z/!?])", "<\u2060", text, perl = TRUE)
  text <- gsub("!(?=\\[)", "", text, perl = TRUE)
  text <- without_footnotes(text)
  if (show_gaps && !streaming && length(passages)) {
    return(answer_with_gaps(text, passages, document))
  }
  if (streaming) {
    # Hold back what could be the start of a marker.
    text <- sub("\\s*(\\[(\\^[0-9]*)?)?$", "", text, perl = TRUE)
  }
  answer_markers(text, passages, document, show_gaps)
}

answer_markers <- function(text, passages, document, show_gaps) {
  markers <- gregexpr(" *\\[\\^[0-9]+\\]", text, perl = TRUE)
  ids <- gsub("[^0-9]", "", regmatches(text, markers)[[1L]])
  written <- regmatches(text, markers, invert = TRUE)[[1L]]
  asides <- vapply(
    seq_along(written),
    function(index) {
      passage <- Filter(
        \(passage) identical(as.character(passage$id), ids[index]),
        passages
      )
      if (length(passage)) {
        evidence_aside(
          passage[[1L]]$quote,
          answer_claim(paste(written[seq_len(index)], collapse = "")),
          document
        )
      } else if (show_gaps && index <= length(ids)) {
        " **[Passage unavailable]**"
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
  text <- trimws(text)
  parts <- regmatches(text, answer_boundaries(text), invert = TRUE)[[1L]]
  line <- answer_unwrap(utils::tail(parts, 1L))
  line <- sub("^\\s*([-+*>#]+|[0-9]+[.)])\\s+", "", line, perl = TRUE)
  trimws(gsub("[*_`]", "", line))
}

# The chat treats an answer as untrusted and drops any button in it, so
# passage.js puts the one that opens the passage inside <rill-passage>.
evidence_aside <- function(quote, claim, document = NULL) {
  quote <- evidence_encode(quote)
  paste0(
    "<shiny-aside display=\"compact\" label=\"",
    if (answer_is_reading(claim)) {
      "Passage for this interpretation"
    } else {
      "Quoted from the story"
    },
    "\"",
    " grounded-span=\"",
    evidence_encode(claim),
    "\"><q>",
    quote,
    "</q> ",
    if (!is.null(document)) {
      paste0(
        evidence_encode(paste(
          document$title,
          rill_document_limitations(document)
        )),
        " "
      )
    },
    "<rill-passage data-quote=\"",
    quote,
    if (!is.null(document)) {
      paste0("\" data-document-id=\"", evidence_encode(document$document_id))
    },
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

answer_copy_matches <- function(pinned, document) {
  !is.null(document) &&
    store_scalar_string(document$document_id) &&
    identical(pinned$document_id, document$document_id) &&
    identical(pinned$document_record_hash, document$record_hash) &&
    identical(pinned$document_content_hash, document$content_hash) &&
    identical(
      document$content_hash,
      rill_id("document-content", document$markdown)
    )
}

# Only restore markers against an authorized copy. Older answers have no
# positions, so the same uniqueness and prompt-boundary checks still apply.
verified_passages <- function(run, document) {
  if (
    !length(run$evidence) ||
      !identical(run$status, "completed") ||
      !identical(run$terminal_reason, "complete") ||
      !answer_copy_matches(run$pinned_inputs, document)
  ) {
    return(list())
  }
  locate <- answer_locator(document)
  Filter(
    function(passage) {
      if (!store_scalar_string(passage$quote)) {
        return(FALSE)
      }
      location <- locate(passage$quote)
      legacy <- !isTRUE(run$has_positions) &&
        is.null(passage$start) &&
        is.null(passage$end) &&
        !identical(run$pinned_inputs$policy_version, question_policy_version())
      identical(location$quote, passage$quote) &&
        (legacy ||
          (identical(location$start, passage$start) &&
            identical(location$end, passage$end)))
    },
    run$evidence
  )
}

# Apply the same checks to older runs before displaying, copying or reusing
# their text. Leave the original ledger and previously saved ratings alone.
verified_answer <- function(run, document) {
  if (!store_scalar_string(run$response_text)) {
    return(run)
  }
  passages <- verified_passages(run, document)
  run$response_text <- answer_checked_text(run$response_text, passages)
  retained <- cited_evidence(run$response_text, passages)
  run$evidence <- if (length(retained)) retained
  run
}

answer_is_partial <- function(run) {
  identical(run$terminal_reason, "max_tokens")
}

# Keep the warning with the text when a newer question replaces the status.
answer_labeled_text <- function(run, text) {
  if (answer_is_partial(run)) paste0("Partial answer\n\n", text) else text
}

# A saved answer as the chat shows it.
answer_message <- function(run, document = NULL) {
  if (!store_scalar_string(run$response_text)) {
    return("*No answer.*")
  }
  run <- verified_answer(run, document)
  paste0(
    answer_labeled_text(
      run,
      answer_markdown(
        run$response_text,
        run$evidence,
        document = document,
        show_gaps = TRUE
      )
    ),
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
