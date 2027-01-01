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

# One text an answer can quote: the open story, another story, or a web page.
# `shown` keeps the pieces of it that the model was sent.
answer_source <- function(document) {
  source <- new.env(parent = emptyenv())
  source$document <- document
  source$shown <- character()
  delayedAssign("text", evidence_text(document$markdown), assign.env = source)
  delayedAssign("folded", evidence_fold(source$text), assign.env = source)
  source
}

# Where a source has a quotation. "none" is also the answer for words the model
# was never sent, and "many" for words that could mean several places.
answer_locate <- function(source, quote) {
  at <- evidence_location(quote, source$text, source$folded)
  if (is.null(at)) {
    return("none")
  }
  words <- evidence_fold(at$quote)$text
  if (
    !any(vapply(
      source$shown,
      \(shown) grepl(words, evidence_fold(shown)$text, fixed = TRUE),
      NA
    ))
  ) {
    return("none")
  }
  evidence_location(
    quote,
    source$text,
    source$folded,
    unique_only = TRUE
  ) %||%
    "many"
}

# What the Reader sees about a passage that isn't from the open story. A web
# page has an address, and a story in the Library can be opened there.
answer_source_details <- function(document) {
  if (store_scalar_string(document$document_id)) {
    fields <- c("title", "entry_id", "document_id")
    document[intersect(fields, names(document))]
  } else {
    list(title = document$title, url = document$source_url)
  }
}

# Everything one answer can rest on. It starts with the open story, and grows as
# the model reads. Numbers and quotations are looked up in all of it.
answer_evidence <- function(document) {
  saved <- new.env(parent = emptyenv())
  saved$passages <- list()
  saved$requested <- 0L
  saved$matched <- 0L
  saved$heard <- character()
  saved$wrote <- character()
  saved$links <- character()
  saved$web <- FALSE
  saved$found <- character()
  story <- answer_source(document)
  sources <- list(story)

  open <- function(document, shown) {
    key <- \(document) document$document_id %||% document$source_url
    keys <- vapply(sources, \(source) key(source$document) %||% "", "")
    at <- match(key(document) %||% "", keys)
    if (is.na(at)) {
      sources[[length(sources) + 1L]] <<- answer_source(document)
      at <- length(sources)
    }
    source <- sources[[at]]
    text <- evidence_text(shown)
    source$shown <- unique(c(source$shown, text))
    saved$links <- unique(c(
      saved$links,
      document_links(shown),
      text_links(text),
      document_addresses(document)
    ))
    invisible(NULL)
  }
  open(document, rill_agent_document_text(document$markdown)$text)

  cite_one <- function(quote) {
    saved$requested <- saved$requested + 1L
    if (nchar(quote) > evidence_quote_max_characters()) {
      return("Too long. Quote one or two sentences.")
    }
    found <- "none"
    for (source in sources) {
      at <- answer_locate(source, quote)
      if (is.list(at)) {
        found <- at
        break
      }
      # Twice in one story, the words can still be in another just once.
      found <- if (identical(at, "many")) at else found
    }
    if (identical(found, "many")) {
      return(paste(
        "There more than once. Copy enough words around it to be the only",
        "match."
      ))
    }
    if (identical(found, "none")) {
      return(trimws(paste(
        "Not in anything you have read. Copy one unbroken passage exactly, or",
        "leave the marker out.",
        if (saved$web) {
          paste(
            "What a web search found can't be quoted here. Put a link to the",
            "page after the point instead."
          )
        }
      )))
    }
    saved$matched <- saved$matched + 1L
    if (!identical(source, story)) {
      found$source <- answer_source_details(source$document)
    }
    same <- vapply(
      saved$passages,
      \(one) identical(one[names(one) != "id"], found),
      NA
    )
    id <- if (any(same)) which(same)[[1L]] else length(saved$passages) + 1L
    saved$passages[[id]] <- c(list(id = id), found)
    paste0("[^", id, "]")
  }
  list(
    cite = function(requested) {
      results <- vapply(as.character(requested), cite_one, character(1))
      paste0("Quotation ", seq_along(results), ": ", results, collapse = "\n")
    },
    open = open,
    # Anything else the model was told, such as a search result.
    hear = function(texts) {
      texts <- as.character(unlist(texts))
      texts <- texts[!is.na(texts)]
      saved$heard <- c(saved$heard, texts)
      saved$links <- unique(c(saved$links, text_links(texts)))
      invisible(NULL)
    },
    # The Reader's own words, such as a note or an earlier question. The model
    # may open a link in them, but they don't say what a story says.
    wrote = function(texts) {
      texts <- as.character(unlist(texts))
      texts <- texts[!is.na(texts)]
      saved$wrote <- c(saved$wrote, texts)
      saved$links <- unique(c(saved$links, text_links(texts)))
      invisible(NULL)
    },
    # An address the model may open or link to.
    learn = function(links, web = FALSE) {
      links <- as.character(unlist(links))
      saved$links <- unique(c(saved$links, links))
      if (web) {
        saved$web <- TRUE
        saved$found <- unique(c(saved$found, links))
      }
      invisible(NULL)
    },
    knows = \(link) link_key(link) %in% link_key(saved$links),
    searched = \() saved$web,
    links = \() saved$links,
    passages = \() saved$passages,
    lookups = \() c(requested = saved$requested, matched = saved$matched),
    basis = function(question = NULL) {
      about <- c("title", "author", "site", "published_at", "captured_at")
      basis <- answer_basis(
        list(
          lapply(
            sources,
            \(source) {
              # "14:30" in a date says nothing about 30 minutes.
              about <- sub(
                "[T ][0-9]{2}:[0-9]{2}.*$",
                "",
                as.character(unlist(source$document[about]))
              )
              list(about, source$shown)
            }
          ),
          saved$heard
        ),
        c(question, saved$wrote)
      )
      basis$found <- saved$found
      basis
    }
  )
}

# What an answer about one copy alone can draw on.
answer_document_basis <- function(document, question = NULL) {
  answer_evidence(document)$basis(question)
}

# Links -----------------------------------------------------------------------

# The addresses in some Markdown, as the page would link to them.
document_links <- function(markdown) {
  html <- as.character(render_document(list(markdown = markdown)))
  if (!grepl("<a ", html, fixed = TRUE)) {
    return(character())
  }
  links <- xml2::xml_attr(
    xml2::xml_find_all(xml2::read_html(html, encoding = "UTF-8"), "//a"),
    "href"
  )
  unique(links[grepl("^https?://", links, ignore.case = TRUE)])
}

# The addresses a copy came from, best first.
document_addresses <- function(document) {
  as.character(unlist(Filter(
    store_scalar_string,
    list(document$canonical_url, document$source_url)
  )))
}

# The addresses in plain text, such as a question. One can have a pair of
# parentheses in it, as on Wikipedia.
text_links <- function(text) {
  text <- paste(unlist(text), collapse = "\n")
  address <- "https?://(?:[^\\s<>\"\\[\\]()]|\\([^\\s<>\"()]*\\))+"
  found <- regmatches(text, gregexpr(address, text, perl = TRUE))[[1L]]
  unique(sub("[.,;:!?'*_]+$", "", found))
}

# The same page, whatever its fragment or a search engine's tag says.
link_key <- function(url) {
  url <- sub("#.*$", "", trimws(as.character(url)))
  url <- sub("([?&])utm_source=(openai|chatgpt\\.com)(&|$)", "\\1", url)
  sub("[?&/]+$", "", url)
}

# A story can talk a model into a link that carries the Reader's own words to a
# stranger's site. So a link in an answer works only when Rill has seen the
# address. Any other becomes plain text.
answer_known_links <- function(text, known) {
  known <- as.character(known)
  is_known <- \(url) link_key(url) %in% link_key(known)
  # What follows a "#" can carry words as well.
  clean <- function(url) {
    if (!url %in% known) {
      url <- sub("#.*$", "", url)
    }
    clean_link(url)
  }
  replace <- function(text, pattern, with) {
    found <- gregexpr(pattern, text, perl = TRUE)
    links <- regmatches(text, found)[[1L]]
    regmatches(text, found) <- list(vapply(links, with, "", USE.NAMES = FALSE))
    text
  }
  # A link that stays is set aside, so what looks for loose addresses can't take
  # it apart, and nothing else can pass for one.
  kept <- character()
  keep <- function(link) {
    kept[[length(kept) + 1L]] <<- link
    paste0("\ue000", length(kept), "\ue001")
  }
  text <- answer_plain_addresses(gsub("[\ue000\ue001]", "", text))
  inline <- paste0(
    "\\[((?:[^\\[\\]]|\\[[^\\[\\]]*\\])*)\\]",
    "\\(\\s*<?((?:[^\\s()<>]|\\([^\\s()]*\\))*)>?[^)]*\\)"
  )
  text <- replace(text, inline, function(link) {
    url <- sub(inline, "\\2", link, perl = TRUE)
    label <- sub(inline, "\\1", link, perl = TRUE)
    if (is_known(url)) {
      # The label can hold an address too.
      paste0("[", label, keep(paste0("](", clean(url), ")")))
    } else {
      label
    }
  })
  # A definition such as "[1]: https://..." makes a link out of "[text][1]".
  text <- replace(
    text,
    "(?m)^[ \t>]*\\[[^\\]^][^\\]]*\\]:\\s*\\S+.*$",
    function(line) {
      links <- text_links(line)
      if (length(links) && all(is_known(links))) line else ""
    }
  )
  # A browser takes everything up to the next space as part of a loose address.
  loose <- "(?i)(?<![\\w:/])(?:https?://|www\\.|//(?=[\\w-]+\\.))[^ \t\r\n<\ue000]+"
  text <- replace(text, loose, function(run) {
    url <- sub("[.,;:!?'\"*_`]+$", "", run)
    if (!is_known(url)) {
      url <- sub(
        "[.,;:!?'*_]+$",
        "",
        sub("(?s)[>\"`\\])].*$", "", run, perl = TRUE)
      )
    }
    rest <- substr(run, nchar(url) + 1L, nchar(run))
    if (!is_known(url)) {
      # An invisible character keeps the browser from making a link of it.
      paste0(sub("(//|\\.)", "\u2060\\1", url), rest)
    } else if (grepl("^[.,;:!?'\"*_`)]*$", rest)) {
      paste0(clean(url), rest)
    } else {
      paste0("[", url, "](", clean(url), ")", rest)
    }
  })
  replace(
    text,
    "\ue000[0-9]+\ue001",
    \(mark) kept[[as.integer(gsub("[^0-9]", "", mark))]]
  )
}

# Markdown has other ways to write the characters of an address, such as
# "&#58;" or a backslash and a colon.
answer_plain_addresses <- function(text) {
  codes <- gregexpr("(?i)&#(?:x[0-9a-f]{1,6}|[0-9]{1,7});", text, perl = TRUE)
  regmatches(text, codes) <- lapply(regmatches(text, codes), function(codes) {
    vapply(
      codes,
      function(code) {
        value <- gsub("[&#;]", "", code)
        hex <- grepl("^x", value, ignore.case = TRUE)
        plain <- strtoi(
          sub("^x", "", value, ignore.case = TRUE),
          10L + 6L * hex
        )
        plain <- if (isTRUE(plain %in% 33:126)) intToUtf8(plain) else ""
        if (grepl("^[A-Za-z0-9:/.]$", plain)) plain else code
      },
      "",
      USE.NAMES = FALSE
    )
  })
  text <- gsub("&colon;", ":", text, fixed = TRUE)
  text <- gsub("&sol;", "/", text, fixed = TRUE)
  text <- gsub("&period;", ".", text, fixed = TRUE)
  text <- gsub("\\\\([:/])", "\\1", text)
  gsub("(?i)\\b(www)\\\\\\.", "\\1.", text, perl = TRUE)
}

clean_link <- function(url) {
  url <- sub("([?&])utm_source=(openai|chatgpt\\.com)(&|$)", "\\1", url)
  sub("[?&]+$", "", url)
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
      "Look up quotations in the story, or in anything else you have read with",
      "Rill's tools. Each match gets a marker, such as [^1], to put after the",
      "point it supports."
    ),
    arguments = list(
      quotes = ellmer::type_array(ellmer::type_string(
        "One or two sentences, copied word for word."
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

# A marker that Rill never gave out has nothing behind it. Without it, the
# sentence is one that cites no passage.
answer_known_markers <- function(text, passages) {
  given <- vapply(passages, \(passage) as.character(passage$id), "")
  markers <- gregexpr(" *\\[\\^[0-9]+\\](?!:)", text, perl = TRUE)
  regmatches(text, markers) <- lapply(
    regmatches(text, markers),
    \(found) ifelse(gsub("[^0-9]", "", found) %in% given, found, "")
  )
  text
}

# A model that can search the web may fall back on its provider's own citation
# codes, which mean nothing here.
without_provider_marks <- function(text) {
  gsub(
    " *(?:\ue200[^\ue201\\n]*\ue201?|\\bcite(?:\ue202?turn\\w+)+)",
    "",
    text,
    perl = TRUE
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
  # What Rill noted about a sentence stays with it too.
  note <- paste0(
    " \\*\\[(?:",
    paste(c(answer_doubts(), "No passage cited"), collapse = "|"),
    ")\\]\\*"
  )
  gregexpr(
    paste0(
      "[.!?]",
      closing,
      "(?:",
      marker,
      closing,
      ")*+(?:",
      note,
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

# What the model knows by itself, and says so.
answer_is_background <- function(text) {
  grepl("^[\\s*_]*background[*_]*\\s*:", text, ignore.case = TRUE, perl = TRUE)
}

answer_has_link <- function(text) {
  grepl("\\]\\(https?://", text, ignore.case = TRUE)
}

# Whether a saved answer links to a page that stands in for a passage. When Rill
# saved it, a paragraph with only some other link got a label.
answer_has_web_source <- function(text) {
  statements <- answer_statements(text)
  labeled <- grepl("*[No passage cited]*", statements$text, fixed = TRUE)
  any(answer_has_link(statements$text[
    !statements$block %in% statements$block[labeled]
  ]))
}

# Whether each text links to one of the pages that a web search found. Rill
# never sees what the search read there, so it can't check what the text says.
answer_links_to <- function(text, found) {
  address <- "\\]\\(\\s*<?\\K(?:[^\\s()<>]|\\([^\\s()]*\\))+"
  links <- regmatches(text, gregexpr(address, text, perl = TRUE))
  vapply(links, \(one) any(link_key(one) %in% link_key(found)), NA)
}

# What the Reader did isn't in the story, so no passage can back it.
answer_is_note <- function(text) {
  grepl(
    "^(your (notes?|highlights?)|you (wrote|noted|marked|highlighted))\\b",
    text,
    ignore.case = TRUE
  )
}

# A statement about what a copy lacks, or about where Rill looked. "I couldn't
# verify this statement" is what Rill used to put in place of a sentence it
# rejected, and answers saved then still have it.
answer_is_gap <- function(text) {
  grepl(
    paste0(
      "^(the|this) ((saved|reading|feed) )?",
      "(story|article|post|piece|text|copy|excerpt)\\b.*",
      "\\b(doesn['\u2019]t|does not|didn['\u2019]t|never) ",
      "(say|tell|mention|give|include|specify|provide|answer|explain|state|",
      "report|show|link|name|discuss|cover)\\b",
      "|^(the|this|both|my|its)\\b.{0,60}\\b(copy|copies|excerpt|excerpts)\\b.*",
      "\\b(may|might|could|is|are|was|only|cut|stops|ends)\\b",
      "|^(but |so |sorry, )?I (can['\u2019]?t|cannot|couldn['\u2019]t|didn['\u2019]t|",
      "looked|searched|found (no|nothing)|checked)\\b",
      "|^No (story|stories|other story|highlights?)\\b"
    ),
    text,
    ignore.case = TRUE,
    perl = TRUE
  )
}

# What Rill checks in an answer ----------------------------------------------
#
# Rill can tell that a passage is in the story, and that a number or a direct
# quotation is. It can't tell whether a sentence means the same as its passage.
# An earlier version guessed from words such as "not", and replaced sentences
# that were right. So Rill never removes a sentence. It adds a short note where
# something can be looked up and isn't there, and the Reader has the passage.

answer_doubts <- function() {
  c(
    quantity = "Number not in the source",
    quotation = "Quotation not in the source"
  )
}

# The words and amounts an answer can draw on. `texts` are what the model was
# shown, as the page shows it. What the Reader asked or wrote is kept apart,
# because a number in a question or a note isn't one that the story gives.
answer_basis <- function(texts, question = NULL) {
  text <- paste(unlist(texts), collapse = "\n")
  basis <- list(
    amounts = answer_amounts(answer_number_words(text)),
    words = tolower(evidence_fold(text)$text)
  )
  if (length(unlist(question))) {
    basis$asked <- answer_basis(question)
  }
  basis
}

# A sentence without the parts that only repeat what the Reader wrote, so they
# aren't held against the source: what it denies, what it can't find in the
# story, and what it says the Reader said. "The fare is $81, not $90" still says
# $81.
answer_claimed <- function(statement) {
  # Nobody writes a sentence this long, and it would take seconds to read.
  if (nchar(statement) > 600L) {
    return(statement)
  }
  no <- "(?:\\b(?:not|cannot|never|nor|neither|nothing|nowhere|none)\\b|n['\u2019]t\\b)"
  on <- "(?:(?![;:]|,? (?:but|so|while|though|although|because|since) |, and ).)*"
  story <- "(?:story|article|passage|source|text|piece|post|page|copy)"
  missing <- paste0(
    "\\b(?:say|said|state|stated|mention|mentioned|give|given|confirm|",
    "confirmed|specify|specified|support|supported|quote|quoted|report|",
    "reported|show|shown|found|listed|appears?|come from|",
    "(?<=never )(?:says|states|mentions|gives|confirms)|",
    "(?:in|from|by) (?:the|this|that|any) (?:\\w+ )?",
    story,
    "|(?<!and )(?:the|this) ",
    story,
    " (?:says|states|mentions|gives|reports))\\b"
  )
  said <- paste0(
    "(?:asked|ask|mentioned|mention|said|say|suggested|suggest|gave|give|",
    "quoted|quote|wrote|meant|mean|thought|think|heard|read|remember|told|",
    "noted|marked|highlighted|saved|wanted|want|preferred|prefer|liked|like|",
    "planned|plan|allowed|allow)\\b"
  )
  you <- paste0("\\byou(?:['\u2019]ve| have| just| also| first)* ", said)
  spans <- c(
    # "$81 isn't in the story", "It may be $81, but the story doesn't say".
    paste0("[^;:]*?", no, "[^,;:]{0,40}?", missing, on),
    # "It isn't $81", "The story has no fare of $81", "whether it's $81".
    paste0("(?:", no, "|(?<!with )\\bno\\b|\\bwhether\\b)", on),
    "\\bwithout (?:mention|giv|say|stat|confirm)[^,;:]*",
    "\\b(?:rather than|instead of)\\b[^,;:]*",
    # "The $81 you mention", "You asked about $81", "Your $81".
    paste0("\\S*[0-9]\\S*(?: [\\w'\u2019]+){0,4},? ", you),
    paste0(you, "[^,;:]*"),
    # "As your note says, allow 30 minutes".
    paste0("\\byour (?:notes?|highlights?)\\b", on),
    paste0(
      "\\byour (?:questions?|figure|number|price|estimate|plans?|budget|",
      "preference|\\S*[0-9])[^,;:]*"
    )
  )
  for (span in spans) {
    statement <- gsub(paste0("(?i)", span), " ", statement, perl = TRUE)
  }
  statement
}

# "Twenty-four minutes" backs up "24 minutes".
answer_number_words <- function(text) {
  split <- \(words) strsplit(words, " ", fixed = TRUE)[[1L]]
  small <- split(paste(
    "one two three four five six seven eight nine ten eleven twelve thirteen",
    "fourteen fifteen sixteen seventeen eighteen nineteen"
  ))
  tens <- split("twenty thirty forty fifty sixty seventy eighty ninety")
  by_ten <- 10L * (seq_along(tens) + 1L)
  values <- c(
    stats::setNames(seq_along(small), small),
    stats::setNames(by_ten, tens),
    stats::setNames(
      rep(by_ten, each = 9L) + 1:9,
      paste(rep(tens, each = 9L), small[1:9])
    )
  )
  found <- gregexpr(
    paste0(
      "\\b(?:(?:",
      paste(tens, collapse = "|"),
      ")(?:[- ](?:",
      paste(small[1:9], collapse = "|"),
      "))?|",
      paste(rev(small), collapse = "|"),
      ")\\b"
    ),
    text,
    ignore.case = TRUE,
    perl = TRUE
  )
  words <- tolower(gsub("-", " ", regmatches(text, found)[[1L]], fixed = TRUE))
  regmatches(text, found) <- list(as.character(values[words]))
  text
}

# Each amount in some text, so "1.2 million" is 1200000, with its unit or
# currency when that is a common one. `scaled` is a second reading of a number
# whose "million" is elsewhere, as in "$1.2 to $1.5 million". `plain` is TRUE for
# a small count such as the 3 in "3 main points", which says nothing about the
# story. `negative` is TRUE after a minus sign, or the word. `falls` is TRUE near
# a word such as "fell" or "loss", which can stand in for one.
answer_amounts <- function(text) {
  units <- strsplit(
    paste(
      "second minute hour day week month year person passenger seat mile",
      "kilometer meter centimeter millimeter gram kilogram liter pound dollar",
      "euro yen cent percent"
    ),
    " ",
    fixed = TRUE
  )[[1L]]
  aliases <- c(
    people = "person",
    sec = "second",
    min = "minute",
    hr = "hour",
    km = "kilometer",
    kg = "kilogram",
    cm = "centimeter",
    mm = "millimeter",
    usd = "dollar",
    eur = "euro",
    gbp = "pound",
    `%` = "percent",
    `$` = "dollar",
    "\u20ac" = "euro",
    "\u00a3" = "pound",
    "\u00a5" = "yen"
  )
  words <- c(units, grep("^[a-z]+$", names(aliases), value = TRUE))
  text <- tolower(gsub("[*_`]", "", text))
  text <- gsub("(?<=[0-9]),(?=[0-9]{3}(?![0-9]))", "", text, perl = TRUE)
  gap <- "[-\u2010\u2011\\s\\p{Zs}]*"
  pattern <- paste0(
    "((?:(?<![^\\s(\\[|])[-\u2010\u2011\u2013\u2212]|\\b(?:minus|negative)\\s+)",
    "(?=\\p{Sc}?[0-9])|)",
    "(\\p{Sc}?)([0-9]+(?:\\.[0-9]+)*)",
    "(?:",
    gap,
    "(hundred|thousand|million|billion|trillion|(?<=[0-9])(?:k|mn?|bn?|tn))\\b)?",
    "(?:",
    gap,
    "(%|\\p{Sc}(?![0-9])|(?:",
    paste(words, collapse = "|"),
    ")(?=s?\\b)))?"
  )
  at <- gregexpr(pattern, text, perl = TRUE)
  found <- regmatches(text, at)[[1L]]
  part <- \(group) sub(pattern, group, found, perl = TRUE)
  number <- part("\\3")
  decimal <- grepl("^[0-9]+\\.[0-9]+$", number)
  number[decimal] <- sub("\\.?0+$", "", number[decimal])
  currency <- part("\\2")
  unit <- ifelse(nzchar(currency), currency, part("\\5"))
  short <- unit %in% names(aliases)
  unit[short] <- aliases[unit[short]]
  scale <- part("\\4")
  # Without a currency, 120m can be meters and 18b a section.
  short <- nchar(scale) %in% 1:2 & !nzchar(currency)
  amount <- answer_scaled(number, ifelse(short, "", scale))
  scaled <- ifelse(
    short | !nzchar(scale),
    answer_scaled(
      number,
      ifelse(short, scale, answer_later_scale(text, at[[1L]], scale, unit))
    ),
    amount
  )
  negative <- nzchar(part("\\1"))
  data.frame(
    number = amount,
    scaled = scaled,
    unit = unit,
    negative = negative,
    falls = if (length(found)) answer_near_fall(text, at[[1L]]) else logical(),
    plain = !negative &
      !nzchar(unit) &
      !nzchar(scale) &
      grepl("^([0-9]|10)$", number)
  )
}

answer_scaled <- function(number, scale) {
  powers <- c(
    hundred = 2L,
    thousand = 3L,
    k = 3L,
    million = 6L,
    m = 6L,
    mn = 6L,
    billion = 9L,
    b = 9L,
    bn = 9L,
    trillion = 12L,
    tn = 12L
  )
  scaled <- nzchar(scale) & grepl("^[0-9]+(\\.[0-9]+)?$", number)
  number[scaled] <- format(
    as.numeric(number[scaled]) * 10^powers[scale[scaled]],
    scientific = FALSE,
    trim = TRUE,
    digits = 15L
  )
  number
}

# The scale a number shares with the one after it, as in "$1.2 to $1.5 million",
# or with the whole table, as in "in millions". Otherwise "".
answer_later_scale <- function(text, at, scale, unit) {
  words <- "(hundred|thousand|million|billion|trillion)"
  table <- paste0(
    "(?:\\bin\\s+(?:us)?\\p{Sc}?\\s*|\\p{Sc}\\s*|\\busd\\s+)",
    words,
    "s?\\b"
  )
  stated <- regmatches(text, regexpr(table, text, perl = TRUE))
  # "500 people" says what it counts, so it isn't from a table of millions.
  money <- unit %in% c("", "dollar", "euro", "pound", "yen")
  later <- rep("", length(unit))
  if (length(stated)) {
    later[money] <- sub(table, "\\1", stated, perl = TRUE)
  }
  if (length(unit) < 2L) {
    return(later)
  }
  between <- substring(
    text,
    utils::head(at + attr(at, "match.length"), -1L),
    at[-1L] - 1L
  )
  joined <- grepl(
    "^[\\s,]*(?:[-\u2013\u2014]|to|and|or|through)[\\s]*(?:us)?$",
    between,
    perl = TRUE
  )
  for (index in rev(which(joined))) {
    if (money[[index]]) {
      following <- if (nzchar(scale[[index + 1L]])) scale else later
      later[[index]] <- following[[index + 1L]]
    }
  }
  later
}

answer_near_fall <- function(text, at) {
  words <- paste0(
    "\\b(?:minus|negative|below|under|down|off|less|fewer|behind|deficit|",
    "f[ae]ll|drop|declin|decreas|los[eist]|lower|cut|reduc|shr[aiu]nk|slid|",
    "slump|s[aiu]nk|plung|tumbl|contract|worse|short)"
  )
  falls <- as.integer(gregexpr(words, text, perl = TRUE)[[1L]])
  if (falls[[1L]] < 0L) {
    return(rep(FALSE, length(at)))
  }
  before <- c(-Inf, falls, Inf)
  index <- findInterval(at, before)
  at - before[index] <= 80 | before[index + 1L] - at <= 80
}

# A number is wrong when the source never has it, or only has it with other
# units: a ferry's 120 passengers aren't a 120-minute crossing, or $120. Nor is
# $120 million. The same goes for 18% when the source has -18%, unless the side
# without the minus sign says that something fell.
answer_has_amounts <- function(statement, basis) {
  claimed <- answer_amounts(statement)
  known <- vapply(
    seq_len(nrow(claimed)),
    function(index) {
      readings <- c(claimed$number[[index]], claimed$scaled[[index]])
      units <- basis$amounts$unit[
        (basis$amounts$number %in%
          readings |
          basis$amounts$scaled %in% readings) &
          (basis$amounts$negative == claimed$negative[[index]] |
            ifelse(
              basis$amounts$negative,
              claimed$falls[[index]],
              basis$amounts$falls
            ))
      ]
      unit <- claimed$unit[[index]]
      if (!length(units)) {
        return(claimed$plain[[index]])
      }
      !nzchar(unit) || unit %in% units || !all(nzchar(units))
    },
    NA
  )
  all(known)
}

# A word or two in quotation marks may be the model's own way of speaking.
answer_has_quotations <- function(statement, basis) {
  quoted <- regmatches(statement, answer_quotations(statement))[[1L]]
  words <- \(text) lengths(strsplit(trimws(text), "\\s+"))
  quoted <- quoted[words(quoted) >= 3L]
  # A shortened quotation has to be right on both sides of the gap.
  pieces <- unlist(strsplit(
    gsub("^.|.$", "", quoted),
    "\\.{3}|\u2026|\\[[^]]*\\]"
  ))
  pieces <- gsub("^[\\s\\p{P}]+|[\\s\\p{P}]+$", "", pieces, perl = TRUE)
  all(vapply(
    pieces,
    function(piece) {
      grepl(tolower(evidence_fold(piece)$text), basis$words, fixed = TRUE)
    },
    NA
  ))
}

# What is wrong with a statement, or "". A marker needs a passage. The rest goes
# by what the model was shown, so it holds for sentences without a marker too.
# A sentence is covered when its paragraph has a marker. The source can't settle
# what a Reader's own note says, or what a page from a web search does.
answer_check <- function(statement, passages, basis, covered) {
  markers <- gregexpr("\\[\\^[0-9]+\\]", statement, perl = TRUE)
  ids <- unique(gsub("[^0-9]", "", regmatches(statement, markers)[[1L]]))
  if (!all(ids %in% vapply(passages, \(x) as.character(x$id), ""))) {
    return("marker")
  }
  if (!length(ids) && answer_links_to(statement, basis$found)) {
    return("")
  }
  plain <- answer_plain_text(answer_unwrap(statement))
  plain <- sub(answer_list_mark(), "", plain, perl = TRUE)
  if (answer_is_note(plain) || (!length(ids) && answer_is_background(plain))) {
    return("")
  }
  found <- answer_unsupported(plain, basis)
  if (!nzchar(found) || is.null(basis$asked)) {
    return(found)
  }
  asked <- basis
  asked$amounts <- rbind(basis$amounts, basis$asked$amounts)
  asked$words <- paste(basis$words, basis$asked$words)
  found <- answer_unsupported(plain, asked)
  if (nzchar(found) || !covered || answer_is_reading(plain)) {
    return(found)
  }
  # Only the Reader wrote it. Beside a citation, a sentence can repeat that but
  # not claim it.
  answer_unsupported(answer_claimed(plain), basis)
}

answer_unsupported <- function(statement, basis) {
  if (!answer_has_amounts(statement, basis)) {
    "quantity"
  } else if (!answer_has_quotations(statement, basis)) {
    "quotation"
  } else {
    ""
  }
}

answer_list_mark <- function() {
  "^\\s*(?:[-*+]|[0-9]+[.)]|#+|>)(?:\\s+|$)"
}

# An answer in statements, with the paragraph or list item each belongs to.
answer_statements <- function(text) {
  boundaries <- answer_boundaries(text)
  statements <- regmatches(text, boundaries, invert = TRUE)[[1L]]
  between <- regmatches(text, boundaries)[[1L]]
  starts <- grepl("\n[ \t]*\\r?\n", between, perl = TRUE) |
    (grepl("\n", between, fixed = TRUE) &
      grepl(answer_list_mark(), statements[-1L], perl = TRUE))
  list(
    text = statements,
    boundaries = boundaries,
    block = cumsum(c(TRUE, starts))
  )
}

# The statements whose paragraph or list item cites a passage.
answer_covered <- function(statements) {
  marked <- grepl("\\[\\^[0-9]+\\]", statements$text)
  statements$block %in% statements$block[marked]
}

answer_checks <- function(statements, passages, basis) {
  checks <- mapply(
    answer_check,
    statements$text,
    covered = answer_covered(statements),
    MoreArgs = list(passages = passages, basis = basis),
    USE.NAMES = FALSE
  )
  # "Background:" covers the paragraph it starts.
  first <- statements$text[match(statements$block, statements$block)]
  first <- sub(answer_list_mark(), "", first, perl = TRUE)
  linked <- answer_links_to(statements$text, basis$found)
  searched <- statements$block %in% statements$block[linked]
  checks[
    (answer_is_background(first) | searched) &
      !grepl("\\[\\^[0-9]+\\]", statements$text)
  ] <- ""
  checks
}

# The answer as Rill keeps it: every sentence the model wrote, with a note after
# each one that has a number or a quotation the source lacks.
answer_checked_text <- function(text, passages, basis) {
  text <- without_footnotes(text)
  statements <- answer_statements(text)
  doubts <- answer_doubts()[answer_checks(statements, passages, basis)]
  doubted <- !is.na(doubts)
  noted <- statements$text
  noted[doubted] <- answer_note(noted[doubted], doubts[doubted])
  # The page can't tell where a link came from, so this has to happen here.
  bare <- setdiff(
    answer_uncited(statements, basis$found %||% character()),
    answer_uncited(statements)
  )
  noted[bare] <- answer_note(noted[bare], "No passage cited")
  regmatches(text, statements$boundaries, invert = TRUE) <- list(noted)
  text
}

# Put a note after some text, before the line break that ends it.
answer_note <- function(text, note) {
  paste0(
    sub("\\s+$", "", text),
    " *[",
    note,
    "]*",
    regmatches(text, regexpr("\\s*$", text))
  )
}

# The statements that end a paragraph or list item without any passage. One
# marker covers its paragraph: the Reader can see which sentences have none, and
# a label on each would bury the answer.
answer_uncited <- function(statements, found = NULL) {
  text <- statements$text
  # What a web search found can only be cited with a link.
  linked <- if (is.null(found)) {
    answer_has_link(text)
  } else {
    answer_links_to(text, found)
  }
  marked <- grepl("\\[\\^[0-9]+\\]", text) | linked
  ends <- lapply(
    split(seq_along(text), statements$block),
    function(at) {
      block <- paste(text[at], collapse = " ")
      written <- answer_unwrap(block)
      written <- trimws(sub(answer_list_mark(), "", written, perl = TRUE))
      plain <- trimws(gsub("[*_#]+", "", written))
      if (
        any(marked[at]) ||
          !grepl("[\\p{L}\\p{N}]", plain, perl = TRUE) ||
          # Headings, and lines that introduce what follows.
          grepl("^\\s*#", block) ||
          grepl(":$", plain) ||
          grepl("^\\*\\*[^*]+\\*\\*[.:]?$", written) ||
          # Tables and code have no place for a label.
          grepl("^\\s*(\\||```)", block) ||
          answer_is_reading(plain) ||
          answer_is_background(plain) ||
          answer_is_note(plain) ||
          answer_is_gap(plain)
      ) {
        return(NULL)
      }
      utils::tail(at[grepl("\\S", text[at])], 1L)
    }
  )
  as.integer(unlist(ends))
}

# An answer with its labels, and its markers left as they are.
answer_with_gap_notes <- function(text, passages) {
  if (!length(passages)) {
    return(paste0(
      text,
      if (!answer_has_link(text)) "\n\n*No passage cited.*"
    ))
  }
  parts <- answer_statements(text)
  uncited <- answer_uncited(parts)
  parts$text[uncited] <- answer_note(parts$text[uncited], "No passage cited")
  regmatches(text, parts$boundaries, invert = TRUE) <- list(parts$text)
  text
}

# In a mixed answer the footer for a wholly uncited reply isn't enough.
# This identifies missing markers, not whether the prose follows from a quote.
answer_with_gaps <- function(text, passages, document, plain_text = FALSE) {
  if (plain_text) {
    notes <- c(answer_doubts(), "No passage cited")
    return(answer_plain_text(gsub(
      paste0("\\*(\\[(?:", paste(notes, collapse = "|"), ")\\])\\*"),
      "\\1",
      answer_with_gap_notes(text, passages)
    )))
  }
  parts <- answer_statements(text)
  boundaries <- parts$boundaries
  statements <- parts$text
  marked <- grepl("\\[\\^[0-9]+\\]", statements)
  uncited <- answer_uncited(parts)
  statements[uncited] <- answer_note(statements[uncited], "No passage cited")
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
  text <- without_footnotes(without_provider_marks(text))
  passages <- numbered_passages(text, passages)
  if (show_gaps && !streaming) {
    text <- if (length(passages)) {
      answer_with_gaps(text, passages, document)
    } else {
      answer_markers(text, passages, document, show_gaps)
    }
    return(answer_marked_notes(answer_marked_voices(text)))
  }
  if (streaming) {
    # Rill checks links once the answer is whole. Until then they are words.
    text <- answer_known_links(text, character())
    # Hold back what could be the start of a marker or a link.
    text <- sub(
      "\\s*\\[(\\^[0-9]*|[^\\]\\n^][^\\]\\n]*(\\](\\([^)\\n]*)?)?)?$",
      "",
      text,
      perl = TRUE
    )
    text <- sub("\\s+$", "", text)
  }
  answer_markers(text, passages, document, show_gaps)
}

# A passage's number is its place in the answer, whatever the model called it.
numbered_passages <- function(text, passages) {
  found <- regmatches(text, gregexpr("\\[\\^[0-9]+\\]", text))[[1L]]
  ids <- unique(gsub("[^0-9]", "", found))
  known <- vapply(passages, \(passage) as.character(passage$id), "")
  ids <- ids[ids %in% known]
  Map(
    function(passage, id) c(passage, list(number = match(id, ids))),
    passages,
    known,
    USE.NAMES = FALSE
  )
}

# What isn't from a passage looks different from what is: the model's own
# reading, what it knew already, and what Rill couldn't back up.
answer_marked_voices <- function(text) {
  gsub(
    paste0(
      "(?im)^([ \t]*(?:(?:[-*+]|[0-9]+[.)])[ \t]+)?)",
      "(?:([*_]{1,3})(my reading|background)(?::\\2|\\2:)",
      "|(my reading|background):)[ \t]*"
    ),
    "\\1<rill-voice>\\3\\4:</rill-voice> ",
    text,
    perl = TRUE
  )
}

answer_marked_notes <- function(text) {
  notes <- \(x) paste(x, collapse = "|")
  text <- gsub(
    paste0("\\*\\[(", notes(answer_doubts()), ")\\]\\*"),
    "<rill-doubt>\\1</rill-doubt>",
    text
  )
  gsub(
    "\\*\\[(No passage cited)\\]\\*",
    "<rill-gap>\\1</rill-gap>",
    text
  )
}

answer_markers <- function(text, passages, document, show_gaps) {
  markers <- gregexpr(" *\\[\\^[0-9]+\\]", text, perl = TRUE)
  ids <- gsub("[^0-9]", "", regmatches(text, markers)[[1L]])
  written <- regmatches(text, markers, invert = TRUE)[[1L]]
  marks <- vapply(
    seq_along(written),
    function(index) {
      passage <- Filter(
        \(passage) identical(as.character(passage$id), ids[index]),
        passages
      )
      if (length(passage)) {
        evidence_mark(
          passage[[1L]],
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
  paste0(written, marks, collapse = "")
}

# The sentence a marker follows, in the words the chat shows. The browser looks
# for them there, so a link is its words and not its address.
answer_claim <- function(text) {
  text <- trimws(text)
  parts <- regmatches(text, answer_boundaries(text), invert = TRUE)[[1L]]
  line <- answer_unwrap(utils::tail(parts, 1L))
  line <- sub("^\\s*([-+*>#]+|[0-9]+[.)])\\s+", "", line, perl = TRUE)
  # In a table, the words in the marker's own cell.
  line <- sub("^\\s*\\|.*\\|", "", line, perl = TRUE)
  shown <- readable_text(commonmark::markdown_html(
    trimws(line),
    extensions = TRUE
  ))
  # Emphasis can start in an earlier sentence or end after the marker.
  trimws(gsub(
    "(?<!\\S)[*_`]+(?=\\S)|(?<=\\S)[*_`]+(?=\\W|$)",
    "",
    shown,
    perl = TRUE
  ))
}

# The number in an answer that opens a passage. The chat drops buttons from what a
# model writes, so evidence.js supplies them. It finds the claim in the answer and
# the quotation in the story by their words.
evidence_mark <- function(passage, claim, document = NULL) {
  source <- passage$source
  place <- if (is.null(source)) document else source
  kind <- if (is.null(source)) {
    "story"
  } else if (is.null(source$url)) {
    "library"
  } else {
    "web"
  }
  rill_element(
    "passage",
    number = as.character(passage$number),
    kind = kind,
    label = if (answer_is_reading(claim)) {
      "Passage for this interpretation"
    } else {
      switch(
        kind,
        story = "Quoted from the story",
        library = "Quoted from another story",
        web = "Quoted from the web"
      )
    },
    claim = claim,
    quote = passage$quote,
    title = place$title,
    limits = if (identical(kind, "story") && !is.null(document)) {
      rill_document_limitations(document)
    },
    `document-id` = if (!identical(kind, "web")) place$document_id,
    `entry-id` = source$entry_id,
    url = source$url,
    host = if (identical(kind, "web")) link_preview_host(source$url)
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
# positions, so their passages also have to be in what the model was sent. A
# passage from anywhere else was checked when the answer was saved.
verified_passages <- function(run, document) {
  if (
    !length(run$evidence) ||
      !identical(run$status, "completed") ||
      !identical(run$terminal_reason, "complete") ||
      !answer_copy_matches(run$pinned_inputs, document)
  ) {
    return(list())
  }
  story <- answer_source(document)
  sent <- evidence_text(rill_agent_document_text(document$markdown)$text)
  Filter(
    function(passage) {
      if (!store_scalar_string(passage$quote)) {
        return(FALSE)
      }
      if (!is.null(passage$source)) {
        return(store_scalar_string(passage$source$title))
      }
      legacy <- !isTRUE(run$has_positions) &&
        is.null(passage$start) &&
        is.null(passage$end) &&
        !identical(run$pinned_inputs$policy_version, question_policy_version())
      story$shown <- if (legacy) sent else story$text
      location <- answer_locate(story, passage$quote)
      is.list(location) &&
        identical(location$quote, passage$quote) &&
        (legacy ||
          (identical(location$start, passage$start) &&
            identical(location$end, passage$end)))
    },
    run$evidence
  )
}

# Keep only the passages this copy still has. The words stay as they were saved.
verified_answer <- function(run, document) {
  if (!store_scalar_string(run$response_text)) {
    return(run)
  }
  retained <- cited_evidence(
    run$response_text,
    verified_passages(run, document)
  )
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
    if (!length(run$evidence) && !answer_has_web_source(run$response_text)) {
      "\n\n*No passage cited.*"
    }
  )
}

passage_question_max_characters <- function() {
  2000L
}

# A question about a passage the Reader selected.
passage_question <- function(passage, question) {
  paste0("> ", passage, "\n\n", trimws(question))
}

# The other way around. A question without a passage has only `question`.
passage_question_parts <- function(text) {
  pattern <- "^> ([^\n]+)\n\n(.*)$"
  if (!grepl(pattern, text, perl = TRUE)) {
    return(list(question = text))
  }
  list(
    passage = sub(pattern, "\\1", text, perl = TRUE),
    question = sub(pattern, "\\2", text, perl = TRUE)
  )
}
