# What code can check about an issue before anyone reads it. A model edits the
# draft too, but only these checks decide whether it may be published.

# `errors` keep an issue from being published. `warnings` are for the editor,
# who can tell a sum or an apt "quietly" from a mistake. `stories` are what the
# writer was given, named by ID. `notes` are the Reader's own, on passages they
# marked, and stay between the Reader and the writer.
newsletter_check <- function(text, stories, notes = list()) {
  targets <- newsletter_link_targets(text)
  unknown <- setdiff(targets, names(stories))
  cited <- stories[intersect(names(stories), targets)]
  prose <- newsletter_prose(text)
  list(
    errors = c(
      if (is.null(newsletter_parts(text))) {
        "It needs a title on the first line, after a single #, and then text."
      },
      if (length(unknown)) {
        paste0(
          "These links don't go to one of the stories: ",
          paste(unknown, collapse = ", "),
          ". Link to a story by its ID, such as [words](S3)."
        )
      },
      if (!length(cited)) {
        "It doesn't link to any of the stories."
      },
      newsletter_link_problems(text),
      if (grepl("!\\[|<[A-Za-z/!]|https?://|www\\.", text)) {
        "Take out the images, HTML and web addresses."
      },
      newsletter_quote_problems(prose, stories),
      newsletter_note_problems(text, stories, notes)
    ),
    warnings = c(
      newsletter_number_problems(prose, cited),
      newsletter_tells(prose)
    )
  )
}

# The title, and the text below it. NULL when either is missing.
newsletter_parts <- function(text) {
  parts <- regmatches(
    text,
    regexec("^\\s*#[ \t]+([^\n]+)\n(.*)$", text)
  )[[1L]]
  if (length(parts) != 3L) {
    return(NULL)
  }
  title <- newsletter_label(evidence_text(newsletter_prose(parts[[2L]])))
  body <- trimws(parts[[3L]])
  if (nzchar(title) && nzchar(body)) list(title = title, body = body)
}

newsletter_link_pattern <- "\\[([^][]*)\\]\\(([^()]*)\\)"

newsletter_link_targets <- function(text, all = FALSE) {
  links <- regmatches(text, gregexpr(newsletter_link_pattern, text))[[1L]]
  targets <- trimws(sub(newsletter_link_pattern, "\\2", links))
  if (all) targets else unique(targets)
}

# Markdown has other ways to write a link, and Rill would lose the story behind
# one of those.
newsletter_link_problems <- function(text) {
  links <- xml2::xml_find_all(newsletter_tree(text), "//link | //image")
  found <- sort(newsletter_link_targets(text, all = TRUE))
  if (
    !identical(sort(xml2::xml_attr(links, "destination")), found) ||
      grepl("\\]\\[|\\[S[0-9]+\\]", newsletter_prose(text))
  ) {
    "Write every link as [words](S3), with only the story's ID in parentheses."
  }
}

newsletter_tree <- function(text) {
  xml2::xml_ns_strip(xml2::read_xml(commonmark::markdown_xml(text)))
}

newsletter_prose <- function(text) {
  gsub(newsletter_link_pattern, "\\1", text)
}

# The text of each paragraph, heading, and list item, as the page will show it. A
# line that only wraps isn't a new paragraph.
newsletter_paragraphs <- function(
  text,
  nodes = "//paragraph | //heading | //code_block | //html_block"
) {
  page <- newsletter_tree(text)
  breaks <- xml2::xml_find_all(page, "//softbreak | //linebreak")
  xml2::xml_text(breaks) <- " "
  xml2::xml_text(xml2::xml_find_all(page, nodes))
}

# A quotation never runs over a paragraph, so one stray mark can't pair up with
# the next one down the page. One that isn't closed runs to the end.
newsletter_quote_pattern <- "\u201c[^\u201d]+\u201d?|\"[^\"]+\"?"

# Any other kind of quotation mark. A single one also stands for what is left
# out of a word, so it has to open before a word and close after one.
newsletter_odd_quote_pattern <- paste0(
  "(?is)[\u00ab\u00bb\u201e\u201a\u2039\u203a].*|",
  "(?<![^\\s(\\[{\u2013\u2014-])['\u2018\u2019]",
  "(?!(?:\\d\\ds?|n|em|til|tis|twas|cause|round|bout)\\b)",
  "\\S(?:.*?\\S)?['\u2019](?![\\p{L}\\p{N}])"
)

newsletter_quote_problems <- function(prose, stories) {
  found <- function(paragraphs, pattern) {
    unlist(regmatches(paragraphs, gregexpr(pattern, paragraphs, perl = TRUE)))
  }
  paragraphs <- newsletter_paragraphs(prose)
  quotes <- c(
    found(paragraphs, newsletter_quote_pattern),
    newsletter_paragraphs(
      prose,
      "//block_quote//*[self::paragraph or self::heading or self::code_block]"
    )
  )
  # American style puts a comma or a period inside the closing mark.
  quotes <- unique(gsub(
    "^[\u201c\"]|[\\s.,;:!?\u201d\"]+$",
    "",
    quotes,
    perl = TRUE
  ))
  sources <- paste(
    vapply(stories, \(story) paste(story$title, story$text), ""),
    collapse = " | "
  )
  folded <- evidence_fold(sources)
  copied <- vapply(
    quotes,
    \(quote) !is.null(evidence_location(quote, sources, folded)),
    logical(1)
  )
  odd <- found(
    gsub(newsletter_quote_pattern, " ", paragraphs, perl = TRUE),
    newsletter_odd_quote_pattern
  )
  c(
    if (!all(copied)) {
      paste0(
        "These words are quoted but aren't in any story exactly: ",
        paste0("\u201c", quotes[!copied], "\u201d", collapse = ", "),
        ". Copy the exact words, or don't quote them."
      )
    },
    if (length(odd)) {
      paste0(
        "These quotations need double quotation marks: ",
        paste(odd, collapse = ", "),
        "."
      )
    }
  )
}

newsletter_number_problems <- function(prose, cited) {
  # The numbers that a list or a footnote starts with aren't facts.
  prose <- gsub("(?m)^\\s*[0-9]+[.)]\\s|\\^[0-9]+\\^", " ", prose, perl = TRUE)
  numbers <- function(text) {
    found <- gregexpr("[0-9][0-9,]*(\\.[0-9]+)?", text)
    unique(gsub(",", "", unlist(regmatches(text, found))))
  }
  known <- numbers(vapply(cited, \(story) paste(story$title, story$text), ""))
  missing <- setdiff(numbers(prose), known)
  if (length(missing)) {
    paste0(
      "These numbers aren't in the stories it links: ",
      paste(missing, collapse = ", "),
      ". Keep one only if it follows from numbers that are."
    )
  }
}

newsletter_tells <- function(prose) {
  tells <- c(
    "\u2014",
    "\\bquietly\\b",
    "\\bturns out\\b",
    "\\bworth noting\\b",
    "\\bhere['\u2019]s the thing\\b",
    "\\breminder that\\b",
    "\\bin other words\\b",
    "\\bthe real question\\b",
    "\\bnot just\\b",
    "\\btestament to\\b",
    "\\bunderscores?\\b",
    "\\bisn['\u2019]t (just )?[^.,;]+[.,;] it['\u2019]s\\b"
  )
  found <- unlist(lapply(tells, function(tell) {
    regmatches(prose, regexpr(tell, prose, ignore.case = TRUE, perl = TRUE))
  }))
  if (length(found)) {
    paste0(
      "These read as machine-written: ",
      paste0("\u201c", found, "\u201d", collapse = ", "),
      ". Rewrite them unless they're part of a quotation."
    )
  }
}
