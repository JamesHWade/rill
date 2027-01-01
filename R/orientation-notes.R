# Notes in the margin of a picked story. Each marks one passage and adds what
# the passage leaves out. A weak note costs the Reader more than a missing one,
# so Rill drops those that restate, praise, or pad instead of showing them.

orientation_note_limit <- function() {
  3L
}

# The question is a small heading, so it has to be quick to read.
orientation_question_limit <- function() {
  12L
}

orientation_note_kinds <- function() {
  c(key = "Key claim", check = "Check this", limit = "Limit")
}

# Wording that would fit any article, and so says nothing about this one.
orientation_stock_phrases <- function() {
  c(
    "\\bdelv(e|es|ed|ing)\\b",
    "\\bunderscor(e|es|ed|ing)\\b",
    "\\bshowcas(e|es|ed|ing)\\b",
    "\\b(testament|reminder) (to|of|that)\\b",
    "\\b(pivotal|crucial|groundbreaking|insightful|fascinating|compelling)\\b",
    "\\b(game[- ]chang|thought[- ]provok|eye[- ]open|ever[- ]evolv)\\w+",
    "\\b(must[- ]read|deep dive|food for thought|key takeaway)\\b",
    "\\b(evolving|changing|current) landscape\\b",
    "\\bshed(s|ding)? light\\b",
    "\\brais(e|es|ing) \\w+ questions\\b",
    "\\b(worth|important) (noting|to note|remembering|to remember)\\b",
    "\\bhighlight(s|ing)? (the|how) (\\w+ )?(importance|need|value|potential)\\b",
    "\\b(valuable|key|deep|useful|fresh) (insights?|perspectives?)\\b",
    "\\bin today's\\b",
    "\\bnot (just|only|merely|simply)\\b"
  )
}

# Every stock phrase in `text`, as written there.
orientation_stock_phrases_in <- function(text) {
  text <- gsub("\u2019", "'", paste(text, collapse = "\n"), fixed = TRUE)
  unlist(lapply(orientation_stock_phrases(), function(pattern) {
    regmatches(text, gregexpr(pattern, text, TRUE, perl = TRUE))[[1L]]
  }))
}

# Numbers, and words long enough to carry meaning, cut short so that "counted"
# matches "counts".
orientation_content_words <- function(text) {
  text <- tolower(text)
  words <- regmatches(
    text,
    gregexpr("[[:alpha:]]{4,}|[0-9][0-9.,]*", text)
  )[[1L]]
  unique(substr(words, 1L, 5L))
}

orientation_echoes <- function(note, text) {
  words <- orientation_content_words(note)
  length(words) > 0L &&
    mean(words %in% orientation_content_words(text)) > 0.6
}

# Why Rill won't show a note, or NULL.
orientation_note_problem <- function(note, passage, interpretation) {
  if (lengths(strsplit(trimws(note), "\\s+")) > 24L) {
    "is longer than 24 words"
  } else if (length(orientation_stock_phrases_in(note))) {
    "uses a stock phrase"
  } else if (orientation_echoes(note, passage)) {
    "restates its passage"
  } else if (orientation_echoes(note, interpretation)) {
    "repeats the reason for the pick"
  }
}

orientation_note_text <- function(value) {
  if (store_scalar_string(value)) trimws(value) else ""
}

# The notes worth showing, in reading order. `supplied` is the text the agent
# saw and `story` the whole of it. A passage must stand in both, and only once
# in the story, so that the page can mark the right words.
orientation_kept_notes <- function(notes, supplied, story, card) {
  if (is.data.frame(notes)) {
    notes <- lapply(
      seq_len(nrow(notes)),
      \(index) as.list(notes[index, , drop = FALSE])
    )
  }
  if (!is.list(notes) || !length(notes)) {
    return(list())
  }
  seen <- evidence_fold(supplied)
  folded <- evidence_fold(story)
  taken <- list(evidence_location(card$evidence, story, folded))
  kept <- list()
  for (item in notes) {
    if (length(kept) == orientation_note_limit()) {
      break
    }
    note <- orientation_note_text(item$note)
    passage <- orientation_note_text(item$passage)
    if (
      !nzchar(note) ||
        !nzchar(passage) ||
        !isTRUE(item$kind %in% names(orientation_note_kinds()))
    ) {
      next
    }
    place <- evidence_location(passage, story, folded, unique_only = TRUE)
    if (is.null(place)) {
      next
    }
    overlaps <- vapply(
      taken,
      \(other) place$start <= other$end && other$start <= place$end,
      logical(1)
    )
    if (
      any(overlaps) ||
        nchar(place$quote) > evidence_quote_max_characters() ||
        is.null(evidence_location(place$quote, supplied, seen)) ||
        !is.null(orientation_note_problem(
          note,
          place$quote,
          card$interpretation
        ))
    ) {
      next
    }
    taken <- c(taken, list(place))
    kept <- c(
      kept,
      list(list(
        kind = item$kind,
        passage = place$quote,
        note = note,
        start = place$start
      ))
    )
  }
  kept <- kept[order(vapply(kept, `[[`, integer(1), "start"))]
  lapply(kept, \(note) note[c("kind", "passage", "note")])
}

validate_orientation_notes <- function(notes, story) {
  if (!is.list(notes) || length(notes) > orientation_note_limit()) {
    orientation_abort("An Orientation card must have zero to three notes.")
  }
  for (note in notes) {
    if (!isTRUE(note$kind %in% names(orientation_note_kinds()))) {
      orientation_abort("An Orientation note has an unknown kind.")
    }
    orientation_string(note$note, "note.note")
    passage <- orientation_string(note$passage, "note.passage")
    if (is.null(evidence_passage(passage, story))) {
      orientation_abort("An Orientation note must quote its Document.")
    }
  }
  invisible(notes)
}

# What a first draft should fix. A second one is accepted as it stands, because
# wording is no reason to lose an Orientation the Reader paid for.
orientation_draft_problems <- function(question, cards, themes, unread) {
  lines <- c(
    question,
    unlist(lapply(cards, `[`, c("interpretation", "why_now"))),
    unlist(lapply(themes, `[[`, "note"))
  )
  phrases <- unique(orientation_stock_phrases_in(lines))
  ids <- vapply(cards, `[[`, character(1), "document_id")
  words <- lengths(strsplit(trimws(question %||% ""), "\\s+"))
  c(
    # A word or two over isn't worth another request.
    if (words > orientation_question_limit() + 3L) {
      sprintf(
        "Ask the framing question in at most %d words. It has %d.",
        orientation_question_limit(),
        words
      )
    },
    if (length(phrases)) {
      paste0(
        "Say what is specific to the story instead of: ",
        paste0("\"", phrases, "\"", collapse = ", "),
        "."
      )
    },
    if (any(unread %in% ids)) {
      skimmed <- unread[unread %in% ids]
      paste0(
        "Read the whole of each pick with read_stories first: ",
        paste(names(skimmed) %||% skimmed, collapse = ", "),
        "."
      )
    }
  )
}
