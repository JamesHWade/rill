# Highlights: passages a Reader marked in a story, each with an optional note of
# their own. A highlight belongs to the reading copy it was made in, which never
# changes. See ADR 0020.

highlight_note_max_characters <- function() {
  5000L
}

# Notes that were joined can be longer. One stays as long as it was when changed.
highlight_note_longest <- function(was = NULL) {
  max(highlight_note_max_characters(), nchar(was))
}

# Rill keeps what the Reader typed, apart from space around it.
highlight_note <- function(note, longest = highlight_note_max_characters()) {
  if (is.null(note)) {
    return(NULL)
  }
  if (!is.character(note) || length(note) != 1L || is.na(note)) {
    cli::cli_abort(
      "{.arg note} must be text.",
      class = "rill_highlight_invalid"
    )
  }
  note <- trimws(gsub("\r\n?", "\n", enc2utf8(note)))
  if (nchar(note) > longest) {
    cli::cli_abort(
      "That note is longer than {longest} characters.",
      class = "rill_highlight_note_too_long"
    )
  }
  if (nzchar(note)) note
}

# Passages --------------------------------------------------------------------

# The text of a copy as the page shows it, ready to look passages up in. Spacing
# doesn't count, because the page and the copied text break lines differently.
highlight_story <- function(document) {
  text <- evidence_text(document$markdown)
  c(list(text = text), highlight_characters(text))
}

highlight_characters <- function(text) {
  characters <- strsplit(enc2utf8(text), "")[[1L]]
  at <- grep("[^\\s\\p{Z}\\p{Cf}]", characters, perl = TRUE)
  list(visible = paste(characters[at], collapse = ""), at = at)
}

# Where each place that says this starts and ends, counted in the characters
# that show. The browser counts the same way.
highlight_matches <- function(passage, story) {
  wanted <- highlight_characters(passage)$visible
  starts <- integer()
  if (nzchar(wanted)) {
    from <- 1L
    repeat {
      found <- regexpr(
        wanted,
        substring(story$visible, from),
        fixed = TRUE
      )[[1L]]
      if (found < 0L) {
        break
      }
      starts <- c(starts, from + found - 1L)
      from <- from + found
    }
  }
  data.frame(start = starts, end = starts + nchar(wanted) - 1L)
}

# Where a saved highlight is in this copy, or NULL when it isn't there. Another
# copy has to have the passage in as many places as before, or in only one.
highlight_location <- function(highlight, document_id, story) {
  matches <- highlight_matches(highlight$passage, story)
  occurrence <- if (
    identical(highlight$document_id, document_id) ||
      nrow(matches) == highlight$occurrences
  ) {
    highlight$occurrence
  } else if (nrow(matches) == 1L) {
    1L
  }
  if (is.null(occurrence) || occurrence > nrow(matches)) {
    return(NULL)
  }
  list(
    occurrence = occurrence,
    start = matches$start[[occurrence]],
    end = matches$end[[occurrence]]
  )
}

# The passage between two places in a copy, as a highlight records it.
highlight_passage <- function(start, end, story) {
  passage <- substr(story$text, story$at[[start]], story$at[[end]])
  matches <- highlight_matches(passage, story)
  list(
    passage = passage,
    occurrence = match(start, matches$start),
    occurrences = nrow(matches),
    position = start
  )
}

# The highlights of a story as they stand in one copy of it, in reading order.
# Each has the `occurrence` to look for there, and those that aren't in that copy
# are `missing`. Reading the text is only needed for one made in another copy.
highlights_in_copy <- function(highlights, document) {
  elsewhere <- vapply(
    highlights,
    \(highlight) !identical(highlight$document_id, document$document_id),
    logical(1)
  )
  if (any(elsewhere)) {
    story <- highlight_story(document)
  }
  here <- lapply(highlights, function(highlight) {
    if (!identical(highlight$document_id, document$document_id)) {
      location <- highlight_location(highlight, document$document_id, story)
      if (is.null(location)) {
        return(NULL)
      }
      highlight$occurrence <- location$occurrence
      highlight$position <- location$start
    }
    highlight
  })
  missing <- vapply(here, is.null, logical(1))
  here <- here[!missing]
  position <- vapply(here, \(highlight) as.integer(highlight$position), 1L)
  list(
    here = here[order(position)],
    missing = highlights[missing]
  )
}

# Changes ---------------------------------------------------------------------

# Each change returns the `highlight` as it now is, and `undo`: which to take
# away and which to put back, for `highlight_undo()`. It is NULL when nothing the
# Reader had was lost.

abort_highlight_not_found <- function() {
  cli::cli_abort(
    "That passage isn't in this copy of the story.",
    class = "rill_highlight_not_found"
  )
}

# Highlight a passage of a copy. One that overlaps earlier highlights joins them
# and keeps their notes. `was` is what the note said when the Reader began to
# change it, and when they last tried to save it. The note takes the place of
# those words where a highlight has them.
highlight_save <- function(
  store,
  reader_id,
  highlight_id,
  document_id,
  passage,
  occurrence = 1L,
  note = NULL,
  was = NULL,
  now = Sys.time()
) {
  was <- unlist(lapply(was, highlight_note, longest = Inf))
  note <- highlight_note(note, highlight_note_longest(was))
  if (!store_scalar_string(highlight_id) || !store_scalar_string(passage)) {
    abort_highlight_not_found()
  }
  highlight_change(store, reader_id, function(store) {
    # The browser asks again when it didn't hear back. The Reader may have
    # changed the note by then.
    saved <- store_list_highlights(
      store,
      reader_id,
      highlight_id = highlight_id
    )
    if (length(saved)) {
      saved <- saved[[1L]]
      notes <- highlight_notes(saved$note, note, was)
      if (!identical(notes, saved$note)) {
        saved$note <- notes
        saved$updated_at <- now
        store_change_highlights(store, reader_id, save = list(saved))
      }
      return(list(highlight = saved, undo = NULL))
    }
    wanted <- list(
      highlight_id = highlight_id,
      document_id = document_id,
      passage = passage,
      occurrence = occurrence,
      note = note,
      created_at = now,
      updated_at = now
    )
    highlight_put(store, reader_id, wanted, was, now)
  })
}

# Puts a highlight where its copy has the passage. Any others there join it.
highlight_put <- function(
  store,
  reader_id,
  wanted,
  was = NULL,
  now = Sys.time()
) {
  document <- store_get_document_by_id(store, reader_id, wanted$document_id)
  if (is.null(document)) {
    abort_highlight_not_found()
  }
  story <- highlight_story(document)
  matches <- highlight_matches(wanted$passage, story)
  if (!isTRUE(wanted$occurrence %in% seq_len(nrow(matches)))) {
    abort_highlight_not_found()
  }
  start <- matches$start[[wanted$occurrence]]
  end <- matches$end[[wanted$occurrence]]
  existing <- store_list_highlights(
    store,
    reader_id,
    entry_id = document$entry_id
  )
  locations <- lapply(
    existing,
    highlight_location,
    document_id = document$document_id,
    story = story
  )
  overlaps <- vapply(
    locations,
    \(at) !is.null(at) && at$start <= end && at$end >= start,
    logical(1)
  )
  joined <- existing[overlaps]
  starts <- vapply(locations[overlaps], `[[`, 1L, "start")
  ends <- vapply(locations[overlaps], `[[`, 1L, "end")
  joined <- joined[order(starts)]
  notes <- highlight_notes(
    unlist(lapply(joined, `[[`, "note")),
    wanted$note,
    was
  )
  if (
    length(joined) == 1L &&
      starts <= start &&
      ends >= end &&
      identical(notes, joined[[1L]]$note)
  ) {
    return(list(highlight = joined[[1L]], undo = NULL))
  }
  highlight <- c(
    list(
      highlight_id = wanted$highlight_id,
      document_id = document$document_id,
      entry_id = document$entry_id
    ),
    highlight_passage(min(start, starts), max(end, ends), story)
  )
  highlight$note <- notes
  highlight$created_at <- if (length(joined)) now else wanted$created_at
  highlight$updated_at <- if (length(joined)) now else wanted$updated_at
  store_change_highlights(
    store,
    reader_id,
    remove = vapply(joined, `[[`, "", "highlight_id"),
    save = list(highlight)
  )
  list(
    highlight = highlight,
    undo = if (length(joined)) {
      list(remove = wanted$highlight_id, restore = joined, left = highlight)
    }
  )
}

# One note from those on joined highlights and the new one, which goes last. If a
# note has the words in `was` as a part of its own, the new one replaces them. If
# one has the new words already, there's nothing to add.
highlight_notes <- function(notes, note, was = NULL) {
  apart <- \(text) paste0("\n\n", text, "\n\n")
  for (words in c(was, note)) {
    at <- which(grepl(apart(words), apart(notes), fixed = TRUE))
    if (length(at)) {
      notes[[at[[1L]]]] <- sub(
        apart(words),
        if (is.null(note)) "\n\n" else apart(note),
        apart(notes[[at[[1L]]]]),
        fixed = TRUE
      )
      note <- NULL
      break
    }
  }
  notes <- trimws(c(notes, note))
  highlight_note(paste(notes[nzchar(notes)], collapse = "\n\n"), longest = Inf)
}

# Write, change, or delete the note on a highlight. NULL or blank deletes it. With
# `was`, as in `highlight_save()`, only those words are changed or deleted, so
# what another device has written since stays.
highlight_set_note <- function(
  store,
  reader_id,
  highlight_id,
  note,
  now = Sys.time(),
  was = NULL
) {
  highlight_change(store, reader_id, function(store) {
    before <- highlight_get(store, reader_id, highlight_id)
    highlight <- before
    note <- highlight_note(note, highlight_note_longest(c(before$note, was)))
    deletes <- is.null(note)
    if (!is.null(was)) {
      was <- unlist(lapply(was, highlight_note, longest = Inf))
      note <- highlight_notes(before$note, note, was)
    }
    highlight$note <- note
    if (identical(highlight$note, before$note)) {
      return(list(highlight = before, undo = NULL))
    }
    highlight$updated_at <- now
    store_change_highlights(store, reader_id, save = list(highlight))
    list(
      highlight = highlight,
      undo = if (deletes) {
        list(restore = list(before), left = highlight)
      }
    )
  })
}

highlight_remove <- function(store, reader_id, highlight_id) {
  highlight_change(store, reader_id, function(store) {
    before <- highlight_get(store, reader_id, highlight_id)
    store_change_highlights(store, reader_id, remove = highlight_id)
    list(highlight = NULL, undo = list(restore = list(before)))
  })
}

# `left` is what the change left behind. If that isn't what's there now, someone
# has changed it since, and taking the change back would lose what they wrote.
highlight_undo <- function(store, reader_id, undo) {
  highlight_change(store, reader_id, function(store) {
    ids <- vapply(undo$restore, `[[`, "", "highlight_id")
    found <- lapply(unique(c(undo$left$highlight_id, ids)), function(id) {
      store_list_highlights(store, reader_id, highlight_id = id)
    })
    found <- unlist(found, recursive = FALSE)
    said <- function(highlights) {
      lapply(highlights, \(one) {
        list(one$highlight_id, one$passage, one$note)
      })
    }
    # The answer to an earlier try may not have reached the Reader.
    if (identical(said(found), said(undo$restore))) {
      return(list())
    }
    left <- if (!is.null(undo$left)) list(undo$left)
    if (!identical(said(found), said(left))) {
      cli::cli_abort(
        "That highlight has changed since.",
        class = "rill_highlight_changed"
      )
    }
    store_change_highlights(
      store,
      reader_id,
      remove = undo$remove %||% character(),
      save = undo$restore
    )
    # Nothing kept others off a removed highlight's words, so any there now join
    # it. It has to be back first: it may be all that keeps its copy readable.
    if (is.null(undo$left)) {
      highlight_put(store, reader_id, undo$restore[[1L]])
    }
    list()
  })
}

highlight_get <- function(store, reader_id, highlight_id) {
  if (!store_scalar_string(highlight_id)) {
    abort_highlight_not_found()
  }
  found <- store_list_highlights(store, reader_id, highlight_id = highlight_id)
  if (!length(found)) {
    abort_highlight_not_found()
  }
  found[[1L]]
}

# Storage ---------------------------------------------------------------------

# In the order the passages come in their stories.
store_list_highlights <- function(
  store,
  reader_id,
  entry_id = NULL,
  highlight_id = NULL,
  since = NULL
) {
  if (identical(store$mode, "postgres")) {
    params <- list(reader_id)
    where <- "h.reader_id = $1"
    add <- function(sql, value) {
      if (!is.null(value)) {
        params[[length(params) + 1L]] <<- value
        where <<- paste0(where, " AND ", sql, " $", length(params))
      }
    }
    add("d.entry_id =", entry_id)
    add("h.highlight_id =", highlight_id)
    add("h.updated_at >=", since)
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT h.highlight_id, h.document_id, d.entry_id, h.passage,",
        "h.occurrence, h.occurrences, h.position, h.note, h.created_at,",
        "h.updated_at FROM highlights h",
        "JOIN documents d ON d.document_id = h.document_id WHERE",
        where,
        "ORDER BY h.position, h.created_at, h.highlight_id"
      ),
      params = params
    )
    return(lapply(seq_len(nrow(rows)), function(index) {
      highlight <- lapply(rows[index, , drop = FALSE], `[[`, 1L)
      if (is.na(highlight$note)) {
        highlight$note <- NULL
      }
      highlight
    }))
  }
  highlights <- unname(store$memory$highlights[[reader_id]] %||% list())
  highlights <- lapply(highlights, function(highlight) {
    # Merging two feeds can move a copy to another story.
    document <- store$memory$documents[[highlight$document_id]]
    highlight$entry_id <- document$entry_id
    highlight
  })
  highlights <- Filter(
    function(highlight) {
      (is.null(entry_id) || identical(highlight$entry_id, entry_id)) &&
        (is.null(highlight_id) ||
          identical(highlight$highlight_id, highlight_id)) &&
        (is.null(since) ||
          as.numeric(highlight$updated_at) >= as.numeric(since))
    },
    highlights
  )
  highlights[order(
    vapply(highlights, \(one) as.integer(one$position), 1L),
    vapply(highlights, \(one) as.numeric(one$created_at), 1)
  )]
}

# Does all of a change or none of it, once any other change to this Reader's
# highlights is done. Without that, two devices could each join the highlights
# that the other is changing, and lose a note.
highlight_change <- function(store, reader_id, code) {
  store_transaction(store, function(store) {
    lock_highlights(store, reader_id)
    code(store)
  })
}

# Until the transaction ends, no other device can change this Reader's highlights.
lock_highlights <- function(store, reader_id) {
  if (identical(store$mode, "postgres")) {
    DBI::dbGetQuery(
      store$pool,
      "SELECT pg_advisory_xact_lock(hashtextextended($1::text, 20261228))",
      params = list(reader_id)
    )
  }
  invisible(NULL)
}

# Take some highlights away and save others, inside a `highlight_change()`.
store_change_highlights <- function(
  store,
  reader_id,
  remove = character(),
  save = list()
) {
  if (identical(store$mode, "postgres")) {
    for (highlight_id in remove) {
      DBI::dbExecute(
        store$pool,
        "DELETE FROM highlights WHERE reader_id = $1 AND highlight_id = $2",
        params = list(reader_id, highlight_id)
      )
    }
    for (highlight in save) {
      DBI::dbExecute(
        store$pool,
        paste(
          "INSERT INTO highlights (reader_id, highlight_id, document_id,",
          "passage, occurrence, occurrences, position, note, created_at,",
          "updated_at) VALUES ($1, $2, $3, $4, $5, $6, $7, $8, $9, $10)",
          "ON CONFLICT (reader_id, highlight_id) DO UPDATE SET",
          "document_id = EXCLUDED.document_id, passage = EXCLUDED.passage,",
          "occurrence = EXCLUDED.occurrence,",
          "occurrences = EXCLUDED.occurrences,",
          "position = EXCLUDED.position, note = EXCLUDED.note,",
          "updated_at = EXCLUDED.updated_at"
        ),
        params = list(
          reader_id,
          highlight$highlight_id,
          highlight$document_id,
          highlight$passage,
          highlight$occurrence,
          highlight$occurrences,
          highlight$position,
          highlight$note %||% NA_character_,
          highlight$created_at,
          highlight$updated_at
        )
      )
    }
    return(invisible(NULL))
  }
  highlights <- store$memory$highlights[[reader_id]] %||% list()
  highlights[remove] <- NULL
  for (highlight in save) {
    highlights[[highlight$highlight_id]] <- highlight
  }
  store$memory$highlights[[reader_id]] <- highlights
  invisible(NULL)
}
