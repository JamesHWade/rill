# Reading a pick: the way back to the others, and Rill's notes on the story.

# The picks the open story came with, in page order, or NULL when it didn't
# come from Orientation. `index` is NA when the picks changed while it was open.
orientation_path <- function(orientation, provenance) {
  if (is.null(provenance)) {
    return(NULL)
  }
  picks <- Filter(
    \(pick) isTRUE(pick$current) && !identical(pick$state, "dismissed"),
    orientation$picks %||% list()
  )
  list(
    orientation = orientation,
    picks = picks,
    index = match(
      orientation_open_card(orientation, provenance) %||% NA_character_,
      vapply(picks, `[[`, character(1), "card_id")
    )
  )
}

# The pick that's open, or NULL when these picks came after it.
orientation_open_card <- function(orientation, provenance) {
  if (
    identical(orientation$orientation_id, provenance$orientation_id) &&
      identical(orientation$revision_id, provenance$revision_id)
  ) {
    provenance$card_id
  }
}

orientation_with_open_pick <- function(orientation, provenance, read_at) {
  open <- orientation_open_card(orientation, provenance)
  for (index in seq_along(orientation$picks)) {
    if (identical(orientation$picks[[index]]$card_id, open)) {
      read <- store_scalar_string(as.character(read_at %||% ""))
      orientation$picks[[index]]$state <- if (read) "read" else "open"
    }
  }
  orientation
}

# A short stretch of the stream, with a stone for each pick. The otter floats
# from this story's stone to the next one as the Reader scrolls.
orientation_path_ui <- function(path) {
  count <- length(path$picks)
  if (!count) {
    return(NULL)
  }
  water <- "M4 20Q17 8 30 18T72 18T115 18T158 18T200 18T226 18"
  shiny::tags$div(
    class = "reader-path",
    role = "group",
    `aria-label` = "Rill's picks",
    shiny::tags$svg(
      viewBox = "0 0 230 36",
      `aria-hidden` = "true",
      shiny::tags$path(class = "path-water", d = water),
      shiny::tags$path(class = "path-filled", d = water)
    ),
    lapply(seq_len(count), function(index) {
      pick <- path$picks[[index]]
      title <- pick$document$title %||% pick$entry$title
      read <- identical(pick$state, "read")
      shiny::tags$button(
        type = "button",
        class = paste("path-stone", if (read) "is-read"),
        style = sprintf("left:%.1f%%", 100 * (index - 0.5) / count),
        title = title,
        `data-title` = title,
        `aria-label` = paste0(title, if (read) ", read"),
        `aria-current` = if (identical(index, path$index)) "true",
        onclick = orientation_select_action(pick, index, path$orientation)
      )
    }),
    shiny::tags$img(
      class = "path-otter",
      src = "rill-assets/rill-otter-reading.png",
      alt = "",
      hidden = NA
    )
  )
}

# Which model wrote about the picks, as recorded with the run.
orientation_author <- function(store, reader_id, run_id) {
  run <- store_get_agent_run(store, reader_id, run_id)
  model <- run$pinned_inputs$model
  # The demo's sample says "none".
  if (store_scalar_string(model) && !identical(model, "none")) model
}

# What Rill says about a story, waiting for notes.js to put each note beside
# the passage it marks. The reason for the pick comes first in the list, but
# the page shows them all in reading order.
story_notes_ui <- function(
  provenance,
  author = NULL,
  dropped = character(),
  effect = NULL
) {
  if (is.null(provenance)) {
    return(NULL)
  }
  written_by <- paste0(
    "Written by ",
    author %||% "Rill",
    ". An interpretation, not part of the story."
  )
  shiny::tags$div(
    id = "story-notes",
    hidden = NA,
    `data-document-id` = provenance$document_id,
    `data-card-id` = provenance$card_id,
    story_note_ui(
      "why",
      "Why Rill picked this",
      provenance$evidence,
      written_by,
      shiny::tags$p(provenance$interpretation),
      shiny::tags$p(class = "story-note-now", provenance$why_now)
    ),
    lapply(provenance$notes %||% list(), function(note) {
      story_note_ui(
        note$kind,
        orientation_note_kinds()[[note$kind]],
        note$passage,
        written_by,
        shiny::tags$p(class = "story-note-text", note$note),
        story_note_rating_ui(effect),
        dropped = note$passage %in% dropped
      )
    })
  )
}

# One control: a note is worth its place or it isn't. Marking it folds it away.
story_note_rating_ui <- function(effect) {
  shiny::tagList(
    shiny::tags$button(
      type = "button",
      class = "story-note-drop",
      onclick = "rillRateNote(this)",
      "Not useful"
    ),
    shiny::tags$p(
      class = "story-note-dropped",
      role = "status",
      "Marked not useful. ",
      effect,
      shiny::tags$button(
        type = "button",
        class = "story-note-undo",
        onclick = "rillRateNote(this)",
        "Undo"
      )
    )
  )
}

story_note_ui <- function(
  kind,
  label,
  passage,
  written_by,
  ...,
  dropped = FALSE
) {
  shiny::tags$aside(
    class = paste0(
      "story-note is-",
      kind,
      if (dropped) " is-dropped"
    ),
    role = "note",
    tabindex = "-1",
    `aria-label` = paste0("Rill's note: ", label),
    `data-passage` = passage,
    shiny::tags$span(
      class = "story-note-label",
      title = written_by,
      rill_otter_icon(20),
      label
    ),
    shiny::tags$p(
      class = "visually-hidden",
      paste0("On the passage \u201c", passage, "\u201d ", written_by)
    ),
    ...
  )
}

# notes.js shows it on a story that has a note or a highlight.
story_notes_toggle_ui <- function() {
  shiny::tags$button(
    type = "button",
    class = "reader-action story-notes-toggle",
    title = "Show or hide notes and highlights. N goes to the next note.",
    `aria-pressed` = "true",
    hidden = NA,
    onclick = "rillToggleNotes()",
    bsicons::bs_icon("highlighter"),
    shiny::tags$span(class = "tool-label", "Notes")
  )
}
