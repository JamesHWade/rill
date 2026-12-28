# The Reader's own highlights and notes in a story. highlights.js shows them, and
# fills in these pieces with what the Reader wrote, always as text.

# The highlights in the open copy, waiting for highlights.js. `reader` keeps an
# unsaved note from showing to someone else who signs in to the same tab.
story_highlights_ui <- function(document_id, highlights, reader) {
  shiny::tags$div(
    id = "story-highlights",
    hidden = NA,
    `data-document-id` = document_id,
    `data-reader` = digest::digest(reader, algo = "xxhash64"),
    lapply(highlights, function(highlight) {
      shiny::tags$span(
        `data-highlight-id` = highlight$highlight_id,
        `data-passage` = highlight$passage,
        `data-occurrence` = highlight$occurrence,
        `data-note` = highlight$note
      )
    })
  )
}

# What the Reader can do with a highlight they choose.
highlight_actions_ui <- function() {
  action <- function(action, label, icon, short = NULL) {
    passage_action_ui(
      label,
      bsicons::bs_icon(icon),
      sprintf("rillChooseHighlight('%s')", action),
      short = short,
      `data-highlight` = action
    )
  }
  shiny::tags$div(
    id = "highlight-actions",
    class = "passage-actions",
    role = "toolbar",
    `aria-label` = "Your highlight",
    hidden = NA,
    action("note", "Add a note", "pencil", short = "Note"),
    action("copy", "Copy", "copy"),
    action("link", "Link to passage", "link-45deg", short = "Link"),
    action("remove", "Remove", "trash")
  )
}

reader_note_template_ui <- function() {
  label <- shiny::tags$span(
    class = "story-note-label",
    bsicons::bs_icon("pencil"),
    "Your note"
  )
  button <- function(name, label, class = NULL) {
    shiny::tags$button(
      type = "button",
      class = class,
      `data-note` = name,
      label
    )
  }
  shiny::tags$template(
    id = "reader-note-template",
    shiny::tags$button(type = "button", class = "my-highlight"),
    shiny::tags$aside(
      class = "story-note is-mine my-note",
      role = "note",
      tabindex = "-1",
      `aria-label` = "Your note",
      label,
      shiny::tags$p(class = "story-note-text"),
      shiny::tags$div(
        class = "my-note-actions",
        button("edit", "Edit"),
        button("delete", "Delete")
      )
    ),
    shiny::tags$div(
      class = "story-note is-mine my-note-editor",
      role = "group",
      tabindex = "-1",
      `aria-label` = "Your note",
      label,
      shiny::tags$textarea(
        `aria-label` = "Your note",
        placeholder = "What do you want to remember?"
      ),
      shiny::tags$p(class = "my-note-problem", role = "alert"),
      shiny::tags$div(
        class = "my-note-form",
        button("save", "Save", class = "my-note-save"),
        button("cancel", "Cancel")
      )
    ),
    shiny::tags$div(
      class = "unsaved-note",
      shiny::tags$p(class = "highlight-row-passage", shiny::tags$span())
    )
  )
}

# Says which highlights a newer copy of the story no longer has.
changed_highlights_ui <- function(entry_id, missing, total) {
  if (!length(missing)) {
    return(NULL)
  }
  marked <- vapply(missing, \(one) as.numeric(one$updated_at), numeric(1))
  latest <- missing[[which.max(marked)]]
  count <- length(missing)
  shiny::tags$p(
    class = "changed-highlights",
    bsicons::bs_icon("info-circle"),
    shiny::tags$span(
      "This story has changed. ",
      if (total == 1L) {
        "Your highlight isn't in the new text. "
      } else if (count == 1L) {
        "One of your highlights isn't in the new text. "
      } else if (count == total) {
        "Your highlights aren't in the new text. "
      } else {
        sprintf("%d of your highlights aren't in the new text. ", count)
      },
      shiny::tags$button(
        type = "button",
        `data-entry-id` = entry_id,
        `data-highlight-id` = latest$highlight_id,
        onclick = "rillShowHighlightedCopy(this)",
        "Show the copy you highlighted"
      )
    )
  )
}
