# The questions Rill asks about an Orientation, on the page and under My saved
# ratings. verdict.js saves each answer as the Reader gives it, and keeps what
# they're typing when the server draws the page again. It fills in what depends
# on their answers, so this only says what there is to show and what is saved.

# What the box asks for, by which answers say something was off.
orientation_words_prompts <- function(picks) {
  if (!picks) {
    return(list(
      open = "Anything Rill should know?",
      good = "Anything Rill should know?",
      stories = "What did Rill miss?"
    ))
  }
  list(
    open = "Tell Rill what you want more or less of",
    good = "Anything Rill should keep doing?",
    stories = "What would you rather have seen?",
    notes = "What was wrong with the notes?",
    both = "What should Rill do differently?"
  )
}

orientation_verdict_json <- function(value) {
  as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null"))
}

# `about` names the Orientation, and is the same wherever it is shown.
# `reader_id` keeps unsaved words from showing to someone else who signs in to
# the same tab.
orientation_verdict_data <- function(reader_id, about, record, effect) {
  list(
    `data-reader` = digest::digest(reader_id, algo = "xxhash64"),
    `data-verdict` = about,
    `data-saved` = orientation_verdict_json(list(
      stories = record$answers$stories,
      notes = record$answers$notes,
      missed = I(as.character(unlist(record$missed))),
      words = record$comment %||% ""
    )),
    `data-before` = effect$before,
    `data-after` = effect$after
  )
}

orientation_words_ui <- function() {
  shiny::tags$div(
    class = "verdict-box",
    shiny::tags$textarea(
      rows = 1,
      maxlength = orientation_words_limit(),
      autocomplete = "off"
    ),
    shiny::tags$button(
      type = "button",
      class = "verdict-save",
      `data-verdict-do` = "save",
      hidden = NA,
      "Save"
    )
  )
}

# The status is apart from its buttons, so a screen reader hears only the words.
orientation_verdict_foot_ui <- function() {
  shiny::tags$p(
    class = "verdict-foot",
    shiny::tags$span(role = "status"),
    shiny::tags$span(class = "verdict-foot-actions")
  )
}

# `cards` are the picks it had. `passed_on` names the documents of those already
# rated "Less like this", which start out crossed off.
orientation_verdict_ui <- function(
  reader_id,
  about,
  cards,
  effect,
  record = NULL,
  passed_on = character()
) {
  questions <- orientation_questions(length(cards))
  prompts <- orientation_words_prompts(length(cards))
  row <- function(name) {
    question <- questions[[name]]
    shiny::tags$div(
      class = "verdict-row",
      role = "group",
      `aria-label` = question$text,
      shiny::tags$span(class = "verdict-question", question$text),
      shiny::tags$div(
        class = "verdict-answers",
        style = paste0("--answers:", length(question$answers)),
        lapply(names(question$answers), function(label) {
          value <- question$answers[[label]]
          shiny::tags$button(
            type = "button",
            `data-question` = name,
            value = value,
            `aria-pressed` = tolower(identical(record$answers[[name]], value)),
            label
          )
        })
      )
    )
  }
  rlang::exec(
    shiny::tags$section,
    class = "verdict",
    `aria-label` = "How Rill did",
    !!!orientation_verdict_data(reader_id, about, record, effect),
    `data-passed-on` = orientation_verdict_json(I(passed_on)),
    `data-prompts` = orientation_verdict_json(prompts),
    row("stories"),
    if ("some" %in% questions$stories$answers) {
      shiny::tags$div(
        class = "verdict-missed",
        role = "group",
        `aria-label` = "Which ones missed?",
        hidden = NA,
        shiny::tags$span("Which ones missed?"),
        lapply(cards, function(card) {
          shiny::tags$button(
            type = "button",
            `data-document-id` = card$document_id,
            `aria-pressed` = "false",
            card$source$title %||% "Untitled"
          )
        })
      )
    },
    if (length(questions) > 1L) row("notes"),
    orientation_words_ui(),
    shiny::tags$p(
      class = "verdict-said",
      hidden = NA,
      shiny::tags$span(),
      shiny::tags$button(
        type = "button",
        `data-verdict-do` = "edit",
        "Edit",
        shiny::tags$span(class = "visually-hidden", " what you told Rill")
      )
    ),
    orientation_verdict_foot_ui()
  )
}

# What this Orientation was told, under its question. It's always here, because
# words the Reader was still writing when new picks arrived go in it too.
orientation_told_ui <- function(reader_id, record, effect) {
  rlang::exec(
    shiny::tags$div,
    class = "verdict-told",
    !!!orientation_verdict_data(
      reader_id,
      record$snapshot$source_id %||% "",
      record,
      effect
    ),
    `data-prompts` = orientation_verdict_json(list(
      open = "Tell Rill what you want more or less of"
    )),
    hidden = NA,
    shiny::tags$p(
      class = "verdict-said",
      shiny::tags$span(class = "verdict-told-label", "You told Rill: "),
      shiny::tags$button(
        type = "button",
        `data-verdict-do` = "edit",
        shiny::tags$span()
      )
    ),
    shiny::tags$p(
      class = "verdict-late",
      hidden = NA,
      "You were writing this about the picks before these."
    ),
    orientation_words_ui(),
    orientation_verdict_foot_ui()
  )
}

# The same questions about an earlier Orientation, beside a copy of it.
orientation_verdict_dialog <- function(record, effect, return_focus = NULL) {
  modal <- shiny::modalDialog(
    title = "What you said about this Orientation",
    size = "l",
    easyClose = TRUE,
    orientation_verdict_ui(
      record$snapshot$reader_id,
      record$snapshot$source_id,
      record$snapshot$output$cards,
      effect,
      record
    ),
    shiny::tags$details(
      shiny::tags$summary("Review the Orientation it is about"),
      shiny::tags$div(
        class = "feedback-output",
        tabindex = "0",
        role = "region",
        `aria-label` = "The Orientation it is about",
        feedback_output_ui(record$snapshot$output)
      )
    ),
    footer = shiny::modalButton("Close")
  )
  htmltools::tagAppendAttributes(modal, `data-rill-return-focus` = return_focus)
}
