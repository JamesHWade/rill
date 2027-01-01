# The chat draws its own history button. The stylesheet moves it into the gap
# between the first button and the menu.
ask_rill_header_ui <- function() {
  shiny::tags$header(
    class = "reader-agent-header",
    shiny::tags$div(
      class = "reader-agent-heading",
      shiny::tags$div(
        class = "reader-agent-name",
        shiny::tags$h2(id = "reader-agent-title", "Ask Rill"),
        shiny::uiOutput(
          "reader_agent_context",
          container = shiny::tags$div,
          class = "reader-agent-context-slot"
        )
      ),
      icon_button(
        "New conversation",
        "pencil-square",
        class = "reader-agent-new",
        onclick = "rillNewConversation(this)"
      ),
      shiny::tags$span(class = "reader-agent-history", `aria-hidden` = "true"),
      ask_rill_menu_ui(),
      pane_focus_button("ask", "Focus Ask Rill"),
      icon_button(
        "Close Ask Rill",
        "x-lg",
        class = "reader-agent-close",
        onclick = "rillCloseAskRill()"
      )
    )
  )
}

ask_rill_menu_ui <- function() {
  item <- function(id, label, icon, ...) {
    shiny::tags$button(
      id = id,
      type = "button",
      class = "dropdown-item action-button",
      ...,
      bsicons::bs_icon(icon),
      label
    )
  }
  rill_menu(
    icon_button("More", "three-dots", id = "ask_rill_menu"),
    class = "ask-rill-menu",
    close = "true",
    item(
      "choose_feedback_response",
      "Rate an earlier answer",
      "hand-thumbs-up"
    ),
    item("review_feedback", "Your ratings", "card-checklist"),
    shiny::tags$hr(class = "dropdown-divider"),
    item(
      "delete_questions",
      "Delete questions about this copy\u2026",
      "trash",
      disabled = NA
    )
  )
}

ask_rill_greeting <- function() {
  questions <- c(
    "What are the main points?",
    "What does it leave unanswered?",
    "What else have I read about this?",
    "How does it connect to my highlights?"
  )
  shinychat::chat_greeting(shiny::tags$div(
    class = "ask-rill-hello",
    shiny::tags$img(
      src = "rill-assets/rill-otter-reading.png",
      alt = "",
      width = "88",
      height = "88"
    ),
    shiny::tags$h3("What are you curious about?"),
    shiny::tags$p("Select any words in the story to ask about just those."),
    shiny::tags$ul(
      class = "ask-rill-starters",
      lapply(questions, function(question) {
        shiny::tags$li(shiny::tags$button(
          type = "button",
          class = "suggestion submit",
          question
        ))
      })
    )
  ))
}

# Where a question goes, and what goes with it, one click away.
ask_rill_destination_ui <- function(config) {
  shiny::tags$details(
    class = "ask-rill-destination",
    shiny::tags$summary(paste0(
      "Goes to ",
      rill_agent_data_destination(
        config$agent_model,
        config$agent_base_url %||% ""
      )
    )),
    shiny::tags$p(paste0(
      "Rill sends your question, the story\u2019s text, your highlights and ",
      "notes on it, ",
      if (isTRUE(config$reader_memory_enabled)) {
        "your accepted Reader Memory, "
      },
      "and what it looks up in your Library.",
      if (!identical(config$agent_web, FALSE)) " It can look on the web, too."
    ))
  )
}

reader_agent_document_note_ui <- function(document) {
  share <- rill_agent_document_text(document$markdown)$share
  if (share == 1) {
    return(NULL)
  }
  shiny::tags$p(
    class = "reader-agent-note",
    paste0(
      "This story is too long to send whole. Rill starts with its first ",
      rill_agent_document_percent(share),
      "%, and reads on when your question needs it."
    )
  )
}

# `elsewhere` names the story of an answer in another Conversation, on its way or
# `ready` to read.
reader_agent_status_ui <- function(elsewhere = NULL) {
  if (is.null(elsewhere)) {
    return(NULL)
  }
  status <- function(icon, ...) {
    shiny::tags$p(
      class = "reader-agent-run-status",
      role = "status",
      bsicons::bs_icon(icon),
      ...
    )
  }
  if (isTRUE(elsewhere$ready)) {
    return(status("check2-circle", ask_rill_ready_ui(elsewhere$title)))
  }
  shiny::tagList(
    status(
      "stars",
      paste0(
        "Still answering your question about \u201c",
        elsewhere$title,
        "\u201d"
      )
    ),
    shiny::tags$div(
      class = "reader-agent-run-actions",
      if (isTRUE(elsewhere$same_copy)) {
        shiny::actionButton(
          "return_to_answer",
          "Return to answer",
          class = "btn-sm"
        )
      },
      shiny::actionButton("stop_other_answer", "Stop", class = "btn-sm")
    )
  )
}

ask_rill_ready_ui <- function(title) {
  shiny::tags$span(
    class = "answer-ready",
    paste0("Rill answered your question about \u201c", title, "\u201d. "),
    shiny::tags$button(
      type = "button",
      class = "btn btn-link btn-sm",
      onclick = "rillReopenLastAnswer()",
      "Read it"
    )
  )
}

# Rill's parts of a Conversation ------------------------------------------------

# The chat treats an answer as untrusted and drops any button in it. Each of
# these is an empty element that ask-rill.js fills in. `answer_markdown()` keeps
# a model from writing one.
rill_element <- function(name, ...) {
  values <- Filter(store_scalar_string, list(...))
  encoded <- vapply(
    values,
    # A blank line would end the element's paragraph.
    \(value) gsub("\n", "&#10;", evidence_encode(value), fixed = TRUE),
    character(1)
  )
  paste0(
    "<rill-",
    name,
    paste0(" data-", names(encoded), "=\"", encoded, "\"", collapse = ""),
    "></rill-",
    name,
    ">"
  )
}

# What Rill has done for an answer so far, above the draft.
answer_progress <- function(live, writing = FALSE) {
  steps <- live$steps
  now <- if (identical(live$run$status, "cancelling")) {
    "Stopping\u2026"
  } else if (nzchar(live$activity)) {
    steps <- utils::head(steps, -1L)
    live$activity
  } else if (writing) {
    "Writing a draft. Passages unchecked."
  } else {
    "Reading the story\u2026"
  }
  rill_element(
    "progress",
    `run-id` = live$run$run_id,
    done = paste(
      utils::tail(unique(research_activity_done(steps)), 5L),
      collapse = "\n"
    ),
    now = now
  )
}

# Why a question has no whole answer. Stopping was the Reader's own choice, so
# it isn't an alert.
answer_outcome <- function(run, alone = FALSE) {
  stopped <- identical(run$status, "cancelled")
  rill_element(
    "outcome",
    `run-id` = run$run_id,
    message = if (stopped) {
      "You stopped this answer."
    } else {
      agent_run_explanation(run)
    },
    retry = if (stopped) {
      "Ask again"
    } else if (!identical(run$status, "completed")) {
      "Retry"
    },
    alone = if (alone) "true"
  )
}

# A saved answer with what the Reader can do with it.
answer_with_actions <- function(run, document = NULL) {
  message <- answer_message(run, document)
  if (!store_scalar_string(run$response_text)) {
    return(message)
  }
  paste(
    c(
      message,
      if (answer_is_partial(run)) answer_outcome(run),
      rill_element(
        "answer",
        `run-id` = run$run_id,
        text = answer_copy_text(verified_answer(run, document))
      )
    ),
    collapse = "\n\n"
  )
}

answer_copy_text <- function(run) {
  answer_labeled_text(run, answer_reuse_text(run))
}

# What ask-rill.js puts into those elements.
ask_rill_templates_ui <- function(config) {
  action <- function(name, label, icon, class = "answer-action") {
    shiny::tags$button(
      type = "button",
      class = class,
      `data-answer-action` = name,
      bsicons::bs_icon(icon),
      shiny::tags$span(label)
    )
  }
  shiny::tagList(
    shiny::tags$template(
      id = "answer-actions",
      shiny::tags$div(
        class = "answer-actions",
        role = "group",
        `aria-label` = "This answer",
        if (notes_enabled(config)) {
          action("save_as_note", "Save as note", "journal-plus")
        },
        action("copy", "Copy", "copy"),
        shiny::tags$button(
          type = "button",
          class = "answer-action",
          popovertarget = "answer-sources",
          hidden = NA,
          bsicons::bs_icon("collection"),
          shiny::tags$span("Sources")
        ),
        icon_button(
          "More for this answer",
          "three-dots",
          popovertarget = "answer-menu"
        )
      )
    ),
    # The chat clips whatever reaches outside a message, so these are here.
    shiny::tags$div(
      id = "answer-menu",
      class = "ask-rill-menu",
      popover = "auto",
      action("ask_again", "Ask again", "arrow-repeat", "dropdown-item"),
      action(
        "rate_response",
        "Rate this answer",
        "hand-thumbs-up",
        "dropdown-item"
      )
    ),
    shiny::tags$div(
      id = "answer-sources",
      class = "ask-rill-menu",
      popover = "auto",
      `aria-label` = "Sources of this answer",
      role = "group"
    ),
    shiny::tags$template(
      id = "answer-source",
      shiny::tags$button(
        type = "button",
        class = "answer-source",
        shiny::tags$span(class = "answer-source-title"),
        shiny::tags$span(class = "answer-source-place"),
        shiny::tags$span(class = "answer-source-numbers")
      )
    ),
    shiny::tags$template(
      id = "answer-step",
      shiny::tags$li(bsicons::bs_icon("check2"), shiny::tags$span())
    ),
    shiny::tags$template(
      id = "answer-stream",
      htmltools::HTML(
        "<svg class=\"answer-stream\" viewBox=\"0 0 30 12\" aria-hidden=\"true\"><path d=\"M1 6c3.5-5 7 5 10.5 0s7 5 10.5 0 5-3 7-1\"/></svg>"
      )
    )
  )
}

# The words a question is about, above the message box until it's sent.
ask_rill_quote_ui <- function() {
  ask <- function(label, question) {
    shiny::tags$button(
      type = "button",
      class = "ask-rill-quick",
      `data-question` = question,
      label
    )
  }
  shiny::tags$div(
    id = "ask-rill-quote",
    class = "ask-rill-quote",
    role = "group",
    `aria-label` = "Asking about a passage",
    hidden = NA,
    shiny::tags$div(
      class = "ask-rill-quoted",
      shiny::tags$q(),
      icon_button("Ask without this passage", "x-lg")
    ),
    shiny::tags$div(
      class = "ask-rill-quicks",
      ask("Explain it", "What does this passage mean?"),
      ask(
        "Check it",
        "Is this right? Compare it with the rest of the story and with other sources."
      ),
      ask("Find more", "What else have I read about this?")
    )
  )
}

# One passage behind an answer. evidence.js fills it in and opens it beside the
# number, or as a sheet on a phone.
passage_card_ui <- function() {
  action <- function(name, label, icon) {
    shiny::tags$button(
      type = "button",
      class = "passage-action",
      `data-card` = name,
      hidden = NA,
      icon,
      shiny::tags$span(label)
    )
  }
  note <- function(name, ...) {
    shiny::tags$p(class = "passage-limits", `data-card` = name, ...)
  }
  shiny::tags$div(
    id = "passage-card",
    class = "passage-card",
    popover = "manual",
    role = "dialog",
    `aria-labelledby` = "passage-card-label",
    shiny::tags$header(
      shiny::tags$span(
        class = "passage-number",
        `data-card` = "number",
        `aria-hidden` = "true"
      ),
      shiny::tags$p(
        id = "passage-card-label",
        `data-card` = "label",
        tabindex = "-1"
      ),
      icon_button("Previous passage", "chevron-left", `data-card` = "previous"),
      icon_button("Next passage", "chevron-right", `data-card` = "next"),
      icon_button("Close", "x-lg", `data-card` = "close")
    ),
    shiny::tags$blockquote(
      shiny::tags$span(`data-card` = "before"),
      shiny::tags$mark(`data-card` = "quote"),
      shiny::tags$span(`data-card` = "after"),
      .noWS = "inside"
    ),
    shiny::tags$p(class = "passage-title", `data-card` = "title"),
    note("limits"),
    note(
      "lost",
      hidden = NA,
      "Rill can\u2019t point to these words in the story on screen."
    ),
    shiny::tags$footer(
      action("show", "Show in story", bsicons::bs_icon("arrow-right")),
      action("story", "Open story", bsicons::bs_icon("arrow-right")),
      action("stay", "Read from here", bsicons::bs_icon("book")),
      shiny::tags$a(
        class = "passage-action",
        `data-card` = "page",
        target = "_blank",
        rel = "noopener noreferrer",
        hidden = NA,
        bsicons::bs_icon("box-arrow-up-right"),
        shiny::tags$span("Open page")
      ),
      action(
        "highlight",
        "Highlight",
        shiny::tags$span(class = "highlight-swatch", `aria-hidden` = "true")
      )
    )
  )
}
