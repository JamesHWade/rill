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

# `run` is the newest question about the open Document. `elsewhere` names the
# story of an answer still on its way in another Conversation. `activity` is what
# Rill is looking up, if anything.
reader_agent_status_ui <- function(run, elsewhere = NULL, activity = "") {
  status <- function(icon, ...) {
    shiny::tags$p(
      class = "reader-agent-run-status",
      role = "status",
      `aria-live` = "polite",
      bsicons::bs_icon(icon),
      ...
    )
  }
  if (isTRUE(elsewhere$ready)) {
    return(shiny::tagList(
      status("check2-circle", ask_rill_ready_ui(elsewhere$title)),
      reader_agent_status_ui(run, activity = activity)
    ))
  }
  if (!is.null(elsewhere)) {
    return(shiny::tagList(
      status(
        "stars",
        paste0(
          "Still answering your question about \u201c",
          elsewhere$title,
          "\u201d"
        )
      ),
      if (isTRUE(elsewhere$same_copy)) {
        shiny::actionButton(
          "return_to_answer",
          "Return to answer",
          class = "btn-sm"
        )
      },
      shiny::actionButton("stop_other_answer", "Stop", class = "btn-sm")
    ))
  }
  if (is.null(run)) {
    return(NULL)
  }
  switch(
    run$status,
    pending = ,
    running = return(status(
      "stars",
      if (store_scalar_string(activity)) {
        activity
      } else {
        "Answering\u2026 Passages unchecked."
      }
    )),
    cancelling = return(status(
      "stop-circle",
      "Stopping\u2026 Passages unchecked."
    )),
    completed = {
      if (!answer_is_partial(run)) {
        return(NULL)
      }
      return(status("scissors", agent_run_explanation(run)))
    }
  )
  # Stopping was the Reader's own choice, so it isn't an alert.
  stopped <- identical(run$status, "cancelled")
  shiny::tags$div(
    class = "reader-agent-retry",
    role = if (stopped) "status" else "alert",
    shiny::tags$p(
      if (stopped) "You stopped this answer." else agent_run_explanation(run)
    ),
    shiny::actionButton(
      "retry_agent_run",
      if (stopped) "Ask again" else "Retry",
      class = "btn-sm"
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

copy_answer_ui <- function(run) {
  shiny::tags$button(
    type = "button",
    class = "btn",
    onclick = "rillCopyAnswer(this)",
    `data-answer` = answer_labeled_text(
      run,
      answer_reuse_text(run)
    ),
    bsicons::bs_icon("copy"),
    shiny::tags$span(`aria-live` = "polite", "Copy answer")
  )
}
