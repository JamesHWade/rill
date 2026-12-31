ask_rill_greeting <- function() {
  suggestions <- c(
    "What are the main points?",
    "What evidence does it give?",
    "What does it leave unanswered?",
    "What else have I read about this?"
  )
  shinychat::chat_greeting(paste(
    c(
      paste(
        "I start from this story, and can look through the rest of your",
        "Library when your question needs it. I show you the passages I rely",
        "on. Select any part of the story to ask about it, type a question, or",
        "start with one of these:"
      ),
      "",
      paste0(
        "- <span class=\"suggestion submit\">",
        suggestions,
        "</span>"
      )
    ),
    collapse = "\n"
  ))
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
  shiny::tagList(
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
