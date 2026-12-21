reader_agent_document_note_ui <- function(document) {
  share <- rill_agent_document_text(document$markdown)$share
  if (share == 1) {
    return(NULL)
  }
  shiny::tags$p(
    class = "reader-agent-note",
    paste0(
      "This story is too long to send whole. Rill answers from its first ",
      rill_agent_document_percent(share),
      "%."
    )
  )
}

reader_agent_status_ui <- function(run, pending = NULL) {
  if (!is.null(pending)) {
    return(shiny::tags$p(
      class = "reader-agent-run-status",
      role = "status",
      `aria-live` = "polite",
      bsicons::bs_icon("hourglass-split"),
      "Pausing Orientation to answer your question\u2026"
    ))
  }
  if (is.null(run) || identical(run$status, "completed")) {
    return(NULL)
  }
  if (run$status %in% c("pending", "running")) {
    return(shiny::tags$p(
      class = "reader-agent-run-status",
      role = "status",
      `aria-live` = "polite",
      bsicons::bs_icon("stars"),
      "Reading the story\u2026"
    ))
  }
  if (identical(run$status, "cancelling")) {
    return(shiny::tags$p(
      class = "reader-agent-run-status",
      role = "status",
      `aria-live` = "polite",
      bsicons::bs_icon("stop-circle"),
      "Stopping the response\u2026"
    ))
  }

  shiny::tags$div(
    class = "reader-agent-retry",
    role = "alert",
    shiny::tags$p("The answer stopped before it finished."),
    shiny::actionButton(
      "retry_agent_run",
      "Retry",
      class = "btn-sm"
    )
  )
}
