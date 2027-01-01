data_policy_link_ui <- function(destination, label) {
  shiny::tags$a(
    href = destination$policy_url,
    target = "_blank",
    rel = "noopener noreferrer",
    `aria-label` = paste0(
      "Read ",
      destination$name,
      "'s data policy (opens in a new tab)"
    ),
    label
  )
}

# The exact address, since two of one provider's can need separate approval.
data_destination_endpoint_ui <- function(destination) {
  if (!is.na(destination$endpoint)) {
    shiny::tags$p(
      class = "data-destination-endpoint",
      "Endpoint ",
      shiny::tags$code(destination$endpoint)
    )
  }
}

# One purpose's section in Settings: where its text goes, and the switch.
data_destination_settings_ui <- function(
  purpose,
  destination,
  status,
  explanation,
  caveat = identical(destination$kind, "external"),
  action = NULL
) {
  shiny::tags$details(
    class = "data-destination-settings",
    `data-purpose` = purpose,
    shiny::tags$summary(
      shiny::tags$span(class = "data-destination-name", destination$name),
      shiny::tags$span(" \u00b7 "),
      shiny::tags$span(
        class = "data-destination-status",
        role = "status",
        `aria-live` = "polite",
        status
      )
    ),
    shiny::tags$div(
      class = "data-destination-body",
      shiny::tags$p(explanation),
      data_destination_endpoint_ui(destination),
      if (caveat) {
        shiny::tags$p(
          class = "data-destination-caveat",
          paste(
            "Your agreement with the provider decides whether it keeps or",
            "trains on that text."
          )
        )
      },
      if (!is.na(destination$policy_url)) {
        data_policy_link_ui(destination, "Read the provider's data policy")
      },
      action
    )
  )
}

# The switch is drawn again after each change, which would lose the focus.
focus_destination_settings <- function(session, purpose) {
  session$onFlushed(
    \() {
      session$sendCustomMessage(
        "rill-focus-data-destination",
        list(purpose = purpose)
      )
    },
    once = TRUE
  )
}

# What the installation still has to set before questions can be sent.
question_destination_problem <- function(state) {
  switch(
    state$missing,
    RILL_AGENT_BASE_URL = paste(
      "Rill can't send questions yet. Set RILL_AGENT_BASE_URL to the model's",
      "endpoint."
    ),
    RILL_AGENT_POLICY_URL = paste0(
      "Rill can't send questions yet. Set RILL_AGENT_POLICY_URL to ",
      state$destination$name,
      "'s data policy."
    )
  )
}

question_destination_settings_ui <- function(state) {
  destination <- state$destination
  switch_button <- function(id, label) {
    shiny::actionButton(id, label, class = "btn-sm btn-outline-secondary")
  }
  data_destination_settings_ui(
    "questions",
    destination,
    status = switch(
      state$status,
      allowed = "Questions on",
      unconfirmed = "Asks before the first question",
      off = "Questions off",
      unconfigured = if (state$missing == "RILL_AGENT_BASE_URL") {
        "Endpoint needed"
      } else {
        "Policy link needed"
      }
    ),
    explanation = if (!is.null(state$missing)) {
      question_destination_problem(state)
    } else if (identical(destination$kind, "installation")) {
      "Runs inside this Rill installation."
    } else {
      paste0(
        "When you ask, sends your question, the story and anything Rill looks ",
        "up in your Library to ",
        destination$label,
        ", outside this installation."
      )
    },
    action = switch(
      state$status,
      allowed = switch_button("questions_disable", "Turn off questions"),
      unconfirmed = ,
      off = switch_button("questions_enable", "Turn on questions")
    )
  )
}

# A note in the Ask Rill panel when a question wouldn't be sent.
question_destination_note_ui <- function(state) {
  note <- switch(
    state$status,
    off = "Questions are off. Ask one to turn them back on.",
    unconfigured = question_destination_problem(state)
  )
  if (!is.null(note)) {
    shiny::tags$p(class = "reader-agent-note", note)
  }
}

# `from_settings` sends the focus back to the switch, not the question box.
question_destination_confirmation_ui <- function(
  state,
  memory = FALSE,
  from_settings = FALSE,
  web = TRUE
) {
  destination <- state$destination
  external <- identical(destination$kind, "external")
  title_id <- "question-confirmation-title"
  modal <- shiny::modalDialog(
    title = shiny::tags$span(
      id = title_id,
      paste0("Send questions to ", destination$name, "?")
    ),
    easyClose = TRUE,
    size = "m",
    shiny::tags$p(
      paste0(
        "When you ask about a story, Rill sends ",
        destination$label,
        " your question, the story's text, your highlights and notes on it, ",
        if (memory) "your accepted Reader Memory, ",
        "and what you and Rill have already said about that story."
      )
    ),
    shiny::tags$p(
      paste(
        "If your question reaches past the story, Rill can also search your",
        "Library. It then sends what it finds: parts of other stories, whether",
        "you've read, starred or saved them, and your highlights and notes."
      )
    ),
    if (web) {
      shiny::tags$p(
        paste(
          if (external) {
            paste(
              "It can search the web and open links from what it reads, too.",
              destination$name,
              "runs the search and may pass its search words, which can come",
              "from anything above, to a search company."
            )
          } else {
            "It can open links from what it reads, too."
          },
          "The sites it opens see a visit from this installation, not your",
          "question."
        )
      )
    },
    shiny::tags$p("Rill sends nothing until you ask."),
    if (external) {
      shiny::tagList(
        shiny::tags$p(
          paste0(
            destination$name,
            " runs outside this Rill installation, so Rill can't control ",
            "whether it keeps or trains on this text. Your agreement with ",
            destination$name,
            " does."
          )
        ),
        shiny::tags$p(data_policy_link_ui(
          destination,
          "Read the provider's data policy (opens in a new tab)"
        ))
      )
    },
    footer = shiny::tagList(
      shiny::modalButton("Not now"),
      shiny::actionButton(
        "questions_confirm",
        paste("Send questions to", destination$name),
        class = "btn-primary"
      )
    )
  )
  htmltools::tagQuery(modal)$addAttrs(
    role = "dialog",
    `aria-labelledby` = title_id,
    `data-rill-destination-confirmation` = if (from_settings) "questions"
  )$allTags()
}
