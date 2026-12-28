reading_question_ui <- function(current, matches, orientation, newsletter) {
  tag <- shiny::tags
  share <- function(feature, name, enabled, destination) {
    if (!enabled) {
      return(NULL)
    }
    tag$label(
      tag$input(
        type = "checkbox",
        name = feature,
        value = destination$id,
        checked = if (identical(current[[feature]], destination$id)) NA
      ),
      paste("Send to", destination$name, "when choosing", name)
    )
  }
  tag$details(
    class = "reading-question",
    open = if (!is.null(current)) NA,
    tag$summary(
      if (is.null(current)) "Follow a question" else "Your reading question"
    ),
    if (!is.null(current)) {
      tag$div(
        tag$h2(current$question),
        if (length(matches)) {
          tag$p("Related words in your Library")
        } else {
          tag$p("No matches yet. Come back after new stories arrive.")
        },
        lapply(matches, function(hit) {
          tag$button(
            type = "button",
            class = "question-hit",
            "data-story" = hit$id,
            if (hit$new) tag$small("New since you asked"),
            tag$strong(hit$title),
            if (length(hit$excerpt)) tag$span(search_marks_ui(hit$excerpt))
          )
        })
      )
    },
    tag$details(
      class = "question-editor",
      open = if (is.null(current)) NA,
      tag$summary(
        if (is.null(current)) "Choose a question" else "Edit or stop following"
      ),
      tag$form(
        "data-version" = current$question_id %||% "",
        tag$label(
          "One question to keep in mind",
          tag$textarea(
            name = "question",
            maxlength = 400L,
            rows = 3L,
            placeholder = "What evidence would change my mind?",
            current$question %||% ""
          )
        ),
        tag$p(
          "Rill searches your Library. Replacing a question removes the old one."
        ),
        if (isTRUE(orientation$enabled) || identical(newsletter$status, "on")) {
          tag$p(
            "Only the options you check send this question to a model. Editing the question resets sharing."
          )
        },
        share(
          "orientation",
          "Orientation picks",
          isTRUE(orientation$enabled),
          orientation$destination
        ),
        share(
          "newsletter",
          "newsletter stories",
          identical(newsletter$status, "on"),
          newsletter$destination
        ),
        tag$button(
          type = "submit",
          class = "question-save",
          "Follow this question"
        ),
        if (!is.null(current)) {
          tag$button(type = "submit", value = "clear", "Stop following")
        }
      )
    )
  )
}

reading_question_server <- function(
  input,
  output,
  store,
  reader_id,
  config,
  showing
) {
  tick <- shiny::reactiveVal(0L)
  output$reading_question <- shiny::renderUI({
    shiny::req(showing())
    tick()
    current <- reading_question(store, reader_id)
    reading_question_ui(
      current,
      if (!is.null(current)) question_matches(store, reader_id, current),
      orientation_destination_state(store, reader_id, config),
      newsletter_destination_state(store, reader_id, config)
    )
  })
  shiny::observeEvent(input$reading_question_change, {
    request <- input$reading_question_change
    if (
      !is.list(request) ||
        !isTRUE(showing()) ||
        !is.character(request$version) ||
        length(request$version) != 1L
    ) {
      return()
    }
    result <- tryCatch(
      {
        if (isTRUE(request$clear)) {
          change_reading_question(store, reader_id, request$version)
        } else {
          orientation <- orientation_destination_state(store, reader_id, config)
          newsletter <- newsletter_destination_state(store, reader_id, config)
          checked <- function(value, enabled, destination) {
            if (is.null(value)) {
              return("")
            }
            if (!enabled || !identical(value, destination$id)) {
              cli::cli_abort(
                "The provider changed. Reopen Highlights to review it.",
                class = "rill_question_invalid"
              )
            }
            value
          }
          if (!store_scalar_string(request$question)) {
            return()
          }
          change_reading_question(
            store,
            reader_id,
            request$version,
            request$question,
            checked(
              request$orientation,
              isTRUE(orientation$enabled),
              orientation$destination
            ),
            checked(
              request$newsletter,
              identical(newsletter$status, "on"),
              newsletter$destination
            )
          )
        }
      },
      error = identity
    )
    if (inherits(result, "error")) {
      shiny::showNotification(
        if (inherits(result, "rill_question_invalid")) {
          conditionMessage(result)
        } else {
          "Could not save your question. Try again."
        },
        type = "error"
      )
      return()
    }
    if (!isTRUE(result)) {
      shiny::showNotification(
        "The question changed elsewhere. Reopen Highlights before saving.",
        type = "warning"
      )
      return()
    }
    tick(tick() + 1L)
    shiny::showNotification(
      if (isTRUE(request$clear)) {
        "Question removed."
      } else {
        "Following your question."
      }
    )
  })
}
