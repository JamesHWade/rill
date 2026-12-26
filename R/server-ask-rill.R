# The Ask Rill panel in one browser session.

append_chat_message <- function(
  session,
  text,
  chunk,
  operation = "append",
  role = "assistant"
) {
  shinychat::chat_append_message(
    "reader_chat",
    list(role = role, content = text),
    chunk = chunk,
    operation = operation,
    session = session
  )
}

reader_chat_say <- function(session, text, role = "assistant") {
  append_chat_message(session, text, chunk = FALSE, role = role)
}

# One message that grows. shinychat keeps its composer locked until the
# message is closed.
reader_chat_stream <- function(session) {
  shown <- ""
  open <- TRUE
  append_chat_message(session, "", "start")
  list(
    update = function(text) {
      if (!open || identical(text, shown)) {
        return(invisible(NULL))
      }
      if (startsWith(text, shown)) {
        append_chat_message(session, substring(text, nchar(shown) + 1L), TRUE)
      } else {
        append_chat_message(session, text, TRUE, "replace")
      }
      shown <<- text
      invisible(NULL)
    },
    close = function() {
      if (open) {
        open <<- FALSE
        append_chat_message(session, "", "end")
      }
      invisible(NULL)
    }
  )
}

clear_reader_chat <- function(session) {
  # `greeting = TRUE` would also remove the greeting, and Rill has no
  # chat_server() to send it again.
  shinychat::chat_clear("reader_chat", session = session)
}

return_reader_question <- function(session, question) {
  shinychat::update_chat_user_input(
    "reader_chat",
    value = question,
    focus = TRUE,
    session = session
  )
}

show_ask_rill_note <- function(text) {
  shiny::showNotification(text, type = "message")
}

# The panel follows the open Document: it shows that Document's questions and
# answers, and joins an answer that is still on its way. Leaving a story only
# stops watching. The answer finishes, and is there on return.
#
# `document()` is the open Document, and may fail when no story is open.
# `orientation_selection()` is what led the Reader to it.
#
# The page sends these inputs:
# * `reader_chat_user_input`, with `reader_chat_submission_id`, asks a question.
# * `ask_passage`, a list of `quote` and an optional `question`, asks about text
#   the Reader selected in the story. Send it with event priority. Rill ignores
#   line breaks and spacing in the quote, but the words must be in the story.
# * `quote_passage`, a list of `quote` and `draft`, puts the passage in the
#   question box above whatever the Reader has written there.
# * `reader_chat_cancel` and `stop_other_answer` stop the current answer.
# * `retry_agent_run` repeats a question that ended without an answer.
# * `questions_enable` and `questions_disable`, in Settings, and
#   `questions_confirm`, in the dialog, say whether Rill may send questions.
#
# The result is a list:
# * `run()`: the newest question about the open Document, or NULL.
# * `last_answer()`: the Reader's newest finished answer, or NULL. Call it with
#   NULL to forget an answer whose Document is gone.
# * `resume()`: the Document to open on a fresh visit, or NULL.
# * `partial(run_id)`: what this session saw of an answer that never finished.
ask_rill_server <- function(
  input,
  output,
  session,
  config,
  store,
  reader_id,
  session_id,
  document,
  orientation_selection = \() NULL,
  memory_access = NULL
) {
  in_session <- \(callback) rill_session_callback(session, callback)
  run <- shiny::reactiveVal(NULL)
  elsewhere <- shiny::reactiveVal(NULL)
  last_answer <- shiny::reactiveVal(NULL)
  shown_document_id <- NULL
  unwatch <- \() NULL
  close_answer <- \() NULL
  partials <- list()
  request_count <- 0L
  destination_changes <- shiny::reactiveVal(0L)
  held <- NULL

  read_ledger <- function(code, default = NULL) {
    tryCatch(code, error = function(error) {
      telemetry_log(
        "warn",
        "agent_run.read_failed",
        list("error.type" = class(error)[[1L]])
      )
      default
    })
  }
  document_for <- function(run) {
    read_ledger(store_get_document_by_id(
      store,
      reader_id,
      run$pinned_inputs$document_id
    ))
  }
  live_question <- \() live_agent_run(store, reader_id, "question")

  latest_answer <- function() {
    read_ledger(store_get_latest_agent_run(
      store,
      reader_id,
      "question",
      status = "completed",
      history = TRUE
    ))
  }
  newest_answer <- latest_answer()
  if (!is.null(newest_answer) && !is.null(document_for(newest_answer))) {
    last_answer(newest_answer)
  }

  leave <- function() {
    unwatch()
    close_answer()
    unwatch <<- close_answer <<- \() NULL
  }

  watch_here <- function(live) {
    answer <- reader_chat_stream(session)
    show <- function(text, label = "Draft") {
      # A tool can replace the draft. Only completion can add passages.
      body <- answer_markdown(text, NULL, streaming = TRUE)
      answer$update(
        if (nzchar(body)) paste0("**", label, "**\n\n", body) else ""
      )
    }
    close_answer <<- answer$close
    unwatch <<- live$watch(
      on_text = in_session(show),
      on_change = in_session(function(current) {
        run(current)
        if (!agent_run_ended(current)) {
          return(NULL)
        }
        if (identical(current$status, "completed")) {
          last_answer(current)
          answer$update(answer_message(current, document_for(current)))
        } else if (nzchar(live$text)) {
          # A new question replaces the panel status, but this message stays.
          show(live$text, "Partial answer. Passages unchecked.")
          partials[[current$run_id]] <<- answer_plain_text(live$text)
        } else {
          answer$update("*No answer.*")
        }
        leave()
      })
    )
    run(live$run)
    show(live$text)
  }

  watch_elsewhere <- function(live) {
    title <- document_for(live$run)$title %||% "another story"
    elsewhere(list(title = title, run_id = live$run$run_id))
    unwatch <<- live$watch(
      on_change = in_session(function(current) {
        if (!agent_run_ended(current)) {
          return(NULL)
        }
        leave()
        elsewhere(NULL)
        if (identical(current$status, "completed")) {
          last_answer(current)
          shiny::showNotification(
            ask_rill_ready_ui(title),
            type = "message",
            duration = 10
          )
        }
      })
    )
  }

  # A run the ledger calls active but nobody is working on was lost with its
  # process.
  settle_lost_run <- function(lost) {
    read_ledger(
      store_interrupt_agent_run(
        store,
        reader_id = reader_id,
        run_id = lost$run_id,
        worker_id = lost$worker_id,
        terminal_reason = "process_restarted"
      )
    ) %||%
      lost
  }

  show_document <- function(document) {
    if (identical(document$document_id, shown_document_id)) {
      return(invisible(NULL))
    }
    leave()
    if (!is.null(shown_document_id)) {
      clear_reader_chat(session)
    }
    shown_document_id <<- document$document_id
    run(NULL)
    elsewhere(NULL)
    live <- live_question()
    asked <- if (!is.null(document)) {
      read_ledger(
        store_list_question_agent_runs(
          store,
          reader_id,
          document$document_id,
          history = TRUE
        ),
        list()
      )
    }
    for (past in asked) {
      newest <- identical(past, asked[[length(asked)]])
      answered <- identical(past$status, "completed")
      if (!answered && !newest) {
        next
      }
      reader_chat_say(session, past$pinned_inputs$question, role = "user")
      if (answered) {
        reader_chat_say(session, answer_message(past, document))
      }
      if (newest) {
        if (identical(past$run_id, live$run$run_id)) {
          watch_here(live)
          return(invisible(NULL))
        }
        run(if (agent_run_ended(past)) past else settle_lost_run(past))
      }
    }
    if (!is.null(live)) {
      watch_elsewhere(live)
    }
    invisible(NULL)
  }

  open_document <- shiny::reactive({
    tryCatch(document(), error = \(error) NULL)
  })
  shiny::observe({
    current <- open_document()
    shiny::isolate(show_document(current))
  })

  # All browser sessions in this process share the Reader's invalidation.
  if (!is.null(store$history_changes)) {
    if (is.null(store$history_changes[[reader_id]])) {
      store$history_changes[[reader_id]] <- shiny::reactiveVal(0)
    }
    changed <- store$history_changes[[reader_id]]
    shiny::observeEvent(
      changed(),
      {
        previous <- last_answer()
        if (
          !is.null(previous) &&
            is.null(read_ledger(store_get_agent_run(
              store,
              reader_id,
              previous$run_id,
              history = TRUE
            )))
        ) {
          latest <- latest_answer()
          last_answer(
            if (!is.null(latest) && !is.null(document_for(latest))) latest
          )
        }
        for (id in names(partials)) {
          if (
            is.null(read_ledger(
              store_get_agent_run(store, reader_id, id),
              default = TRUE
            ))
          ) {
            partials[[id]] <<- NULL
          }
        }
        if (
          !is.null(run()) &&
            agent_run_ended(run()) &&
            is.null(read_ledger(store_get_agent_run(
              store,
              reader_id,
              run()$run_id,
              history = TRUE
            )))
        ) {
          clear_reader_chat(session)
          shown_document_id <<- NULL
          show_document(open_document())
        }
      },
      ignoreInit = TRUE
    )
  }

  deletion <- shiny::reactiveVal(NULL)
  shiny::observeEvent(
    input$delete_questions,
    {
      current <- open_document()
      shiny::req(current, run(), agent_run_ended(run()))
      ids <- read_ledger(question_ids(store, reader_id, current$document_id))
      shiny::req(length(ids) > 0L, run()$run_id %in% ids)
      deletion(list(id = current$document_id, ids = ids))
      shiny::showModal(shiny::modalDialog(
        title = "Delete questions for this copy?",
        shiny::tags$p(current$title),
        shiny::tags$p(sprintf(
          "Delete all questions and answers for this reading copy (%d attempts), including older ones outside the panel.",
          length(ids)
        )),
        shiny::tags$p(
          "Your saved ratings keep their own copies. This cannot be undone."
        ),
        footer = shiny::tagList(
          shiny::actionButton("cancel_delete_questions", "Cancel"),
          shiny::actionButton(
            "confirm_delete_questions",
            "Delete questions",
            class = "btn-danger"
          )
        )
      ))
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$cancel_delete_questions,
    {
      deletion(NULL)
      shiny::removeModal()
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$confirm_delete_questions,
    {
      selected <- deletion()
      shiny::req(selected)
      deletion(NULL)
      shiny::removeModal()
      deleted <- identical(selected$id, open_document()$document_id) &&
        !is.null(read_ledger(store_delete_questions(
          store,
          reader_id,
          selected$id,
          selected$ids
        )))
      if (!deleted) {
        show_ask_rill_note(
          "Could not delete these questions. Finish any active answer and review this copy again."
        )
      }
    },
    ignoreInit = TRUE
  )

  # Show the conversation as it now stands, and hand the question back.
  refuse <- function(question, document, why = NULL) {
    shown_document_id <<- NULL
    clear_reader_chat(session)
    show_document(document)
    return_reader_question(session, question)
    if (!is.null(why)) {
      show_ask_rill_note(why)
    }
    invisible(NULL)
  }

  destination_state <- function() {
    question_destination_state(store, reader_id, config)
  }
  confirm_destination <- function(state, from_settings = FALSE) {
    shiny::showModal(question_destination_confirmation_ui(
      state,
      memory = !is.null(memory_access),
      from_settings = from_settings
    ))
  }
  # Another session may have changed the Reader's choice, so every question
  # looks it up. A question that has to wait stays in the question box.
  hold <- function(state, question, document, request_key, retry_of) {
    destination_changes(shiny::isolate(destination_changes()) + 1L)
    if (is.null(retry_of)) {
      refuse(question, document)
    }
    if (!is.null(state$missing)) {
      show_ask_rill_note(question_destination_problem(state))
      return(invisible(NULL))
    }
    held <<- list(
      question = question,
      document = document,
      request_key = request_key,
      retry_of = retry_of
    )
    confirm_destination(state)
    invisible(NULL)
  }

  ask <- function(question, document, request_key, retry_of = NULL) {
    live <- live_question()
    if (!is.null(live) && !identical(live$run$request_key, request_key)) {
      return(refuse(
        question,
        document,
        "Rill is still answering your last question. Wait for it, or stop it."
      ))
    }
    destination <- destination_state()
    if (!identical(destination$status, "allowed")) {
      return(hold(destination, question, document, request_key, retry_of))
    }
    asked <- tryCatch(
      ask_rill(
        store,
        config,
        reader_id = reader_id,
        session_id = session_id,
        document = document,
        question = question,
        request_key = request_key,
        retry_of = retry_of,
        memory_access = memory_access,
        orientation_selection = orientation_selection()
      ),
      error = \(error) list(error = error)
    )
    if (!is.null(asked$error)) {
      telemetry_log(
        "warn",
        "ask_rill.start_failed",
        list("error.type" = class(asked$error)[[1L]])
      )
      # Rill's own messages and the agent's setup error say what to fix.
      explained <- !is.null(asked$run) ||
        any(startsWith(class(asked$error), "rill_"))
      reader_chat_say(
        session,
        paste(
          "Rill couldn't start answering.",
          if (explained) cli::ansi_strip(conditionMessage(asked$error))
        )
      )
    }
    if (!is.null(asked$run)) {
      run(asked$run)
    }
    if (!is.null(asked$live)) {
      leave()
      elsewhere(NULL)
      if (isTRUE(asked$new_conversation)) {
        reader_chat_say(
          session,
          paste(
            "**New conversation.** Reader Memory or the model's provider",
            "changed, so earlier messages stay here but aren't sent to Rill."
          )
        )
      }
      watch_here(asked$live)
    }
    invisible(asked$run)
  }

  shiny::observeEvent(
    input$reader_chat_user_input,
    {
      question <- trimws(input$reader_chat_user_input %||% "")
      if (!nzchar(question)) {
        return()
      }
      current <- open_document()
      if (is.null(current)) {
        reader_chat_say(session, "Open a story first, then ask about it.")
        return()
      }
      show_document(current)
      request_count <<- request_count + 1L
      ask(
        question,
        current,
        request_key = rill_id(
          "ask-rill",
          session_id,
          as.character(input$reader_chat_submission_id %||% request_count)
        )
      )
    },
    ignoreInit = TRUE
  )

  # The passage the Reader selected, or NULL after saying what is wrong with it.
  selected_passage <- function(quote, document) {
    passage <- if (!is.null(document) && store_scalar_string(quote)) {
      evidence_passage(quote, evidence_text(document$markdown))
    }
    problem <- if (is.null(passage)) {
      "Rill couldn't find that passage in this story. Select it again."
    } else if (nchar(passage) > passage_question_max_characters()) {
      "That's a long passage. Select a few sentences to ask about."
    }
    if (is.null(problem)) {
      return(passage)
    }
    show_ask_rill_note(problem)
    NULL
  }

  shiny::observeEvent(
    input$ask_passage,
    {
      request <- as.list(input$ask_passage)
      current <- open_document()
      passage <- selected_passage(request$quote, current)
      if (is.null(passage)) {
        return()
      }
      question <- passage_question(
        passage,
        request$question %||% "What does this passage mean?"
      )
      show_document(current)
      reader_chat_say(session, question, role = "user")
      request_count <<- request_count + 1L
      ask(
        question,
        current,
        request_key = rill_id("ask-passage", session_id, request_count)
      )
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$quote_passage,
    {
      request <- as.list(input$quote_passage)
      passage <- selected_passage(request$quote, open_document())
      if (!is.null(passage)) {
        return_reader_question(
          session,
          passage_question(passage, request$draft %||% "")
        )
      }
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$retry_agent_run,
    {
      previous <- run()
      current <- open_document()
      if (
        is.null(previous) ||
          is.null(current) ||
          !previous$status %in% c("failed", "cancelled", "interrupted")
      ) {
        return()
      }
      ask(
        previous$pinned_inputs$question,
        current,
        # A second press on the same button is the same retry.
        request_key = rill_id("ask-rill-retry", previous$run_id),
        retry_of = previous
      )
    },
    ignoreInit = TRUE
  )

  stop_answer <- function() {
    live <- live_question()
    if (!is.null(live)) {
      live$stop("reader_cancelled")
    }
  }
  shiny::observeEvent(
    input$reader_chat_cancel,
    stop_answer(),
    ignoreInit = TRUE
  )
  # The composer has no Stop button while Rill answers about another story.
  shiny::observeEvent(input$stop_other_answer, stop_answer(), ignoreInit = TRUE)

  shiny::observeEvent(
    input$questions_enable,
    {
      held <<- NULL
      state <- destination_state()
      if (is.null(state$missing)) {
        confirm_destination(state, from_settings = TRUE)
      }
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$questions_disable,
    {
      set_questions_enabled(store, reader_id, FALSE, config)
      destination_changes(destination_changes() + 1L)
      stop_answer()
      focus_destination_settings(session, "questions")
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$questions_confirm,
    {
      set_questions_enabled(store, reader_id, TRUE, config)
      destination_changes(destination_changes() + 1L)
      shiny::removeModal()
      waiting <- held
      held <<- NULL
      if (is.null(waiting)) {
        focus_destination_settings(session, "questions")
        return()
      }
      if (is.null(waiting$retry_of)) {
        return_reader_question(session, "")
        reader_chat_say(session, waiting$question, role = "user")
      }
      do.call(ask, waiting)
    },
    ignoreInit = TRUE
  )

  output$question_destination_settings <- shiny::renderUI({
    destination_changes()
    question_destination_settings_ui(destination_state())
  })

  output$reader_agent_status <- shiny::renderUI({
    current <- open_document()
    destination_changes()
    shiny::tagList(
      question_destination_note_ui(destination_state()),
      if (!is.null(current)) reader_agent_document_note_ui(current),
      reader_agent_status_ui(run(), elsewhere()),
      if (!is.null(run()) && agent_run_ended(run())) {
        shiny::actionLink("delete_questions", "Delete questions for this copy")
      }
    )
  })
  shiny::outputOptions(output, "reader_agent_status", suspendWhenHidden = FALSE)

  session$onSessionEnded(\() unwatch())

  list(
    run = run,
    last_answer = last_answer,
    resume = function() {
      latest <- read_ledger(store_get_latest_agent_run(
        store,
        reader_id,
        "question"
      ))
      if (!is.null(latest) && question_run_reopens(latest)) {
        document_for(latest)
      }
    },
    partial = \(run_id) partials[[run_id]]
  )
}
