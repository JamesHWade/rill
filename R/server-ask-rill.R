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
  message <- new.env(parent = emptyenv())
  message$shown <- ""
  message$open <- TRUE
  append_chat_message(session, "", "start")
  list(
    update = function(text) {
      if (!message$open || identical(text, message$shown)) {
        return(invisible(NULL))
      }
      if (startsWith(text, message$shown)) {
        append_chat_message(
          session,
          substring(text, nchar(message$shown) + 1L),
          TRUE
        )
      } else {
        append_chat_message(session, text, TRUE, "replace")
      }
      message$shown <- text
      invisible(NULL)
    },
    close = function() {
      if (message$open) {
        message$open <- FALSE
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

# A dot on the Ask Rill button, if the panel is closed.
mark_answer_ready <- function(session, ready) {
  session$sendCustomMessage("rill-answer-ready", ready)
}

# A message that an answer came in elsewhere. It goes once the Reader is there.
show_answer_ready <- function(session, title) {
  shiny::showNotification(
    ask_rill_ready_ui(title),
    id = "answer_ready",
    type = "message",
    duration = 10,
    session = session
  )
}

hide_answer_ready <- function(session) {
  shiny::removeNotification("answer_ready", session = session)
}

# The words the next question is about. NULL takes them away.
show_quoted_passage <- function(session, passage) {
  session$sendCustomMessage("rill-quote", list(passage = passage))
}

# Put a question back as the Reader wrote it, with its passage above the box. A
# quotation that isn't from the story stays in the question.
hand_back_question <- function(session, question, document) {
  parts <- passage_question_parts(question)
  passage <- if (!is.null(parts$passage)) {
    evidence_passage(parts$passage, evidence_text(document$markdown))
  }
  show_quoted_passage(session, passage)
  return_reader_question(
    session,
    if (is.null(passage)) question else parts$question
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
# `orientation_selection()` is what led the Reader to it. `story_shown()` is
# FALSE while the page still shows a story that Rill couldn't open.
#
# The page sends these inputs:
# * `reader_chat_user_input`, with `reader_chat_submission_id`, asks a question.
# * `ask_passage`, a list of `quote` and an optional `question`, asks about text
#   the Reader selected in the story. Send it with event priority. Rill ignores
#   line breaks and spacing in the quote, but the words must be in the story.
# * `quote_passage`, a list of `quote`, shows the passage above the question box.
#   The page sends it back with `ask_passage`.
# * `reuse_question`, a list of `run_id` and the `question` as the chat shows it,
#   puts an earlier question back in the box as the Reader wrote it. What the
#   chat shows has lost its Markdown, so it's only for a question without a run.
# * `ask_again` is the run of an answer in the panel. Its question is asked anew.
# * `new_conversation` starts over. An answer on its way still finishes.
# * `reader_chat_cancel` and `stop_other_answer` stop the current answer.
# * `conversations_open`, `open_conversation`, `rename_conversation` and
#   `delete_conversation` are for the list of past conversations. See
#   `reader_conversations()`.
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
  memory_access = NULL,
  story_shown = \() TRUE
) {
  in_session <- \(callback) rill_session_callback(session, callback)
  run <- shiny::reactiveVal(NULL)
  elsewhere <- shiny::reactiveVal(NULL)
  last_answer <- shiny::reactiveVal(NULL)
  panel <- new.env(parent = emptyenv())
  panel$shown_document_id <- NULL
  panel$unwatch <- \() NULL
  panel$close_answer <- \() NULL
  panel$partials <- list()
  panel$request_count <- 0L
  destination_changes <- shiny::reactiveVal(0L)
  panel$held <- NULL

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
    panel$unwatch()
    panel$close_answer()
    panel$unwatch <- panel$close_answer <- \() NULL
  }

  watch_here <- function(live) {
    answer <- reader_chat_stream(session)
    # A tool can replace the draft. Only completion can add passages.
    draft <- \() answer_markdown(live$text, NULL, streaming = TRUE)
    show <- function(...) {
      body <- draft()
      writing <- nzchar(body)
      answer$update(paste(
        c(answer_progress(live, writing), if (writing) body),
        collapse = "\n\n"
      ))
    }
    panel$close_answer <- answer$close
    panel$unwatch <- live$watch(
      on_text = in_session(show),
      on_activity = in_session(show),
      on_change = in_session(function(current) {
        run(current)
        if (!agent_run_ended(current)) {
          show()
          return(NULL)
        }
        refresh_history()
        if (identical(current$status, "completed")) {
          last_answer(current)
          answer$update(answer_with_actions(current, document_for(current)))
          mark_answer_ready(session, TRUE)
        } else if (nzchar(live$text)) {
          answer$update(paste(
            "**Partial answer. Passages unchecked.**",
            draft(),
            answer_outcome(current),
            sep = "\n\n"
          ))
          panel$partials[[current$run_id]] <- answer_plain_text(live$text)
        } else {
          answer$update(answer_outcome(current, alone = TRUE))
        }
        leave()
      })
    )
    run(live$run)
    show()
  }

  # Once the answer is in, `elsewhere()` says so until the Reader opens its story
  # or asks something else.
  watch_elsewhere <- function(live) {
    title <- document_for(live$run)$title %||% "another story"
    document_id <- live$run$pinned_inputs$document_id
    question <- list(
      title = title,
      run_id = live$run$run_id,
      document_id = document_id,
      same_copy = identical(document_id, panel$shown_document_id)
    )
    elsewhere(question)
    panel$unwatch <- live$watch(
      on_change = in_session(function(current) {
        if (!agent_run_ended(current)) {
          return(NULL)
        }
        leave()
        completed <- identical(current$status, "completed")
        elsewhere(if (completed) c(question, ready = TRUE))
        refresh_history()
        if (completed) {
          last_answer(current)
          mark_answer_ready(session, TRUE)
          show_answer_ready(session, title)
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

  show_document <- function(document, selected = NULL) {
    if (
      is.null(selected) &&
        identical(document$document_id, panel$shown_document_id)
    ) {
      return(invisible(NULL))
    }
    leave()
    if (!is.null(panel$shown_document_id)) {
      clear_reader_chat(session)
    }
    waiting <- shiny::isolate(elsewhere())
    if (!isTRUE(waiting$ready)) {
      mark_answer_ready(session, FALSE)
      elsewhere(NULL)
    } else if (identical(waiting$document_id, document$document_id)) {
      elsewhere(NULL)
    }
    show_quoted_passage(session, NULL)
    panel$held <- NULL
    panel$shown_document_id <- document$document_id
    run(NULL)
    live <- live_question()
    asked <- if (!is.null(document)) {
      # A conversation the Reader picked is shown from its start.
      limit <- if (is.null(selected)) 10L else .Machine$integer.max
      if (is.null(selected)) {
        selected <- read_ledger(latest_question(
          store,
          reader_id,
          document$document_id
        ))
      }
      read_ledger(
        store_list_question_agent_runs(
          store,
          reader_id,
          document$document_id,
          limit = limit,
          history = TRUE,
          conversation = conversation_id(selected)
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
        reader_chat_say(session, answer_with_actions(past, document))
      }
      if (newest) {
        if (identical(past$run_id, live$run$run_id)) {
          watch_here(live)
          return(invisible(NULL))
        }
        past <- if (agent_run_ended(past)) past else settle_lost_run(past)
        run(past)
        if (!answered) {
          reader_chat_say(session, answer_outcome(past, alone = TRUE))
        }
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
  refresh_history <- reader_conversations(
    input,
    output,
    store,
    reader_id,
    open_document,
    shown = function() {
      if (!is.null(run())) conversation_id(run())
    },
    open = function(run_id) {
      selected <- read_ledger(store_get_agent_run(
        store,
        reader_id,
        run_id,
        history = TRUE
      ))
      if (!is.null(selected)) show_document(open_document(), selected)
    }
  )
  start_empty <- function() {
    leave()
    panel$held <- NULL
    run(NULL)
    if (!isTRUE(shiny::isolate(elsewhere())$ready)) {
      elsewhere(NULL)
    }
    live <- live_question()
    if (!is.null(live)) watch_elsewhere(live)
  }
  # Only this tab's message closes. An answer on its way carries on.
  shiny::observeEvent(
    input$new_conversation,
    {
      start_empty()
      clear_reader_chat(session)
      refresh_history()
    },
    ignoreInit = TRUE
  )
  shiny::observeEvent(
    input$return_to_answer,
    {
      live <- live_question()
      shiny::req(
        !is.null(live),
        identical(live$run$run_id, elsewhere()$run_id),
        identical(
          open_document()$document_id,
          live$run$pinned_inputs$document_id
        )
      )
      show_document(open_document(), live$run)
      refresh_history()
    },
    ignoreInit = TRUE
  )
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
        refresh_history()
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
        for (id in names(panel$partials)) {
          if (
            is.null(read_ledger(
              store_get_agent_run(store, reader_id, id),
              default = TRUE
            ))
          ) {
            panel$partials[[id]] <- NULL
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
          panel$shown_document_id <- NULL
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
      dialog <- shiny::modalDialog(
        title = "Delete questions about this copy?",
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
      )
      shiny::showModal(htmltools::tagAppendAttributes(
        dialog,
        `data-rill-return-focus` = "ask_rill_menu"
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
    selected <- run()
    panel$shown_document_id <- NULL
    clear_reader_chat(session)
    if (is.null(selected)) {
      panel$shown_document_id <- document$document_id
      start_empty()
    } else {
      show_document(document, selected)
    }
    hand_back_question(session, question, document)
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
      from_settings = from_settings,
      web = !identical(config$agent_web, FALSE)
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
    panel$held <- list(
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
        previous = run(),
        memory_access = memory_access,
        orientation_selection = orientation_selection(),
        timezone = normalize_reader_timezone(
          shiny::isolate(input$reader_timezone)
        )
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
        paste0(
          "Rill couldn't start answering. ",
          if (explained) cli::ansi_strip(conditionMessage(asked$error)),
          if (!is.null(asked$run)) {
            paste0("\n\n", answer_outcome(asked$run))
          }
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
      # shinychat 0.5.1 sends the words, and later versions a list with them.
      question <- trimws(c(unlist(input$reader_chat_user_input), "")[[1L]])
      if (!nzchar(question)) {
        return()
      }
      current <- open_document()
      if (is.null(current)) {
        reader_chat_say(session, "Open a story first, then ask about it.")
        return()
      }
      if (!story_shown()) {
        return(refuse(
          question,
          current,
          "That story didn't open, so Rill didn't send your question."
        ))
      }
      show_document(current)
      panel$request_count <- panel$request_count + 1L
      ask(
        question,
        current,
        request_key = rill_id(
          "ask-rill",
          session_id,
          as.character(input$reader_chat_submission_id %||% panel$request_count)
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
      panel$request_count <- panel$request_count + 1L
      ask(
        question,
        current,
        request_key = rill_id("ask-passage", session_id, panel$request_count)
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
        show_quoted_passage(session, passage)
      }
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$reuse_question,
    {
      request <- as.list(input$reuse_question)
      current <- open_document()
      shiny::req(current, store_scalar_string(request$question))
      earlier <- if (store_scalar_string(request$run_id)) {
        read_ledger(store_get_agent_run(
          store,
          reader_id,
          request$run_id,
          history = TRUE
        ))
      }
      hand_back_question(
        session,
        earlier$pinned_inputs$question %||% request$question,
        current
      )
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$ask_again,
    {
      current <- open_document()
      earlier <- read_ledger(store_get_agent_run(
        store,
        reader_id,
        input$ask_again,
        history = TRUE
      ))
      shiny::req(
        current,
        identical(earlier$pinned_inputs$document_id, current$document_id)
      )
      question <- earlier$pinned_inputs$question
      reader_chat_say(session, question, role = "user")
      panel$request_count <- panel$request_count + 1L
      ask(
        question,
        current,
        request_key = rill_id("ask-again", session_id, panel$request_count)
      )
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

  stop_answer <- function(target) {
    live <- live_question()
    if (!is.null(live) && identical(live$run$run_id, target)) {
      live$stop("reader_cancelled")
    }
  }
  shiny::observeEvent(
    input$reader_chat_cancel,
    stop_answer(run()$run_id),
    ignoreInit = TRUE
  )
  # The composer has no Stop button while Rill answers about another story.
  shiny::observeEvent(
    input$stop_other_answer,
    stop_answer(elsewhere()$run_id),
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    input$questions_enable,
    {
      panel$held <- NULL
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
      stop_answer(live_question()$run$run_id)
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
      waiting <- panel$held
      panel$held <- NULL
      if (is.null(waiting)) {
        focus_destination_settings(session, "questions")
        return()
      }
      if (is.null(waiting$retry_of)) {
        hand_back_question(session, "", waiting$document)
        reader_chat_say(session, waiting$question, role = "user")
      }
      do.call(ask, waiting)
    },
    ignoreInit = TRUE
  )

  shiny::observeEvent(
    elsewhere(),
    if (!isTRUE(elsewhere()$ready)) hide_answer_ready(session),
    ignoreNULL = FALSE,
    ignoreInit = TRUE
  )

  output$question_destination_settings <- shiny::renderUI({
    destination_changes()
    question_destination_settings_ui(destination_state())
  })

  output$reader_agent_status <- shiny::renderUI({
    current <- open_document()
    destination_changes()
    other <- elsewhere()
    # The Reader can delete an answer before reading it.
    if (isTRUE(other$ready) && !identical(other$run_id, last_answer()$run_id)) {
      other <- NULL
    }
    shiny::tagList(
      question_destination_note_ui(destination_state()),
      if (!is.null(current)) reader_agent_document_note_ui(current),
      reader_agent_status_ui(other)
    )
  })
  shiny::observe({
    shiny::updateActionButton(
      session,
      "delete_questions",
      disabled = is.null(run()) || !agent_run_ended(run())
    )
  })
  shiny::outputOptions(output, "reader_agent_status", suspendWhenHidden = FALSE)

  session$onSessionEnded(\() panel$unwatch())

  list(
    run = run,
    last_answer = last_answer,
    reopen = function(document, saved) {
      show_document(document, saved)
      refresh_history()
    },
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
    partial = \(run_id) panel$partials[[run_id]],
    # Read each time, for a choice made in another session.
    destination = function() {
      destination_changes()
      destination_state()
    }
  )
}
