check_agent_tool <- function(permissions, tool, input = list(), context) {
  result <- deputy::permissions_check(
    permissions,
    tool,
    input,
    context = context
  )
  testthat::expect_s7_class(
    result,
    switch(
      result$decision,
      allow = deputy::PermissionResultAllow,
      deny = deputy::PermissionResultDeny
    )
  )
  result$decision
}

# A settled run, with the ending that Deputy gives it.
agent_test_result <- function(
  stop_reason = "complete",
  finish_reason = "success",
  text = "",
  ...
) {
  deputy::AgentResult(
    stop_reason = stop_reason,
    finish_reason = finish_reason,
    turns = list(ellmer::AssistantTurn(
      text,
      finish_reason = finish_reason %||% NA_character_
    )),
    ...
  )
}

# Run callbacks until `condition()` holds. The limit only matters when a test
# is about to fail, so it's generous enough for a busy machine.
wait_until <- function(condition, session = NULL, timeout = 60) {
  deadline <- Sys.time() + timeout
  repeat {
    shiny::maskReactiveContext(later::run_now(0.01))
    if (!is.null(session)) {
      session$flushReact()
    }
    if (condition()) {
      # A flush ends by running timers, so the page can be a step behind.
      if (!is.null(session)) {
        session$flushReact()
      }
      return(invisible(TRUE))
    }
    if (Sys.time() > deadline) {
      cli::cli_abort("Timed out waiting.", class = "test_timeout")
    }
  }
}

# An agent whose replies the test controls. It works from the moment it is
# asked until the test ends or fails it.
fake_reader_agent <- function(evidence) {
  agent <- new.env(parent = emptyenv())
  agent$evidence <- evidence
  agent$asked <- character()
  agent$interrupts <- character()
  agent$working <- TRUE
  chunks <- list()
  waiting <- NULL
  deliver <- function(chunk) {
    if (is.null(waiting)) {
      chunks <<- c(chunks, list(chunk))
    } else {
      resolve <- waiting
      waiting <<- NULL
      resolve(chunk)
    }
  }
  stop_with <- function(stop_reason, finish_reason = "success") {
    agent$working <- FALSE
    agent$result <- agent_test_result(
      stop_reason,
      finish_reason,
      usage = deputy::AgentUsage(requests = 1L),
      run_id = "deputy-run"
    )
  }

  agent$get_model <- \() "gpt-test"
  agent$get_provider <- \() stop("No provider object in this test.")
  agent$set_turns <- \(turns) agent$turns <- turns
  agent$get_turns <- function(include_system_prompt = FALSE) {
    c(
      if (include_system_prompt) list(ellmer::SystemTurn("Instructions.")),
      lapply(agent$asked, ellmer::UserTurn)
    )
  }
  agent$last_run <- \() agent$result
  agent$stream_async <- function(question, stream, run_context) {
    agent$asked <- c(agent$asked, question)
    agent$run_context <- run_context
    function() {
      promises::promise(function(resolve, reject) {
        if (length(chunks)) {
          chunk <- chunks[[1L]]
          chunks <<- chunks[-1L]
          resolve(chunk)
        } else {
          waiting <<- resolve
        }
      })
    }
  }
  agent$interrupt <- function(reason) {
    agent$interrupts <- c(agent$interrupts, reason)
    agent$working
  }

  agent$say <- \(text) deliver(ellmer::ContentText(text))
  agent$call <- function(name, arguments) {
    deliver(ellmer::ContentToolRequest("call", name, arguments))
  }
  agent$cite <- function(...) {
    deliver(ellmer::ContentToolResult(evidence$cite(c(...))))
  }
  agent$end <- function(stop_reason = "complete", finish_reason = "success") {
    stop_with(stop_reason, finish_reason)
    deliver(coro::exhausted())
  }
  agent$fail <- function(class = "httr2_http_401") {
    stop_with("error")
    error <- rlang::error_cnd(class, message = "Failed.")
    deliver(promises::promise_reject(error))
  }
  agent
}

# End the runs a test leaves unfinished. Their deadlines would stay in the event
# loop, where reading an output in a later test waits for every timer.
local_agent_runs <- function(.env = parent.frame()) {
  runs <- list()
  supervise <- supervise_agent_run
  testthat::local_mocked_bindings(
    supervise_agent_run = function(...) {
      live <- supervise(...)
      runs <<- c(runs, list(live))
      live
    },
    .env = .env
  )
  withr::defer(
    for (live in runs) {
      live$settle(\() live$run)
    },
    envir = .env
  )
}

# The agents that answer Reader questions during a test, in the order they
# were built.
local_fake_reader_agents <- function(.env = parent.frame()) {
  local_agent_runs(.env)
  fakes <- new.env(parent = emptyenv())
  fakes$agents <- list()
  fakes$documents <- character()
  fakes$latest <- \() fakes$agents[[length(fakes$agents)]]
  testthat::local_mocked_bindings(
    rill_reader_agent = function(document, ..., evidence, highlights) {
      agent <- fake_reader_agent(evidence)
      agent$highlights <- highlights
      fakes$agents <- c(fakes$agents, list(agent))
      fakes$documents <- c(fakes$documents, document$document_id)
      agent
    },
    .env = .env
  )
  fakes
}

# What the Ask Rill panel shows: `messages` as `role: text` lines, and the
# HTML of its `status`. Reading an output from the mock session instead would
# wait for every timer, including the deadline of a run in progress.
local_reader_chat <- function(.env = parent.frame()) {
  chat <- new.env(parent = emptyenv())
  chat$messages <- character()
  chat$returned <- NULL
  chat$open <- 0L
  status_ui <- reader_agent_status_ui
  testthat::local_mocked_bindings(
    reader_chat_say = function(session, text, role = "assistant") {
      chat$messages <- c(chat$messages, paste0(role, ": ", chat_text(text)))
    },
    reader_chat_stream = function(session) {
      index <- length(chat$messages) + 1L
      chat$messages[[index]] <- "assistant: "
      chat$open <- chat$open + 1L
      open <- TRUE
      list(
        update = function(text) {
          if (open) {
            chat$messages[[index]] <- paste0("assistant: ", chat_text(text))
          }
        },
        close = function() {
          if (open) {
            open <<- FALSE
            chat$open <- chat$open - 1L
          }
        }
      )
    },
    clear_reader_chat = \(session) chat$messages <- character(),
    reader_agent_status_ui = function(...) {
      ui <- status_ui(...)
      chat$status <- as.character(ui)
      ui
    },
    return_reader_question = \(session, text) chat$returned <- text,
    mark_answer_ready = \(session, ready) chat$ready <- ready,
    show_answer_ready = \(session, title) chat$notice <- title,
    hide_answer_ready = \(session) chat$notice <- NULL,
    show_quoted_passage = \(session, passage) chat$quoted <- passage,
    .env = .env
  )
  chat
}

# A message as the Reader sees it, with what the page draws in parentheses and
# without the actions under an answer.
chat_text <- function(text) {
  parts <- gregexpr(
    "<rill-(progress|outcome|answer) [^>]*></rill-[a-z]+>",
    text
  )
  regmatches(text, parts) <- lapply(regmatches(text, parts), function(found) {
    vapply(
      found,
      function(part) {
        if (startsWith(part, "<rill-answer")) {
          return("")
        }
        shown <- unlist(rill_element_data(part)[
          c("done", "now", "message", "retry")
        ])
        paste0("(", paste(shown, collapse = " "), ")")
      },
      ""
    )
  })
  trimws(text)
}

rill_element_data <- function(html) {
  node <- xml2::xml_find_first(xml2::read_html(html), "//body//*[@*]")
  data <- as.list(xml2::xml_attrs(node))
  stats::setNames(data, sub("^data-", "", names(data)))
}

drafted <- function(text) {
  paste0("assistant: (Writing a draft. Passages unchecked.)\n\n", text)
}

uncited_answer <- function(text) {
  paste0("assistant: ", text, "\n\n*No passage cited.*")
}

ask_rill_test_config <- function() {
  config <- rill_config()
  config$orientation_enabled <- FALSE
  config$agent_policy_url <- "https://provider.example/privacy"
  config
}

allow_test_questions <- function(store, config, reader_id = config$actor_id) {
  set_questions_enabled(store, reader_id, TRUE, config)
}

# The Ask Rill panel on its own. Tests open a story with `open(document)`.
ask_rill_test_app <- function(
  store,
  config,
  memory_access = NULL,
  allowed = TRUE,
  story_shown = \() TRUE
) {
  if (allowed) {
    allow_test_questions(store, config)
  }
  function(input, output, session) {
    selected <- shiny::reactiveVal(NULL)
    opened_from <- shiny::reactiveVal(NULL)
    open <- function(document) {
      selected(document)
      session$flushReact()
    }
    ask <- function(question) {
      session$setInputs(reader_chat_user_input = NULL)
      session$setInputs(reader_chat_user_input = question)
    }
    panel <- ask_rill_server(
      input,
      output,
      session,
      config,
      store,
      reader_id = config$actor_id,
      session_id = rill_id("session", stats::runif(1)),
      document = selected,
      orientation_selection = opened_from,
      memory_access = memory_access,
      story_shown = story_shown
    )
  }
}

# A claimed question under supervision, without an agent behind it.
supervise_test_run <- function(
  store,
  interrupt = \(reason) TRUE,
  wall_time_seconds = 60,
  .env = parent.frame()
) {
  run <- store_begin_agent_run(
    store,
    reader_id = "reader-1",
    kind = "question",
    request_key = rill_id("test-run", stats::runif(1)),
    pinned_inputs = list(question = "What changed?"),
    worker_id = "worker",
    wall_time_seconds = wall_time_seconds
  )
  local_agent_runs(.env)
  supervise_agent_run(store, run, interrupt, wall_time_seconds)
}
