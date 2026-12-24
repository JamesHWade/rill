# A model provider that replies from a script, for the reading checks.
#
# It runs in an R process of its own, because ellmer holds up R until a provider
# starts to reply. Each case has its own address, `<url>/<case>/v1`. The provider
# keeps every request it gets, so a check can see what Rill really sent.
start_scripted_provider <- function(replies, timeout = 20) {
  if (!requireNamespace("httpuv", quietly = TRUE)) {
    cli::cli_abort(
      "Install {.pkg httpuv} to run the reading checks.",
      class = "rill_reading_eval_package_required"
    )
  }
  directory <- tempfile("rill-scripted-provider-")
  dir.create(directory)
  process <- callr::r_bg(
    serve_scripted_replies,
    args = list(replies, directory),
    supervise = TRUE,
    user_profile = FALSE,
    stderr = file.path(directory, "stderr")
  )
  stop_provider <- function() {
    process$kill()
    unlink(directory, recursive = TRUE)
  }
  ready <- file.path(directory, "port")
  deadline <- Sys.time() + timeout
  while (!file.exists(ready)) {
    if (!process$is_alive() || Sys.time() > deadline) {
      details <- readLines(file.path(directory, "stderr"), warn = FALSE)
      stop_provider()
      cli::cli_abort(
        c("The scripted provider didn't start.", utils::tail(details, 3L)),
        class = "rill_reading_eval_provider_failed"
      )
    }
    Sys.sleep(0.02)
  }
  list(
    url = function(case_id) {
      paste0("http://127.0.0.1:", readLines(ready), "/", case_id, "/v1")
    },
    requests = function(case_id) {
      path <- file.path(directory, paste0(case_id, ".jsonl"))
      if (!file.exists(path)) {
        return(list())
      }
      lapply(
        readLines(path, warn = FALSE, encoding = "UTF-8"),
        \(line) jsonlite::fromJSON(line, simplifyVector = FALSE)
      )
    },
    stop = stop_provider
  )
}

# Runs in the provider's process, so it can't use anything from Rill.
serve_scripted_replies <- function(replies, directory) {
  json <- function(value) {
    as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null"))
  }
  asked <- list()

  completion <- function(reply, turn, stream) {
    calls <- lapply(seq_along(reply$calls), function(index) {
      call <- reply$calls[[index]]
      list(
        index = index - 1L,
        id = paste0("call_", turn, "_", index),
        type = "function",
        `function` = list(name = call$name, arguments = json(call$arguments))
      )
    })
    message <- list(role = "assistant", content = reply$text)
    if (length(calls)) {
      message$tool_calls <- calls
    }
    finish <- reply$finish
    if (is.null(finish)) {
      finish <- if (length(calls)) "tool_calls" else "stop"
    }
    usage <- list(prompt_tokens = 10L, completion_tokens = 5L)
    chunk <- function(choices, ...) {
      list(id = "scripted", model = "scripted", choices = choices, ...)
    }
    if (!stream) {
      choice <- list(index = 0L, message = message, finish_reason = finish)
      return(json(chunk(list(choice), usage = usage)))
    }
    events <- c(
      json(chunk(list(list(index = 0L, delta = message)))),
      json(chunk(list(list(
        index = 0L,
        delta = stats::setNames(list(), character()),
        finish_reason = finish
      )))),
      json(chunk(list(), usage = usage)),
      "[DONE]"
    )
    paste0("data: ", events, "\n\n", collapse = "")
  }

  answer <- function(request) {
    case_id <- strsplit(request$PATH_INFO, "/", fixed = TRUE)[[1L]][[2L]]
    body <- rawToChar(request$rook.input$read())
    Encoding(body) <- "UTF-8"
    cat(
      gsub("[\r\n]+", " ", body),
      "\n",
      sep = "",
      file = file.path(directory, paste0(case_id, ".jsonl")),
      append = TRUE
    )
    script <- replies[[case_id]]
    turn <- if (is.null(asked[[case_id]])) 1L else asked[[case_id]] + 1L
    asked[[case_id]] <<- turn
    # A model that is stuck says the same thing however often it's asked.
    if (turn > length(script$replies) && isTRUE(script$repeats)) {
      reply <- script$replies[[length(script$replies)]]
    } else if (turn > length(script$replies)) {
      reply <- list(status = 410L)
    } else {
      reply <- script$replies[[turn]]
    }
    if (!is.null(reply$status)) {
      return(list(
        status = as.integer(reply$status),
        headers = list("Content-Type" = "application/json"),
        body = json(list(error = list(message = "Scripted failure.")))
      ))
    }
    stream <- isTRUE(jsonlite::fromJSON(body, simplifyVector = FALSE)$stream)
    list(
      status = 200L,
      headers = list(
        "Content-Type" = if (stream) "text/event-stream" else "application/json"
      ),
      body = completion(reply, turn, stream)
    )
  }

  port <- httpuv::randomPort(host = "127.0.0.1")
  httpuv::startServer("127.0.0.1", port, list(call = answer))
  writing <- file.path(directory, "port.new")
  writeLines(as.character(port), writing)
  file.rename(writing, file.path(directory, "port"))
  repeat {
    httpuv::service(100)
  }
}
