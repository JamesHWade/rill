# A model provider on this computer that a real Deputy agent can stream from.
# It gives `replies` in turn, and repeats the last one. A reply can have `text`,
# `calls` to cite passages, a `finish` reason, `tokens`, or an HTTP `status`. It
# can also wait before its headers or its body.
local_test_provider <- function(replies, .env = parent.frame()) {
  directory <- withr::local_tempdir(.local_envir = .env)
  process <- callr::r_bg(
    serve_test_replies,
    args = list(replies, directory),
    supervise = TRUE,
    user_profile = FALSE,
    stderr = file.path(directory, "stderr")
  )
  withr::defer(process$kill(), envir = .env)
  ready <- file.path(directory, "port")
  wait_until(\() file.exists(ready) || !process$is_alive())
  if (!file.exists(ready)) {
    cli::cli_abort("The test provider didn't start.")
  }
  requests <- file.path(directory, "requests")
  list(
    url = paste0("http://127.0.0.1:", readLines(ready), "/v1"),
    requests = \() {
      if (file.exists(requests)) length(readLines(requests)) else 0L
    }
  )
}

# Runs in a process of its own, so it can't use anything from Rill.
serve_test_replies <- function(replies, directory) {
  json <- function(value) {
    as.character(jsonlite::toJSON(value, auto_unbox = TRUE, null = "null"))
  }
  events <- function(reply, turn) {
    delta <- list(role = "assistant", content = reply$text)
    if (!is.null(reply$calls)) {
      delta$tool_calls <- lapply(seq_along(reply$calls), function(index) {
        list(
          index = index - 1L,
          id = paste0("call_", turn, "_", index),
          type = "function",
          `function` = list(
            name = "cite_passages",
            arguments = json(list(quotes = I(reply$calls[[index]])))
          )
        )
      })
    }
    finish <- reply$finish
    if (is.null(finish)) {
      finish <- if (is.null(reply$calls)) "stop" else "tool_calls"
    }
    tokens <- if (is.null(reply$tokens)) c(10L, 5L) else reply$tokens
    data <- c(
      json(list(choices = list(list(index = 0L, delta = delta)))),
      json(list(
        choices = list(list(
          index = 0L,
          delta = list(role = "assistant"),
          finish_reason = finish
        ))
      )),
      json(list(
        choices = list(),
        usage = list(
          prompt_tokens = tokens[[1L]],
          completion_tokens = tokens[[2L]]
        )
      )),
      "[DONE]"
    )
    paste0("data: ", data, "\n\n", collapse = "")
  }
  pause <- function(seconds) if (!is.null(seconds)) Sys.sleep(seconds)

  port <- 0L
  server <- NULL
  while (is.null(server)) {
    port <- sample(20000:60000, 1L)
    server <- tryCatch(serverSocket(port), error = \(error) NULL)
  }
  writeLines(as.character(port), file.path(directory, "port.new"))
  file.rename(file.path(directory, "port.new"), file.path(directory, "port"))
  turn <- 0L
  answer <- function(connection) {
    size <- 0L
    repeat {
      line <- readLines(connection, 1L)
      if (!length(line) || !nzchar(line)) {
        break
      }
      if (grepl("^content-length:", line, ignore.case = TRUE)) {
        size <- as.integer(sub("^[^:]*: *", "", line))
      }
    }
    readChar(connection, size, useBytes = TRUE)
    turn <<- turn + 1L
    cat(turn, "\n", file = file.path(directory, "requests"), append = TRUE)
    reply <- replies[[min(turn, length(replies))]]
    pause(reply$header_delay)
    status <- if (is.null(reply$status)) "200 OK" else reply$status
    cat(
      paste0("HTTP/1.1 ", status, "\r\n"),
      "Content-Type: text/event-stream\r\n",
      "Connection: close\r\n\r\n",
      sep = "",
      file = connection
    )
    flush(connection)
    pause(reply$body_delay)
    if (is.null(reply$status)) {
      cat(events(reply, turn), file = connection)
    }
  }
  repeat {
    connection <- tryCatch(
      socketAccept(server, blocking = TRUE, open = "r+b", timeout = 60),
      error = \(error) NULL
    )
    if (!is.null(connection)) {
      # The agent hangs up when it's told to stop.
      try(answer(connection), silent = TRUE)
      try(close(connection), silent = TRUE)
    }
  }
}

# Builds Rill's own reader agent on a test provider. ellmer has a price for
# OpenAI's model, and none for an unknown one.
test_provider_agent <- function(
  provider,
  priced = FALSE,
  build = rill_reader_agent
) {
  force(build)
  function(...) {
    arguments <- list(...)
    arguments$chat <- ellmer::chat_openai_compatible(
      base_url = provider$url,
      name = if (priced) "OpenAI" else "Local",
      model = if (priced) "gpt-5.4" else "home-model",
      credentials = \() "test-key",
      echo = "none"
    )
    do.call(build, arguments)
  }
}
