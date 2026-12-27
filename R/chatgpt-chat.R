# Chat through the Reader's ChatGPT plan. Adapted from ellmer, like
# chatgpt-login.R, which says where it came from and when to remove it.
#
# A plan takes the same Responses API requests as an API key, with some limits:
# https://developers.openai.com/siwc/token-sharing-open-source/preview-limitations

chatgpt_default_model <- "gpt-6.1-terra"

chatgpt_chat <- function(
  model = NULL,
  system_prompt = NULL,
  echo = "none",
  reasoning_effort = NULL
) {
  ChatGPTChat$new(
    provider = chatgpt_provider(),
    model = ellmer::Model(
      name = model %||% chatgpt_default_model,
      params = ellmer::params(reasoning_effort = reasoning_effort)
    ),
    system_prompt = system_prompt,
    echo = echo
  )
}

# A plan only streams its replies. ellmer asks for a whole one when it runs a
# structured or silent chat, so stream those too and let it collect the parts.
ChatGPTChat <- R6::R6Class(
  "ChatGPTChat",
  inherit = ellmer::Chat,
  private = list(
    submit_turns = function(user_turn, stream, ...) {
      super$submit_turns(user_turn, stream = TRUE, ...)
    },
    submit_turns_async = function(user_turn, stream, ...) {
      super$submit_turns_async(user_turn, stream = TRUE, ...)
    }
  )
)

# ellmer doesn't export the pieces a provider is made of, so an update could
# move one. Look them up when a plan is first used: Rill still loads, and every
# other provider still works.
ellmer_internal <- function(name) {
  tryCatch(
    utils::getFromNamespace(name, "ellmer"),
    error = function(error) {
      cli::cli_abort(
        c(
          "Rill can't use a ChatGPT plan with this version of ellmer.",
          "x" = "ellmer {utils::packageVersion('ellmer')} has no {.code {name}}.",
          "i" = "Set {.envvar RILL_AGENT_MODEL} to another provider for now."
        ),
        class = "rill_chatgpt_unsupported_ellmer",
        call = NULL
      )
    }
  )
}

chatgpt_classes <- new.env(parent = emptyenv())

chatgpt_provider <- function() {
  if (is.null(chatgpt_classes$provider)) {
    chatgpt_classes$provider <- chatgpt_provider_class()
  }
  chatgpt_classes$provider(
    name = "ChatGPT",
    base_url = chatgpt_resource,
    strict = TRUE
  )
}

chatgpt_provider_class <- function() {
  # S7 lets a package extend only classes that another one exports, so this one
  # belongs to no package.
  provider <- S7::new_class(
    "ProviderChatGPT",
    parent = ellmer_internal("ProviderOpenAI"),
    package = NULL
  )
  methods <- list(
    base_request = \(provider) chatgpt_request(),
    chat_params = chatgpt_params,
    chat_body = chatgpt_body,
    stream_merge_chunks = chatgpt_merge_chunks,
    value_turn = chatgpt_turn,
    # Plans have no endpoint for counting tokens.
    count_tokens = S7::method(
      ellmer_internal("count_tokens"),
      ellmer::Provider
    )
  )
  for (name in names(methods)) {
    generic <- ellmer_internal(name)
    S7::method(generic, provider) <- methods[[name]]
  }
  provider
}

# Look up the token for each request, so a chat never holds one and
# OPENAI_BASE_URL can't send it anywhere else.
chatgpt_request <- function() {
  request <- httr2::request(chatgpt_resource) |>
    httr2::req_user_agent(rill_user_agent()) |>
    httr2::req_auth_bearer_token(chatgpt_token()) |>
    httr2::req_error(body = chatgpt_error_text)
  ellmer_internal("ellmer_req_robustify")(
    request,
    is_transient = \(response) httr2::resp_status(response) == 503
  )
}

chatgpt_params <- function(provider, params) {
  ellmer_internal("standardise_params")(
    params,
    c(reasoning_effort = "reasoning_effort")
  )
}

chatgpt_body <- function(
  provider,
  model,
  stream = TRUE,
  turns = list(),
  tools = list(),
  type = NULL
) {
  instructions <- NULL
  if (length(turns) && ellmer_internal("is_system_turn")(turns[[1L]])) {
    instructions <- turns[[1L]]@text
    turns <- turns[-1L]
  }
  body <- ellmer_internal("chat_body")(
    S7::super(provider, ellmer_internal("ProviderOpenAI")),
    model,
    stream,
    turns,
    tools,
    type
  )
  body$instructions <- instructions
  body$service_tier <- NULL

  # A plan refuses R functions listed with the hosted tools, such as web search.
  is_local <- vapply(tools, S7::S7_inherits, logical(1), ellmer::ToolDef)
  if (any(is_local)) {
    declared <- list(
      type = "additional_tools",
      role = "developer",
      tools = unname(body$tools[is_local])
    )
    body$input <- c(list(declared), body$input)
    body$tools <- if (!all(is_local)) body$tools[!is_local]
  }
  body
}

# The last event can report how the reply ended without repeating what's in it,
# so keep each part as it finishes.
chatgpt_merge_chunks <- function(provider, result, chunk) {
  if (chunk$type %in% c("response.failed", "error")) {
    chatgpt_abort_reply(chunk$response$error %||% chunk$error %||% chunk)
  }
  if (identical(chunk$type, "response.output_item.done")) {
    result$output[[chunk$output_index + 1L]] <- chunk$item
  } else if (chunk$type %in% c("response.completed", "response.incomplete")) {
    reply <- chunk$response
    if (!length(reply$output)) {
      reply$output <- Filter(Negate(is.null), result$output)
    }
    return(reply)
  }
  result
}

chatgpt_abort_reply <- function(error) {
  problem <- chatgpt_error_message(error, "The request failed.")
  limited <- identical(error$code, "subscription_sharing_usage_limit_exceeded")
  cli::cli_abort(
    c("ChatGPT couldn't answer.", "x" = "{problem}"),
    class = c(if (limited) "rill_chatgpt_limit", "rill_chatgpt_failed"),
    call = NULL
  )
}

chatgpt_turn <- function(provider, model, result, has_type = FALSE) {
  if (!isTRUE(result$status %in% c("completed", "incomplete"))) {
    chatgpt_abort_reply(list(message = "The reply stopped before it was done."))
  }
  # ellmer pairs a tool's request with its result by ID. When Rill sends both
  # back, OpenAI matches them by call ID instead.
  replied <- result
  result$output <- lapply(result$output, function(item) {
    if (identical(item$type, "function_call")) {
      item$id <- item$call_id
    }
    item
  })
  turn <- ellmer_internal("value_turn")(
    S7::super(provider, ellmer_internal("ProviderOpenAI")),
    model,
    result,
    has_type
  )
  turn@json <- replied
  turn
}
