# each way a run can end has its own explanation

    Code
      cat(paste0(reasons, "\n  ", vapply(reasons, explain, "")), sep = "\n")
    Output
      provider_error:httr2_http_401
        OpenAI at api.openai.com turned Rill down. Its API key may be missing, wrong, or not allowed to use this model.
      provider_error:httr2_http_404
        OpenAI at api.openai.com doesn't have the model that Rill is set to use.
      provider_error:httr2_http_429
        OpenAI at api.openai.com is turning requests away: too many at once, or the account has reached its limit. Try again in a minute.
      provider_error:httr2_http_503
        OpenAI at api.openai.com is having trouble. Try again in a minute.
      provider_error:httr2_http_400
        OpenAI at api.openai.com didn't accept the request.
      provider_error:httr2_failure
        Rill couldn't reach OpenAI at api.openai.com, or it took too long to reply.
      interrupt_unconfirmed:wall_time_limit
        OpenAI at api.openai.com stopped responding, so Rill gave up on it.
      setup_error:rlang_error
        Rill couldn't start its model. Check the RILL_AGENT_MODEL setting and the provider's API key.
      max_tokens
        This answer is cut short: it reached the longest reply the model gives.
      wall_time_limit
        Rill ran out of time.
      total_token_limit
        Rill reached its limit for a single run.
      process_restarted
        Rill restarted before it could finish.
      not_saved
        Rill couldn't save how this ended. Copy the answer now if you need it.
      empty_answer
        The model replied without an answer.
      private-provider-value
        Something went wrong before Rill could finish.

