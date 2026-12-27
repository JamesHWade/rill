# the Reader learns what to do when a plan fails

    Code
      explain("provider_error:rill_chatgpt_signed_out")
    Output
      [1] "Rill isn't signed in to ChatGPT. On the computer that runs Rill, run rill::chatgpt_login()."
    Code
      explain("agent_error:httr2_http_403")
    Output
      [1] "ChatGPT turned Rill down. Your plan or workspace may not allow this model, or may not let other apps use it."
    Code
      explain("agent_error:rill_chatgpt_limit")
    Output
      [1] "ChatGPT says Rill has reached a limit on your plan. See your usage at chatgpt.com/settings/usage, or try again later."
    Code
      explain("agent_error:rill_chatgpt_unreachable")
    Output
      [1] "Rill couldn't reach ChatGPT, or it took too long to reply."
    Code
      explain("agent_error:rill_chatgpt_failed")
    Output
      [1] "ChatGPT stopped before it finished. Try again in a minute."
    Code
      explain("agent_error:httr2_http_500")
    Output
      [1] "ChatGPT at api.openai.com is having trouble. Try again in a minute."
    Code
      explain("wall_time_limit")
    Output
      [1] "Rill ran out of time."

