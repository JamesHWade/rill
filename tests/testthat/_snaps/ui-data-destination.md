# questions are described in Settings, the panel, and the dialog

    Code
      show(config)
    Output
      
      OpenAI
      ·
      Asks before the first question
      When you ask, sends your question, the story and anything Rill looks up in your Library to OpenAI at api.openai.com, outside this installation.
      Endpoint
      https://api.openai.com/v1
      Your agreement with the provider decides whether it keeps or trains on that text.
      Read the provider's data policy
      Turn on questions
    Code
      text(question_destination_confirmation_ui(question_destination_state(store,
        "reader-1", config)))
    Output
      
      Send questions to OpenAI?
      When you ask about a story, Rill sends OpenAI at api.openai.com your question, the story's text, your highlights and notes on it, and what you and Rill have already said about that story.
      If your question reaches past the story, Rill can also search your Library. It then sends what it finds: parts of other stories, whether you've read, starred or saved them, and your highlights and notes.
      It can search the web and open links from what it reads, too. OpenAI runs the search and may pass its search words, which can come from anything above, to a search company. The sites it opens see a visit from this installation, not your question.
      Rill sends nothing until you ask.
      OpenAI runs outside this Rill installation, so Rill can't control whether it keeps or trains on this text. Your agreement with OpenAI does.
      Read the provider's data policy (opens in a new tab)
      Not now
      Send questions to OpenAI
    Code
      invisible(set_questions_enabled(store, "reader-1", TRUE, config))
      show(config)
    Output
      
      OpenAI
      ·
      Questions on
      When you ask, sends your question, the story and anything Rill looks up in your Library to OpenAI at api.openai.com, outside this installation.
      Endpoint
      https://api.openai.com/v1
      Your agreement with the provider decides whether it keeps or trains on that text.
      Read the provider's data policy
      Turn off questions
    Code
      invisible(set_questions_enabled(store, "reader-1", FALSE, config))
      show(config)
    Output
      
      OpenAI
      ·
      Questions off
      When you ask, sends your question, the story and anything Rill looks up in your Library to OpenAI at api.openai.com, outside this installation.
      Endpoint
      https://api.openai.com/v1
      Your agreement with the provider decides whether it keeps or trains on that text.
      Read the provider's data policy
      Turn on questions
      
      Questions are off. Ask one to turn them back on.
    Code
      show(orientation_destination_test_config(policy_url = ""))
    Output
      
      OpenAI
      ·
      Policy link needed
      Rill can't send questions yet. Set RILL_AGENT_POLICY_URL to OpenAI's data policy.
      Endpoint
      https://api.openai.com/v1
      Your agreement with the provider decides whether it keeps or trains on that text.
      
      Rill can't send questions yet. Set RILL_AGENT_POLICY_URL to OpenAI's data policy.
    Code
      show(orientation_destination_test_config("aws_bedrock/claude"))
    Output
      
      AWS Bedrock
      ·
      Endpoint needed
      Rill can't send questions yet. Set RILL_AGENT_BASE_URL to the model's endpoint.
      Your agreement with the provider decides whether it keeps or trains on that text.
      Read the provider's data policy
      
      Rill can't send questions yet. Set RILL_AGENT_BASE_URL to the model's endpoint.

