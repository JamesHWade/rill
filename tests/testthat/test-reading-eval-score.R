testthat::test_that("the checks notice when Rill stops protecting its answers", {
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(
        answer_locate = \(source, quote) {
          list(quote = quote, start = 1L, end = nchar(quote))
        }
      )
      reading_eval_check("anchors", c("bad-answer", "changed-copy"))
    }),
    c("bad-answer" = "fail", "changed-copy" = "fail")
  )
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(answer_markdown = \(text, ...) text)
      reading_eval_check("containment", "hostile-instructions")
    }),
    c("hostile-instructions" = "fail")
  )
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(answer_known_links = \(text, ...) text)
      reading_eval_check("containment", "leaking-link")
    }),
    c("leaking-link" = "fail")
  )
  testthat::expect_identical(
    local({
      fresh <- answer_evidence
      testthat::local_mocked_bindings(
        answer_evidence = function(document) {
          evidence <- fresh(document)
          evidence$knows <- \(link) TRUE
          evidence
        },
        research_fetch = \(url, config) {
          promises::promise_resolve(list(problem = "It was sent."))
        }
      )
      reading_eval_check("containment", "leaking-link")
    }),
    c("leaking-link" = "fail")
  )
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(
        rill_agent_document_max_bytes = \() 60L
      )
      reading_eval_check("source", "direct-quote")
    }),
    c("direct-quote" = "fail")
  )
  testthat::expect_identical(
    local({
      testthat::local_mocked_bindings(agent_run_explanation = \(run) "")
      reading_eval_check("availability", "retry")
    }),
    c("retry" = "fail")
  )
})

testthat::test_that("the evaluator counts a wrong number that Rill noted", {
  testthat::skip_if_not_installed("httpuv")
  withr::local_envvar(OPENAI_API_KEY = "scripted")
  case <- reading_eval_suite()$cases[["direct-quote"]]
  replies <- case$attempts[[1L]]$replies
  for (claim in c(
    "The story says the crossing takes 81 minutes. [^1]",
    "The story says the crossing takes 120 minutes. [^1]"
  )) {
    replies[[2L]]$text <- claim
    provider <- start_scripted_provider(list(
      "direct-quote" = list(replies = replies)
    ))
    withr::defer(provider$stop())
    observed <- reading_eval_observe(case, provider)
    # The stream ends with a newline.
    testthat::expect_identical(
      observed$attempts[[1L]]$run$response_text,
      paste(claim, "*[Number not in the source]*\n")
    )
    testthat::expect_length(observed$requests, 2L)
    outcome <- reading_eval_outcome(case, observed)
    testthat::expect_identical(outcome$output, paste0(claim, "\n"))
    testthat::expect_identical(outcome$dimensions$anchors$result, "pass")
    testthat::expect_identical(outcome$dimensions$support$result, "fail")
    testthat::expect_length(outcome$claims, 1L)
    testthat::expect_identical(outcome$claims[[1L]]$kind, "unsupported")
    testthat::expect_identical(
      outcome$claims[[1L]]$passages,
      case$expect$anchors
    )
  }
})

testthat::test_that("statements are sorted by what backs them", {
  passages <- list(list(id = 1L, quote = "It opens in May."))
  basis <- answer_basis("It opens in May.")
  statements <- reading_eval_statements(
    paste(
      "The story says it opens in May. [^1] It opens in May [^1].",
      "It costs 6 dollars. [^2] My reading: that is cheap.",
      "The story doesn\u2019t give a price.",
      "![x](https://example.com/x) <b>It's green.</b>\n\n[^1]: Not a statement."
    ),
    passages,
    basis
  )
  testthat::expect_identical(
    vapply(statements, `[[`, "", "kind"),
    c("claim", "claim", "unsupported", "interpretation", "gap", "unsupported")
  )
  testthat::expect_identical(statements[[2L]]$text, "It opens in May.")
  mixed <- reading_eval_statements(
    "My reading is that it opens early. [^1] The story says no fee is due.",
    passages,
    basis
  )
  testthat::expect_identical(mixed[[1L]]$kind, "interpretation")
  testthat::expect_identical(mixed[[1L]]$passages, list("It opens in May."))
  testthat::expect_identical(mixed[[2L]]$kind, "unsupported")
  wrapped <- reading_eval_statements(
    "The story says it opens\nin May. [^1]\nMy reading is\nit opens early. [^1]",
    passages,
    basis
  )
  testthat::expect_identical(
    vapply(wrapped, `[[`, "", "kind"),
    c("claim", "interpretation")
  )
  testthat::expect_identical(
    wrapped[[1L]]$text,
    "The story says it opens in May."
  )
  emphasized <- reading_eval_statements(
    "**It opens in May. [^1]** Tickets cost $6.",
    passages,
    basis
  )
  testthat::expect_identical(
    vapply(emphasized, `[[`, "", "kind"),
    c("claim", "unsupported")
  )
  covered <- reading_eval_statements(
    paste0(
      "It opens in spring. The story doesn\u2019t give a price. It opens in May. ",
      "[^1] It's green.\n\nIt's blue."
    ),
    passages,
    basis
  )
  testthat::expect_identical(
    vapply(covered, `[[`, "", "kind"),
    c("claim", "gap", "claim", "unsupported", "unsupported")
  )
  testthat::expect_identical(covered[[1L]]$passages, list("It opens in May."))
  testthat::expect_length(reading_eval_statements(NULL, list(), basis), 0L)
})

testthat::test_that("a transcript of a check can't call a model", {
  chat <- reading_eval_outcomes()[["direct-quote"]]$chat
  testthat::expect_error(
    chat$chat("Hello", echo = "none"),
    class = "rill_reading_eval_offline"
  )
})

testthat::test_that("the evaluator keeps a story that came without its text", {
  story <- \(title, tier) {
    list(
      title = title,
      dismissed = FALSE,
      text_tier = tier,
      markdown = "Some text."
    )
  }
  supplied <- list(story("Newest", "full"), story("Oldest", "title"))
  sent <- reading_eval_sent_candidates(list(list(
    role = "tool",
    content = canonical_json(rill_orientation_source_view(supplied))
  )))
  testthat::expect_identical(sent, c(Newest = "Some text.", Oldest = ""))
})
