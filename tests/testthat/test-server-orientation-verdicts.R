testthat::test_that("each change is saved with the Orientation it is about", {
  store <- local_orientation_backend_store("memory", "reader")
  shown <- function(revision, picks = 2L) {
    verdict_test_orientation(store, "reader", revision, picks)
  }
  logged <- list()
  testthat::local_mocked_bindings(
    telemetry_log = \(...) logged[[length(logged) + 1L]] <<- list(...)
  )
  shiny::testServer(verdicts_test_app(store, "reader"), {
    say <- answer_verdict(session)
    saved <- \(about) orientation_verdict(store, "reader", about)
    # Only what the page showed can be judged.
    testthat::expect_identical(
      say("revision-1", stories = "yes")[c("ok", "gone")],
      list(ok = FALSE, gone = TRUE)
    )

    testthat::expect_null(verdicts$view(NULL, list()))
    verdicts$view(shown("revision-1"), list())
    testthat::expect_identical(
      say("revision-1", stories = "yes")[c("ok", "gone")],
      list(ok = TRUE, gone = FALSE)
    )
    # Other picks arrive while the Reader writes about the last ones.
    verdicts$view(shown("revision-2"), list())
    say("revision-1", stories = "yes", words = "More craft.")
    testthat::expect_identical(saved("revision-1")$comment, "More craft.")
    testthat::expect_null(saved("revision-2"))

    # The browser sends everything again to undo a Clear.
    say("revision-1")
    testthat::expect_null(saved("revision-1"))
    say("revision-1", words = "More craft.")
    testthat::expect_identical(saved("revision-1")$comment, "More craft.")

    refused <- say("revision-2", stories = "perhaps")
    testthat::expect_identical(
      refused[c("ok", "gone")],
      list(ok = FALSE, gone = FALSE)
    )
    testthat::expect_null(saved("revision-2"))
    testthat::expect_identical(logged[[2L]][[2L]], "orientation.verdict_failed")
    session$setInputs(orientation_verdict = "not a request")
    session$setInputs(orientation_verdict = list(request = "1", about = NULL))
    testthat::expect_length(logged, 2L)
  })
  # A session that didn't show those picks can still change what was said.
  shiny::testServer(verdicts_test_app(store, "reader"), {
    say <- answer_verdict(session)
    testthat::expect_identical(say("revision-1", stories = "no")$ok, TRUE)
    testthat::expect_identical(say("revision-2", stories = "no")$ok, FALSE)
  })
})

testthat::test_that("answers are saved before anything else in the same message", {
  store <- local_orientation_backend_store("memory", "reader")
  seen <- NULL
  app <- function(input, output, session) {
    shiny::observeEvent(input$look_again, {
      seen <<- orientation_verdict(store, "reader", "revision-1")$comment
    })
    verdicts <- orientation_verdicts_server(
      session,
      store,
      "reader",
      \() list(demo_mode = TRUE)
    )
  }
  shiny::testServer(app, {
    session$sendCustomMessage <- \(...) NULL
    verdicts$view(
      verdict_test_orientation(store, "reader", "revision-1"),
      list()
    )
    session$setInputs(
      look_again = 1,
      orientation_verdict = list(
        request = "1",
        about = "revision-1",
        words = "More craft."
      )
    )
  })
  testthat::expect_identical(seen, "More craft.")
})

testthat::test_that("the page starts from what was said before", {
  store <- local_orientation_backend_store("memory", "reader")
  orientation <- verdict_test_orientation(store, "reader", "revision-1", 3L)
  shiny::testServer(verdicts_test_app(store, "reader"), {
    say <- answer_verdict(session)
    panel <- function() {
      questions <- verdicts$view(orientation, list())$questions
      xml2::xml_find_first(
        xml2::read_html(as.character(questions)),
        "//section"
      )
    }
    read <- \(name) jsonlite::fromJSON(xml2::xml_attr(panel(), name))
    testthat::expect_identical(read("data-passed-on"), list())
    feedback_save(
      store,
      "reader",
      feedback_target(
        store,
        "reader",
        "pick",
        list(
          reader_id = "reader",
          agent_run_id = "missing",
          card_id = orientation$picks[[2L]]$card_id
        )
      ),
      "not_helpful"
    )
    testthat::expect_identical(
      read("data-passed-on"),
      orientation$picks[[2L]]$document_id
    )

    missed <- orientation$picks[[1L]]$document_id
    say("revision-1", stories = "some", missed = list(missed), words = "Less.")
    testthat::expect_identical(
      read("data-saved"),
      list(stories = "some", notes = NULL, missed = missed, words = "Less.")
    )
    # A pick that has since left the Library is still one it was about.
    orientation$picks <- orientation$picks[-1L]
    testthat::expect_length(
      xml2::xml_find_all(panel(), ".//*[@data-document-id]"),
      3L
    )
  })
})

testthat::test_that("a verdict keeps the picks it is about, with their sources", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    source <- list(
      reader_id = "reader",
      revision_id = "revision",
      agent_run_id = "missing",
      question = "How do these sources differ?",
      cards = list(
        list(
          document_id = "a",
          interpretation = "Claim A",
          evidence = "Excerpt A"
        ),
        list(
          document_id = "b",
          interpretation = "Claim B",
          evidence = "Excerpt B"
        )
      )
    )
    candidates <- list(
      list(
        document = list(
          document_id = "b",
          source_url = "https://example.org/b"
        ),
        entry = list(
          title = "Source B",
          feed_title = "Site B",
          published_at = "2000-01-02 12:00:00"
        )
      ),
      list(
        document = list(
          document_id = "a",
          title = "Source A",
          site = "Site A",
          canonical_url = "https://example.org/a",
          markdown = "Unquoted private body",
          acquisition_method = "web_extraction",
          producer = "test-extractor",
          captured_at = "2000-01-03 12:00:00",
          content_hash = "hash-a"
        ),
        entry = list(published_at = "2000-01-01 12:00:00")
      )
    )
    shiny::testServer(verdicts_test_app(store, "reader"), {
      say <- answer_verdict(session)
      verdicts$view(with_test_picks(source, candidates), list())
      say("revision", stories = "yes")
      candidates[[2]]$document$title <- "Changed title"
      verdicts$view(with_test_picks(source, candidates), list())
      say("revision", stories = "yes", notes = "no")
      saved <- store_list_reader_feedback(store, "reader")
      testthat::expect_length(saved, 1L)
      saved <- saved[[1L]]
      cards <- saved$snapshot$output$cards
      testthat::expect_identical(
        vapply(cards, function(card) card$source$title, character(1)),
        c("Source A", "Source B")
      )
      testthat::expect_identical(
        vapply(cards, function(card) card$source$site, character(1)),
        c("Site A", "Site B")
      )
      testthat::expect_identical(
        cards[[1]]$source$original_url,
        "https://example.org/a"
      )
      testthat::expect_identical(
        cards[[1]]$source$published_at,
        "2000-01-01 12:00:00"
      )
      testthat::expect_identical(cards[[1]]$source$content_hash, "hash-a")
      testthat::expect_null(cards[[1]]$source$markdown)
      preview <- xml2::read_html(as.character(feedback_output_ui(
        saved$snapshot$output
      )))
      testthat::expect_identical(
        xml2::xml_find_chr(
          preview,
          "string((//dl)[1]/dd[preceding-sibling::dt[1]='Title'])"
        ),
        "Source A"
      )
      testthat::expect_identical(
        xml2::xml_find_chr(
          preview,
          "string((//dl)[2]/dd[preceding-sibling::dt[1]='Title'])"
        ),
        "Source B"
      )
      testthat::expect_identical(
        xml2::xml_text(xml2::xml_find_all(preview, ".//blockquote")),
        c("Excerpt A", "Excerpt B")
      )
    })
  }
})

testthat::test_that("a verdict keeps the topics that were on the page", {
  for (backend in c("memory", "postgres")) {
    store <- local_orientation_backend_store(backend, "reader")
    candidates <- orientation_candidates(store, "reader", limit = 3L)
    entry_ids <- vapply(
      candidates,
      \(candidate) candidate$entry$entry_id,
      character(1)
    )
    for (theme_only in c(FALSE, TRUE)) {
      source <- list(
        reader_id = "reader",
        revision_id = paste0("revision-", theme_only),
        agent_run_id = "missing",
        question = "What should I read?",
        status = "A source and a theme.",
        cards = if (theme_only) {
          list()
        } else {
          list(list(
            document_id = candidates[[1L]]$document$document_id,
            entry_id = entry_ids[[1L]],
            interpretation = "A useful source.",
            why_now = "Useful now",
            evidence = "This story comes with Rill's demo"
          ))
        },
        themes = list(
          list(
            name = "Related reading",
            note = "These sources share a topic.",
            entry_ids = c(entry_ids[[2L]], "gone")
          ),
          list(name = "Gone", note = "No longer visible.", entry_ids = "gone")
        )
      )
      shiny::testServer(verdicts_test_app(store, "reader"), {
        say <- answer_verdict(session)
        show <- \() {
          verdicts$view(with_test_picks(source, candidates), candidates)
        }
        show()
        say(source$revision_id, stories = "yes")
        saved <- \() orientation_verdict(store, "reader", source$revision_id)
        themes <- saved()$snapshot$output$themes
        testthat::expect_length(themes, 1L)
        testthat::expect_identical(themes[[1L]]$entry_ids, entry_ids[[2L]])
        testthat::expect_identical(
          canonical_json(themes[[1L]]$sources[[1L]]),
          canonical_json(feedback_source_metadata(candidates[[2L]]))
        )
        preview <- as.character(feedback_output_ui(saved()$snapshot$output))
        testthat::expect_match(preview, "Related reading", fixed = TRUE)
        testthat::expect_match(preview, "1 unread story", fixed = TRUE)
        testthat::expect_match(
          preview,
          themes[[1L]]$sources[[1L]]$document_id,
          fixed = TRUE
        )
        source$themes[[1L]]$note <- "Changed since."
        show()
        say(source$revision_id, stories = "no")
        testthat::expect_identical(saved()$snapshot$output$themes, themes)
      })
    }
  }
})
