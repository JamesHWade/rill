# Start from the repository root: Rscript scripts/browser/app.R
Sys.unsetenv(c("DATABASE_URL", "OPENAI_API_KEY", "ANTHROPIC_API_KEY"))
Sys.setenv(RILL_IDENTITY_MODE = "local")
# Notes go to a folder that disappears with the fixture, unless a check names one.
if (!nzchar(Sys.getenv("RILL_NOTES_DIR"))) {
  Sys.setenv(RILL_NOTES_DIR = file.path(tempdir(), "Notes"))
}
pkgload::load_all(helpers = FALSE)
config <- rill_config()
stopifnot(config$demo_mode)
config$agent_policy_url <- "https://example.com/data-policy"
# A stand-in answers questions, so no story or question leaves this machine. It
# quotes one of the story's long sentences. A question that starts with
# "Untrusted:" gets the rest of itself back as the answer, citing two long
# passages. "Slowly" gets an answer that takes long enough to stop. "What else"
# gets one that also quotes another story and a web page, and tries to link to
# addresses that nobody has seen.
assignInNamespace(
  "rill_reader_agent",
  function(document, ..., evidence, research = NULL) {
    agent <- new.env()
    agent$get_model <- \() "browser-fixture"
    agent$get_provider <- \() stop("The fixture has no provider.")
    agent$set_turns <- \(turns) NULL
    stopped <- NULL
    agent$interrupt <- function(reason) {
      stopped <<- reason
      TRUE
    }
    agent$last_run <- function() {
      deputy::AgentResult(
        stop_reason = stopped %||% "complete",
        finish_reason = agent$finish_reason %||% "success",
        turns = list(ellmer::AssistantTurn(
          "",
          finish_reason = agent$finish_reason %||% "success"
        )),
        usage = deputy::AgentUsage(requests = 1L),
        run_id = "browser-fixture"
      )
    }
    agent$stream_async <- function(question, stream, run_context) {
      story <- evidence_text(document$markdown)
      if (startsWith(question, "Untrusted:")) {
        long <- substring(story, c(1L, 651L), c(590L, 1240L))
        answer <- paste0(
          sub("^Untrusted:\\s*", "", question),
          "\n\nTwo passages say so. [^1] [^2]\n\nThe answer ends here."
        )
        pieces <- substring(
          answer,
          seq(1L, nchar(answer), 40L),
          seq(40L, nchar(answer) + 39L, 40L)
        )
        chunks <- c(
          lapply(long, \(quote) {
            ellmer::ContentToolResult(evidence$cite(quote))
          }),
          lapply(pieces, ellmer::ContentText),
          list(coro::exhausted())
        )
      } else if (identical(question, "Slowly")) {
        chunks <- c(
          lapply(
            paste0("Part ", seq_len(200L), ". "),
            ellmer::ContentText
          ),
          list(coro::exhausted())
        )
      } else if (identical(question, "What else")) {
        research$search("")
        research$read(2L)
        evidence$open(
          list(
            title = "The harbor plan",
            source_url = "https://harbor.example/plan",
            markdown = "The harbor grid is full until spring."
          ),
          "The harbor grid is full until spring."
        )
        looking <- ellmer::ContentToolRequest(
          "fixture",
          "search_library",
          list(query = "harbor")
        )
        chunks <- c(
          rep(list(looking), 8L),
          list(
            ellmer::ContentToolResult(evidence$cite(c(
              "Shortcuts pause while you type in a field.",
              "The harbor grid is full until spring."
            ))),
            ellmer::ContentText(paste(
              "Another story says so. [^1]\n\n[The plan](https://harbor.example/plan)",
              "agrees. [^2]\n\nBackground:",
              "[more](https://evil.example/1?q=note) (https://evil.example/2)",
              "\"https://evil.example/3\" https&#58;//evil.example/4",
              "https\\://evil.example/5 www.evil.example/6",
              "https://harbor.example/plan\">evil.example/7",
              "[more][e]\n\n[e]: //evil.example/8"
            )),
            coro::exhausted()
          )
        )
      } else if (identical(question, "Cut short")) {
        agent$finish_reason <- "max_tokens"
        chunks <- list(
          ellmer::ContentText("The missing number is"),
          coro::exhausted()
        )
      } else if (identical(question, "Main points")) {
        sentences <- regmatches(story, gregexpr("[A-Z][^.]{60,}[.]", story))[[
          1L
        ]]
        # A passage has to be in the story once.
        sentences <- setdiff(sentences, sentences[duplicated(sentences)])
        picked <- round(seq(1, length(sentences), length.out = 4L))
        cited <- evidence$cite(sentences[picked])
        chunks <- list(
          ellmer::ContentToolResult(cited),
          ellmer::ContentText(paste(
            "The story opens with this. [^4] It ends somewhere else. [^3]",
            "- One point comes from the middle. [^2]\n- So does another. [^1]",
            "My reading: the two halves fit together. [^4]",
            "*Background:* this is known from elsewhere.",
            "Nobody has said what comes next.",
            sep = "\n\n"
          )),
          coro::exhausted()
        )
      } else if (identical(question, "Check the fare")) {
        chunks <- list(
          ellmer::ContentToolResult(evidence$cite(substr(story, 1L, 180L))),
          ellmer::ContentText("The story says the fare is $83009. [^1]"),
          coro::exhausted()
        )
      } else {
        sentences <- regmatches(story, gregexpr("[A-Z][^.]{60,}[.]", story))[[
          1L
        ]]
        cited <- evidence$cite(utils::tail(sentences, 1L))
        chunks <- list(
          ellmer::ContentToolResult(cited),
          ellmer::ContentText("The story says so near its end. [^1]"),
          ellmer::ContentText("\n\nThis answer is a fixture."),
          coro::exhausted()
        )
      }
      function() {
        chunk <- if (is.null(stopped)) chunks[[1L]] else coro::exhausted()
        chunks <<- chunks[-1L]
        promises::promise(\(resolve, reject) {
          later::later(\() resolve(chunk), 0.15)
        })
      }
    }
    agent
  },
  "rill"
)
# Feeds are looked for in a real worker that never touches the network: a "slow"
# site doesn't answer, "example.com" offers two Feeds, and any other has one.
fixture_feed <- function(address) {
  item <- paste0(
    "<item><guid>1</guid><title>A story from the new feed</title>",
    "<link>https://example.com/new-story</link></item>"
  )
  parse_feed_document(
    paste0(
      "<rss version=\"2.0\"><channel><title>Fixture feed</title>",
      item,
      "</channel></rss>"
    ),
    address
  )
}
assignInNamespace(
  "launch_feed_search",
  function(address, directory) {
    found <- if (identical(address, "example.com")) {
      tryCatch(
        discover_feed_url(
          "https://example.com",
          paste0(
            "<link type='application/rss+xml' title='News' href='/news.xml'>",
            "<link type='application/rss+xml' title='Podcast' href='/pod.xml'>"
          )
        ),
        error = \(error) {
          structure(
            list(message = "Several feeds.", call = NULL, feeds = error$feeds),
            class = class(error)
          )
        }
      )
    } else {
      c(fixture_feed(address), list(not_modified = FALSE))
    }
    callr::r_bg(
      function(found, seconds) {
        Sys.sleep(seconds)
        found
      },
      args = list(found, if (grepl("slow", address)) 600 else 1),
      supervise = TRUE
    )
  },
  "rill"
)
# Links that a check saves lead to pages made up here. A name that starts with
# "members" wants a sign-in, and "short" leads to the page that
# "example.com/saved-before" is, after long enough to open the link.
assignInNamespace(
  "launch_sent_link_worker",
  function(url, settings, package_path) {
    host <- link_preview_host(url)
    found <- if (startsWith(host, "members")) {
      sent_link_failure("blocked")
    } else {
      list(
        copy = list(
          url = if (startsWith(host, "short")) {
            "https://example.com/saved-before"
          } else {
            url
          },
          title = "The harbor ledger",
          author = "Ines Vale",
          site = "Sound Archive",
          markdown = paste(
            rep("The ledger records the depth of the water and the wind.", 30),
            collapse = "\n\n"
          ),
          captured_at = link_preview_now(),
          producer = "fixture"
        )
      )
    }
    callr::r_bg(
      function(found, seconds) {
        Sys.sleep(seconds)
        found
      },
      args = list(found, if (startsWith(host, "short")) 5 else 1.5),
      supervise = TRUE
    )
  },
  "rill"
)
shiny::addResourcePath("rill-assets", rill_package_file("app", "www"))
# A Reader who has followed five Feeds for a year and opens one of them.
curation_store <- function(store, reader) {
  ago <- \(days) format(Sys.time() - days * 86400, tz = "UTC", usetz = TRUE)
  titles <- c(
    "Tidewater Notebook",
    "Every Gadget Daily",
    "The Slow Kitchen",
    "Harbor Lights",
    "Old Maps Weekly"
  )
  feeds <- store$memory$feeds[rep(1L, 5L), ]
  feeds$feed_id <- paste0("curation-feed-", 1:5)
  feeds$title <- titles
  feeds$feed_url <- paste0("https://example.com/feed/", 1:5)
  feeds$site_url <- paste0("https://example.com/site/", 1:5)
  feeds$poll_status <- c("ok", "ok", "ok", "ok", "gone")
  store$memory$feeds <- feeds
  subscriptions <- store$memory$subscriptions[rep(1L, 5L), ]
  subscriptions$feed_id <- feeds$feed_id
  subscriptions$subscribed_at <- ago(400)
  store$memory$subscriptions <- subscriptions
  counts <- c(12L, 31L, 6L, 1L, 1L)
  entries <- store$memory$entries[rep(1L, sum(counts)), ]
  entries$entry_id <- paste0("curation-entry-", seq_len(sum(counts)))
  entries$external_id <- entries$entry_id
  entries$feed_id <- rep(feeds$feed_id, counts)
  entries$title <- paste(rep(titles, counts), "issue", sequence(counts))
  entries$url <- paste0("https://example.com/story/", seq_len(sum(counts)))
  days <- sequence(counts) +
    ifelse(entries$feed_id == feeds$feed_id[[4L]], 480, 0)
  entries$published_at <- entries$inserted_at <- vapply(days, ago, "")
  store$memory$entries <- entries
  store$memory$documents <- list()
  store$memory$document_heads <- character()
  for (index in seq_len(12L)) {
    store_mark_opened(store, reader, entries$entry_id[[index]])
  }
  # Every opened story links to one site, and all but a few to another.
  for (index in seq_len(12L)) {
    page <- paste0(
      if (index > 3L) "tidepool" else paste0("once", index),
      ".example/",
      index
    )
    store_save_document(
      store,
      new_rill_document(
        entry_id = entries$entry_id[[index]],
        source_url = entries$url[[index]],
        markdown = paste0(
          "The tide tables come from [the harbor office](https://",
          page,
          "), which prints them [every spring](https://slow-press.example/",
          index,
          ")."
        ),
        acquisition_method = "sample",
        producer = "curation-fixture"
      )
    )
  }
  last <- entries$entry_id[[45L]]
  store_mark_opened(store, reader, last)
  state <- store$memory$state
  store$memory$state$last_opened_at[state$entry_id == last] <- ago(150)
  store
}

stress_store <- function(store) {
  feeds <- store$memory$feeds[rep(1L, 116L), ]
  feeds$feed_id <- paste0("audit-feed-", seq_len(116L))
  feeds$title <- paste(
    "A deliberately long publisher name for layout checks",
    seq_len(116L)
  )
  feeds$feed_url <- paste0("https://example.com/feed/", seq_len(116L))
  store$memory$feeds <- feeds
  subscriptions <- store$memory$subscriptions[rep(1L, 116L), ]
  subscriptions$feed_id <- feeds$feed_id
  store$memory$subscriptions <- subscriptions
  entries <- store$memory$entries[rep(1L, 150L), ]
  entries$entry_id <- paste0("audit-entry-", seq_len(150L))
  entries$external_id <- entries$entry_id
  entries$feed_id <- rep(feeds$feed_id, length.out = 150L)
  entries$url <- paste0("https://example.com/article/", seq_len(150L))
  entries$title <- paste(
    "A long article title about keeping source material readable on a small screen",
    seq_len(150L)
  )
  store$memory$entries <- entries
  store$memory$documents <- list()
  store$memory$document_heads <- character()
  markdown <- paste(
    sprintf(
      "A paragraph of synthetic source text for scrolling, reading, and layout checks. Example %d uses no private production material.",
      seq_len(80L)
    ),
    collapse = "\n\n"
  )
  markdown <- paste0(
    markdown,
    "\n\n```text\n",
    paste(rep("long_code_value_", 30L), collapse = ""),
    "\n```\n"
  )
  for (index in seq_len(150L)) {
    store_save_document(
      store,
      new_rill_document(
        entry_id = entries$entry_id[[index]],
        source_url = entries$url[[index]],
        markdown = markdown,
        acquisition_method = "sample",
        producer = "browser-fixture",
        title = entries$title[[index]],
        site = "Synthetic publisher"
      )
    )
  }
  store
}

# A story to highlight, in a store that outlives the session, so a page can load
# again. `?highlights=` names the store. With `highlighted=yes`, it starts with
# highlights in that story and two others.
highlight_stores <- new.env()
verdict_stores <- new.env()
highlight_story_markdown <- c(
  "The *Maren* has crossed the sound every winter since 1931. Nobody aboard minds when the ferry is late.",
  "Before the **morning crossing**, Ines Vale writes the depth of the water in a [ledger](https://example.com/ledger) that her grandfather began. The numbers are for the harbor office, but the margins are hers.",
  "## What the margins say",
  "- Fog until nine, and one passenger asleep.\n- Three crates of pears for the school.\n- Nobody aboard minds when the ferry is late.",
  "The harbor office wanted the ledger scanned. Vale said they could have a copy when the sound froze over, which it last did in 1963.",
  sprintf(
    "On crossing %d she counted the gulls and wrote down the wind. It was a quiet day, and the tea was still warm on the far side.",
    seq_len(14L)
  )
)
highlight_store <- function(name, highlighted = FALSE) {
  if (is.null(highlight_stores[[name]])) {
    store <- rill_store(config)
    add_highlight_story(
      store,
      "highlight-story",
      "The ferry's other logbook",
      highlight_story_markdown
    )
    if (highlighted) {
      add_test_highlights(store)
    }
    highlight_stores[[name]] <- store
  }
  highlight_stores[[name]]
}
add_highlight_story <- function(store, id, title, paragraphs, author = "") {
  entry <- store$memory$entries[1L, ]
  entry$entry_id <- entry$external_id <- id
  entry$title <- title
  entry$author <- author
  entry$url <- entry$canonical_url <- paste0("https://example.com/", id)
  entry$published_at <- format(Sys.time(), tz = "UTC", usetz = TRUE)
  store_upsert_entries(store, entry)
  save_highlight_story(store, paragraphs, id, title)
}
add_test_highlights <- function(store) {
  cards <- c(
    "My version is reliable, and it is a little bit dead.",
    "It works on the flour I had that week, in the kitchen I had that year.",
    "Hers still worked. She wrote *flour until it feels right*.",
    "On the dumpling card I crossed out the weight and left the rest."
  )
  dials <- c(
    "Autopilot is a conversation, and most crews hear one side of it.",
    "A prediction costs four seconds. A surprise costs the rest of the flight."
  )
  add_highlight_story(
    store,
    "highlight-cards",
    "What the recipe cards left out",
    cards,
    "Nadia Ferrow"
  )
  add_highlight_story(store, "highlight-dials", "Say what it does next", dials)
  mark <- function(id, passage, days, note = NULL) {
    document <- store_get_document(store, config$actor_id, id)
    highlight_save(
      store,
      config$actor_id,
      digest::digest(c(id, passage)),
      document$document_id,
      passage,
      note = note,
      now = Sys.time() - days * 86400
    )
  }
  for (crossing in 1:14) {
    mark("highlight-story", sprintf("On crossing %d she", crossing), 40)
  }
  mark(
    "highlight-story",
    "writes the depth of the water in a ledger",
    40,
    "The margins are the *real* record.\n<b>Not</b> the numbers."
  )
  mark("highlight-dials", "A prediction costs four seconds.", 3)
  mark(
    "highlight-cards",
    "It works on the flour I had that week",
    0,
    "Same with my scripts. They work on the data I had that week."
  )
  mark("highlight-cards", "I crossed out the weight and left the rest.", 0)
}
save_highlight_story <- function(
  store,
  paragraphs,
  id = "highlight-story",
  title = "The ferry's other logbook"
) {
  store_save_document(
    store,
    new_rill_document(
      entry_id = id,
      source_url = paste0("https://example.com/", id),
      markdown = paste(paragraphs, collapse = "\n\n"),
      title = title,
      acquisition_method = "sample",
      producer = "highlight-fixture"
    )
  )
}
# `audit_highlights` says "down" to refuse every change, as a database that has
# gone away does.
# `audit_verdict` says "down" to refuse what the Reader says about an
# Orientation, "next" to bring in other picks, "waiting" to have them wait behind
# these, "nothing" for none, and "again" to draw the same ones again.
for (change in c("feedback_write", "feedback_withdraw")) {
  local({
    save_feedback <- getFromNamespace(change, "rill")
    assignInNamespace(
      change,
      function(store, ...) {
        if (isTRUE(store$memory$feedback_down)) {
          stop("The fixture's database is down.")
        }
        save_feedback(store, ...)
      },
      "rill"
    )
  })
}
# The next Orientation, from a run that was given what the Reader said.
next_orientation <- function(store, picks = TRUE, waiting = FALSE) {
  reader <- config$actor_id
  orientation <- store$memory$sample_orientation %||%
    store_get_orientation(store, reader)
  store$memory$sample_orientation <- orientation
  id <- length(store$memory$agent_runs) + 1L
  orientation$dismissals <- list()
  orientation$agent_run_id <- paste0("next-run-", id)
  orientation$revision_id <- paste0("next-revision-", id)
  orientation$question <- "What should a new reader try next?"
  if (picks) {
    orientation$cards <- rev(orientation$cards)
  } else {
    orientation$cards <- orientation$themes <- list()
    orientation$status <- "Rill checked 6 unread stories and none needs you now."
  }
  run <- sample_rill_orientation_run(orientation)
  run$requested_at <- Sys.time()
  run$pinned_inputs$reader_ratings <- I(
    orientation_steering(store, reader)$ratings %||% character()
  )
  store$memory$agent_runs[[run$run_id]] <- run
  if (waiting) {
    current <- store_get_orientation(store, reader)
    current$waiting <- orientation
    orientation <- current
  }
  store_save_orientation(store, orientation)
}
change_highlights <- store_change_highlights
assignInNamespace(
  "store_change_highlights",
  function(store, ...) {
    if (isTRUE(store$memory$highlights_down)) {
      stop("The fixture's database is down.")
    }
    change_highlights(store, ...)
  },
  "rill"
)

app <- shiny::shinyApp(
  ui = function(request) {
    query <- shiny::parseQueryString(request$QUERY_STRING %||% "")
    if (startsWith(query$highlights %||% "", "notes-")) {
      withr::local_envvar(c(
        RILL_NOTES_BASE_URL = "https://notes.example.test/",
        RILL_NOTES_VAULT = "Example notes"
      ))
    }
    rill_ui(config)
  },
  server = function(input, output, session) {
    query <- shiny::parseQueryString(
      shiny::isolate(session$clientData$url_search) %||% ""
    )
    if (isTRUE(query$delay %in% c("3", "17"))) {
      Sys.sleep(as.numeric(query$delay))
    }
    if (isTRUE(query$access %in% c("pending", "denied"))) {
      identity_show_denied_modal(config, query$access)
      return(invisible(NULL))
    }
    # `?verdict=<name>` keeps what the Reader said between page loads.
    store <- if (!is.null(query$highlights)) {
      highlight_store(query$highlights, identical(query$highlighted, "yes"))
    } else if (!is.null(query$verdict)) {
      verdict_stores[[query$verdict]] <- verdict_stores[[query$verdict]] %||%
        rill_store(config)
    } else {
      rill_store(config)
    }
    if (!identical(query$questions, "ask")) {
      set_questions_enabled(store, config$actor_id, TRUE, config)
    }
    if (identical(query$orientation, "themes-only")) {
      orientation <- store_get_orientation(store, config$actor_id)
      orientation$cards <- list()
      store$memory$orientations[[config$actor_id]] <- orientation
    }
    if (identical(query$feedback, "fixture")) {
      for (reader_id in c(config$actor_id, "feedback-other-reader")) {
        store_ensure_reader(store, reader_id)
        run <- store_start_agent_run(
          store,
          reader_id,
          "question",
          "feedback-fixture",
          pinned_inputs = list(
            question = "Explain the source boundary.",
            model = "fixture-model",
            policy_version = "fixture-policy",
            document_id = if (
              isTRUE(
                query$resume %in%
                  c(
                    "1",
                    "unsubscribed",
                    "failed",
                    "cancelled",
                    "orientation"
                  )
              ) &&
                identical(reader_id, config$actor_id)
            ) {
              names(store$memory$documents)[[1L]]
            }
          ),
          worker_id = "fixture-worker"
        )
        store_claim_agent_run(
          store,
          reader_id,
          run$run_id,
          "fixture-worker",
          lease_expires_at = Sys.time() + 120
        )
        response <- if (identical(reader_id, config$actor_id)) {
          paste(
            "\n\n## Source boundary",
            "Interpretation: keep source material separate from generated explanation.",
            "**Source evidence** remains separate from this explanation.",
            paste(
              rep(
                "A retained paragraph for checking long answer review.",
                40L
              ),
              collapse = "\n\n"
            ),
            strrep("unbroken", 40L),
            '<a id="feedback_withdraw" class="action-button" href="#">Inspect source</a>',

            sep = "\n\n"
          )
        } else {
          "PRIVATE_OTHER_READER_OUTPUT"
        }
        run <- store_finish_agent_run(
          store,
          reader_id,
          run$run_id,
          "fixture-worker",
          "completed",
          response_text = response,
          finished_at = Sys.time() - 3
        )
        if (!identical(reader_id, config$actor_id)) {
          feedback_save(
            store,
            reader_id,
            feedback_target(store, reader_id, "question", run),
            "helpful"
          )
        }
      }
      if (identical(query$resume, "unsubscribed")) {
        document <- store$memory$documents[[1L]]
        entry <- store_get_entry(store, config$actor_id, document$entry_id)
        store_unsubscribe_feed(store, config$actor_id, entry$feed_id)
      }
      if (isTRUE(query$resume %in% c("failed", "cancelled", "orientation"))) {
        run <- store_start_agent_run(
          store,
          config$actor_id,
          if (identical(query$resume, "orientation")) {
            "orientation"
          } else {
            "question"
          },
          paste0("newer-", query$resume),
          pinned_inputs = list(),
          requested_at = Sys.time() + 1
        )
        if (!identical(query$resume, "orientation")) {
          store_claim_agent_run(
            store,
            config$actor_id,
            run$run_id,
            "fixture-worker",
            lease_expires_at = Sys.time() + 120
          )
          if (identical(query$resume, "cancelled")) {
            store_request_agent_run_cancel(store, config$actor_id, run$run_id)
          }
          store_finish_agent_run(
            store,
            config$actor_id,
            run$run_id,
            "fixture-worker",
            query$resume
          )
        }
      }
    }
    if (
      grepl(
        "stress",
        shiny::isolate(session$clientData$url_search) %||% "",
        fixed = TRUE
      )
    ) {
      store <- stress_store(store)
    }
    if (identical(query$stress, "management")) {
      reader <- config$actor_id
      feeds <- store$memory$feeds
      feeds$poll_status[115:116] <- c("failed", "gone")
      store$memory$feeds <- feeds
      store$memory$subscriptions$display_title[115L] <- "Zinnia field notes"
      groups <- store_list_groups(store, reader)
      store_update_group_memberships(
        store,
        reader,
        feeds$feed_id[115L],
        groups$group_id[1:2]
      )
      store_unsubscribe_feed(store, reader, feeds$feed_id[114L])
    }
    # Outside the demo, the newsletter offers itself or shows saved issues.
    if (!is.null(query$newsletter)) {
      config$demo_mode <- FALSE
    }
    if (identical(query$newsletter, "issues")) {
      set_newsletter_enabled(store, config$actor_id, TRUE, config)
      issue <- sample_newsletter_issue(store, config$actor_id)
      issue$written_at <- Sys.time()
      issue$opened_at <- NULL
      older <- utils::modifyList(
        issue,
        list(
          issue_id = "older-issue",
          title = "The week before",
          style = "collison",
          written_at = issue$written_at - 7 * 86400
        )
      )
      store_save_newsletter_issue(store, older)
      store_save_newsletter_issue(store, issue)
      # The first story has changed since.
      read <- store_get_document(
        store,
        config$actor_id,
        issue$sources[[1L]]$entry_id
      )
      store_save_document(
        store,
        new_rill_document(
          entry_id = read$entry_id,
          source_url = read$source_url,
          markdown = paste0(read$markdown, "\n\nCorrected on Monday."),
          title = read$title,
          acquisition_method = "sample",
          producer = "browser-fixture"
        )
      )
    }
    if (identical(query$curation, "fixture")) {
      curation_store(store, config$actor_id)
    }
    if (identical(query$timeline, "fixture")) {
      store$memory$entries$preview_image_url[[
        1L
      ]] <- "https://example.org/timeline-river.png"
      store$memory$entries$preview_image_alt[[
        1L
      ]] <- "River through a wooded valley"
      store$memory$entries$preview_image_url[[
        3L
      ]] <- "https://example.org/missing-image.png"
      store$memory$entries$title[[1L]] <- "Small rivers, large consequences"
      store$memory$entries$summary[[
        1L
      ]] <- "What changes when we follow a river from its headwaters? A field notebook about water, woodland, and the places they connect."
    }
    shiny::observeEvent(input$audit_error, {
      shiny::showNotification(
        "The test request failed. Please try again.",
        type = "error",
        duration = NULL
      )
    })
    shiny::observeEvent(input$audit_disconnect, session$close())
    shiny::observeEvent(input$audit_remove, {
      kept <- store$memory$entries$entry_id != input$audit_remove
      store$memory$entries <- store$memory$entries[kept, ]
    })
    shiny::observeEvent(input$audit_highlights, {
      store$memory$highlights_down <- identical(input$audit_highlights, "down")
      if (identical(input$audit_highlights, "changed")) {
        save_highlight_story(
          store,
          c("A correction runs below.", highlight_story_markdown[-2L])
        )
      }
    })
    shiny::observeEvent(input$audit_verdict, {
      store$memory$feedback_down <- identical(input$audit_verdict, "down")
      if (input$audit_verdict %in% c("next", "waiting", "nothing")) {
        next_orientation(
          store,
          picks = !identical(input$audit_verdict, "nothing"),
          waiting = identical(input$audit_verdict, "waiting")
        )
      }
      if (identical(input$audit_verdict, "again")) {
        # Rill draws them again when a topic loses its stories.
        orientation <- store_get_orientation(store, config$actor_id)
        orientation$themes <- list()
        store_save_orientation(store, orientation)
      }
    })
    # Plain text that reaches the chat without answer_markdown().
    shiny::observeEvent(input$audit_chat_text, {
      reader_chat_say(session, input$audit_chat_text)
    })
    shiny::observeEvent(input$audit_chat_stream, {
      text <- input$audit_chat_stream
      answer <- reader_chat_stream(session)
      grow <- function(end) {
        answer$update(substr(text, 1L, end))
        if (end < nchar(text)) {
          later::later(\() grow(end + 25L), 0.05)
        } else {
          answer$close()
        }
      }
      grow(25L)
    })
    session$onSessionEnded(function() rill_store_close(store))
    preview_fetch <- if (identical(query$timeline, "fixture")) {
      function(url, session) {
        image <- if (identical(url, "https://example.org/timeline-river.png")) {
          list(
            content = readBin(
              "scripts/browser/fixtures/timeline-river.png",
              "raw",
              n = 4 * 1024^2
            ),
            type = "image/png"
          )
        } else {
          NULL
        }
        promises::promise_resolve(image)
      }
    } else {
      queue_preview_fetch_async
    }
    rill_server(config, store, preview_fetch = preview_fetch)(
      input,
      output,
      session
    )
    if (identical(query$agent, "fixture")) {
      live <- new.env(parent = emptyenv())
      live$run <- list(status = "running")
      live$steps <- c(
        "Searching your Library\u2026",
        "Reading \u201cTides\u201d\u2026"
      )
      live$activity <- live$steps[[2L]]
      shiny::observeEvent(input$audit_agent_progress, {
        answer <- reader_chat_stream(session)
        answer$update(answer_progress(live))
        shiny::observeEvent(input$audit_agent_stream, once = TRUE, {
          answer$update(
            "Interpretation: This is a synthetic response for browser validation."
          )
          answer$close()
        })
      })
      shiny::observeEvent(input$audit_agent_outcome, {
        reader_chat_say(
          session,
          answer_outcome(list(status = input$audit_agent_outcome), alone = TRUE)
        )
      })
    }
  }
)
shiny::runApp(
  app,
  host = "127.0.0.1",
  port = as.integer(Sys.getenv("RILL_BROWSER_PORT", "3876")),
  launch.browser = FALSE
)
