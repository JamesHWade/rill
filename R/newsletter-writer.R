# Writing one issue. An agent picks stories by title, a second writes from
# their full text, code checks the draft, and a third edits it with a fresh eye.
# None of them has a tool. All of them belong to one Agent Run.

newsletter_wall_time_seconds <- function() {
  15 * 60
}

newsletter_usage_limits <- function(priced = TRUE) {
  deputy::UsageLimits(
    max_requests = 2L,
    max_total_tokens = 150000L,
    max_output_tokens = 16000L,
    max_cost_usd = if (priced) 2
  )
}

newsletter_agent <- function(
  step,
  system_prompt,
  reader_id,
  session_id,
  model = rill_default_agent_model(),
  base_url = "",
  chat = NULL
) {
  if (is.null(chat)) {
    chat <- rill_agent_chat(
      model,
      base_url = base_url,
      reasoning_effort = if (step == "pick") "medium" else "high"
    )
  }
  deputy::Agent$new(
    chat = chat,
    tools = list(),
    system_prompt = system_prompt,
    permissions = rill_agent_permissions(),
    usage_limits = newsletter_usage_limits(rill_agent_model_priced(chat)),
    context_policy = rill_agent_context_policy(),
    session_id = session_id,
    agent_id = paste0("rill-newsletter-", step),
    agent_name = "Rill newsletter",
    run_context = list(
      product = "rill",
      reader_id = reader_id,
      run_kind = "newsletter",
      step = step
    )
  )
}

# Prompts ---------------------------------------------------------------------

newsletter_brief <- function(name) {
  path <- rill_package_file("newsletter", paste0(name, ".md"))
  paste(readLines(path, encoding = "UTF-8"), collapse = "\n")
}

newsletter_pick_prompt <- function(
  stories,
  form,
  steering = NULL,
  highlights = list(),
  reading_focus = NULL
) {
  titles <- vapply(stories, \(story) substr(story$title, 1L, 200L), "")
  sites <- vapply(stories, `[[`, "", "site")
  words <- vapply(stories, \(story) as.numeric(story$words), numeric(1))
  paste0(
    "<titles>\n",
    paste0(
      seq_along(stories),
      ". ",
      titles,
      " (",
      sites,
      ", ",
      format(words, big.mark = ",", trim = TRUE),
      " words)",
      collapse = "\n"
    ),
    "\n</titles>\n\n",
    paste(
      c(
        form,
        newsletter_steering_prompt(steering),
        newsletter_highlights_prompt(highlights, "pick"),
        question_guidance(reading_focus)
      ),
      collapse = "\n\n"
    )
  )
}

newsletter_picks <- function(reply, count, limit = 14L) {
  numbers <- regmatches(reply, gregexpr("[0-9]+", reply))[[1L]]
  numbers <- unique(suppressWarnings(as.integer(numbers)))
  utils::head(numbers[numbers %in% seq_len(count)], limit)
}

newsletter_text_max_bytes <- function() {
  180000L
}

# The text of the chosen stories, best first. An address in a link costs as much
# as a sentence and says nothing.
newsletter_sources <- function(store, reader_id, stories) {
  documents <- store_list_documents(
    store,
    reader_id,
    entry_ids = vapply(stories, `[[`, "", "entry_id"),
    include_text = TRUE
  )
  left <- newsletter_text_max_bytes()
  sources <- list()
  for (story in stories) {
    # The copy may be newer than the one its title was listed with.
    document <- documents[[story$entry_id]]
    story$document_id <- document$document_id
    markdown <- document$markdown %||% ""
    markdown <- gsub("!\\[[^]]*\\]\\([^)]*\\)", "", markdown)
    markdown <- gsub("\\[([^][]+)\\]\\([^()]*\\)", "\\1", markdown)
    supplied <- rill_agent_document_text(markdown, min(left, 30000L))$text
    if (left < 2000L || !nzchar(trimws(supplied))) {
      next
    }
    left <- left - nchar(supplied, type = "bytes")
    id <- paste0("S", length(sources) + 1L)
    sources[[id]] <- c(
      list(id = id),
      story,
      list(markdown = supplied, text = evidence_text(supplied))
    )
  }
  sources
}

# A tag that the stories can't know can't be closed by one of them.
newsletter_sources_prompt <- function(sources, run_id) {
  tag <- paste0("story_", substr(rill_id("newsletter-tag", run_id), 1L, 12L))
  paste(
    vapply(
      sources,
      function(source) {
        paste0(
          "<",
          tag,
          ' id="',
          source$id,
          '">\nTitle: ',
          source$title,
          "\nSite: ",
          source$site,
          "\n\n",
          source$markdown,
          "\n</",
          tag,
          ">"
        )
      },
      ""
    ),
    collapse = "\n\n"
  )
}

newsletter_edit_prompt <- function(sources, brief, draft, check) {
  problems <- c(check$errors, check$warnings)
  paste0(
    sources,
    "\n\n<brief>\n",
    brief,
    "\n</brief>\n\n<draft>\n",
    draft,
    "\n</draft>",
    if (length(problems)) {
      paste0(
        "\n\nA program found these problems:\n",
        paste0("- ", problems, collapse = "\n")
      )
    }
  )
}

# Why the model says there's nothing worth sending, or NULL.
newsletter_skip_reason <- function(reply) {
  found <- regmatches(reply, regexec("^\\W*SKIP\\b:?(.*)", reply))[[1L]]
  if (length(found)) {
    reason <- newsletter_label(gsub("[`*_]", "", found[[2L]]))
    if (nzchar(reason)) reason else newsletter_nothing_stood_out()
  }
}

newsletter_nothing_stood_out <- function() {
  "None of this week's stories stood out."
}

# Run -------------------------------------------------------------------------

newsletter_stop_error <- function(reason) {
  structure(
    class = c("rill_newsletter_stopped", "error", "condition"),
    list(message = "The newsletter stopped.", call = NULL, reason = reason)
  )
}

newsletter_failure_message <- function(run) {
  reason <- run$terminal_reason %||% ""
  explanation <- if (identical(reason, "checks_failed")) {
    paste(
      "The draft had a quotation or link that Rill couldn't match to the",
      "stories, or it repeated one of your notes, so it wasn't published."
    )
  } else {
    agent_run_explanation(run)
  }
  paste("Rill couldn't finish the newsletter.", explanation)
}

newsletter_failure_reason <- function(error) {
  if (inherits(error, "rill_newsletter_stopped")) {
    error$reason
  } else {
    paste0("agent_error:", class(error)[[1L]])
  }
}

# What the agents of one run used together. A price that one of them lacks is
# unknown for the whole.
newsletter_usage <- function(results) {
  usage <- lapply(results, agent_result_usage)
  counts <- c("requests", "input_tokens", "output_tokens", "cached_tokens")
  counts <- c(counts, "total_tokens", "cost_usd")
  fields <- lapply(counts, function(field) {
    values <- lapply(usage, `[[`, field)
    if (length(values) && all(lengths(values) == 1L)) sum(unlist(values))
  })
  Filter(Negate(is.null), stats::setNames(fields, counts))
}

# Write the next issue. The `status` of the result is "busy" when Rill is
# already writing one, "quiet" when too little came in, or "running". Then
# `live` follows the run, and `promise` resolves once it ends, with the `run`,
# the `issue` if there is one, and the `error` if it failed.
write_newsletter_async <- function(
  store,
  reader_id,
  worker_id,
  destination_check,
  model = rill_default_agent_model(),
  base_url = "",
  agent_factory = newsletter_agent,
  run_records = NULL,
  now = Sys.time()
) {
  if (!is.null(live_agent_run(store, reader_id, "newsletter"))) {
    return(list(status = "busy"))
  }
  destination <- assert_newsletter_destination(destination_check())
  issues <- store_list_newsletter_issues(store, reader_id)
  covers_from <- newsletter_covers_from(issues, now)
  stories <- newsletter_stories(store, reader_id, covers_from)
  rated <- newsletter_ratings(store, reader_id)
  style <- newsletter_next_style(issues, newsletter_style_ratings(rated))
  steering <- newsletter_steering(rated, now)
  highlights <- newsletter_highlights(store, reader_id, covers_from)
  focus <- question_for(store, reader_id, "newsletter", destination)
  notes <- c(lapply(highlights, `[[`, "note"), as.list(focus$question))
  issue <- list(
    reader_id = reader_id,
    issue_id = NULL,
    style = style,
    story_count = length(stories),
    model = model,
    covers_from = covers_from,
    covers_to = now,
    written_at = now
  )
  if (length(stories) < newsletter_minimum_stories()) {
    issue$issue_id <- rill_id("newsletter-quiet", reader_id, now)
    issue$skipped <- "Too little came in this week to write about."
    store_save_newsletter_issue(store, issue)
    return(list(status = "quiet", issue = issue))
  }

  run <- tryCatch(
    store_begin_agent_run(
      store,
      reader_id = reader_id,
      kind = "newsletter",
      request_key = rill_id(
        "newsletter-request",
        worker_id,
        format(now, "%Y-%m-%d %H:%M:%OS6", tz = "UTC")
      ),
      pinned_inputs = list(
        style = style,
        covers_from = format(covers_from, tz = "UTC", usetz = TRUE),
        story_count = length(stories),
        reader_ratings = I(steering$ratings %||% character()),
        reader_highlights = I(vapply(highlights, `[[`, "", "highlight_id")),
        reading_question_id = focus$question_id,
        model = model,
        data_destination = destination$label,
        data_destination_id = destination$id,
        policy_version = "newsletter-v2"
      ),
      worker_id = worker_id,
      wall_time_seconds = newsletter_wall_time_seconds()
    ),
    rill_agent_run_conflict = \(error) NULL
  )
  if (is.null(run)) {
    return(list(status = "busy"))
  }
  issue$issue_id <- run$run_id

  agents <- list()
  results <- list()
  live <- supervise_agent_run(
    store,
    run,
    interrupt = function(reason) {
      length(agents) > 0L &&
        isTRUE(agents[[length(agents)]]$interrupt(reason))
    },
    wall_time_seconds = newsletter_wall_time_seconds()
  )
  keep_run_record(
    live,
    list(get_turns = function(...) {
      unlist(lapply(agents, \(agent) agent$get_turns(...)), recursive = FALSE)
    }),
    run_records
  )

  # One agent, one question. Its promise resolves with the reply.
  ask <- function(step, system_prompt, prompt) {
    if (live$ended() || live$cancelled()) {
      stop(newsletter_stop_error("cancelled"))
    }
    # The page says what Rill is doing.
    live$say(step)
    # The Reader can change their mind, or lose access, between one step and the
    # next.
    assert_newsletter_destination(destination_check(), destination$id)
    if (!identical(store_resolve_reader(store, reader_id)$status, "active")) {
      stop(newsletter_stop_error("reader_inactive"))
    }
    agent <- tryCatch(
      agent_factory(
        step = step,
        system_prompt = system_prompt,
        reader_id = reader_id,
        session_id = worker_id,
        model = model,
        base_url = base_url
      ),
      error = function(error) {
        stop(newsletter_stop_error(
          paste0("setup_error:", class(error)[[1L]])
        ))
      }
    )
    agents[[length(agents) + 1L]] <<- agent
    promises::then(
      agent$run_async(
        prompt,
        run_context = list(rill_agent_run_id = run$run_id)
      ),
      function(result) {
        results[[length(results) + 1L]] <<- result
        reason <- agent_result_reason(result) %||% "no_result"
        reply <- trimws(result$response %||% "")
        if (!identical(reason, "complete")) {
          stop(newsletter_stop_error(reason))
        }
        if (!nzchar(reply)) {
          stop(newsletter_stop_error("empty_answer"))
        }
        reply
      }
    )
  }

  form <- newsletter_brief(style)
  house <- newsletter_brief("house")
  sources <- NULL
  supplied <- NULL
  edit <- function(draft, again) {
    promises::then(
      ask(
        "edit",
        newsletter_brief("edit"),
        newsletter_edit_prompt(
          supplied,
          paste0(house, "\n\n", form),
          draft,
          newsletter_check(draft, sources, notes)
        )
      ),
      function(text) {
        if (!is.null(newsletter_skip_reason(text))) {
          return(text)
        }
        if (!length(newsletter_check(text, sources, notes)$errors)) {
          return(text)
        }
        if (!again) {
          stop(newsletter_stop_error("checks_failed"))
        }
        edit(text, again = FALSE)
      }
    )
  }
  write <- function(reply) {
    picks <- newsletter_picks(reply, length(stories))
    skipped <- newsletter_skip_reason(reply)
    if (!is.null(skipped)) {
      return(reply)
    }
    sources <<- newsletter_sources(store, reader_id, stories[picks])
    if (!length(sources)) {
      stop(newsletter_stop_error("no_stories_picked"))
    }
    supplied <<- newsletter_sources_prompt(sources, run$run_id)
    promises::then(
      ask(
        "write",
        house,
        paste(
          c(supplied, newsletter_highlights_prompt(highlights, "write"), form),
          collapse = "\n\n"
        )
      ),
      function(draft) {
        if (is.null(newsletter_skip_reason(draft))) {
          edit(draft, again = TRUE)
        } else {
          draft
        }
      }
    )
  }
  publish <- function(text) {
    if (live$ended() || live$cancelled()) {
      stop(newsletter_stop_error("cancelled"))
    }
    issue$written_at <- Sys.time()
    issue$model <- rill_agent_runtime_identity(
      agents[[length(agents)]],
      model
    )$model
    issue$skipped <- newsletter_skip_reason(text)
    # The reason is shown on the page, so the notes stay out of it, too.
    if (
      !is.null(issue$skipped) &&
        !is.null(newsletter_note_problems(issue$skipped, stories, notes))
    ) {
      issue$skipped <- newsletter_nothing_stood_out()
    }
    if (is.null(issue$skipped)) {
      issue[c("title", "body")] <- newsletter_parts(text)
      issue$sources <- newsletter_cited_sources(text, sources)
    }
    ended <- store_complete_newsletter_run(
      store,
      issue,
      worker_id = worker_id,
      usage = newsletter_usage(results),
      terminal_reason = if (is.null(issue$skipped)) "complete" else "skipped"
    )
    list(run = ended, issue = issue)
  }

  promise <- promises::promise(function(resolve, reject) {
    published <- NULL
    live$watch(on_change = function(run) {
      if (agent_run_ended(run)) {
        resolve(list(run = run, issue = published$issue, error = live$error))
      }
    })
    # The page shows that Rill is on it before the provider holds up R.
    ready <- promises::promise(\(resolve, reject) later::later(\() resolve(1)))
    ready |>
      promises::then(\(value) {
        ask(
          "pick",
          newsletter_brief("pick"),
          newsletter_pick_prompt(
            stories,
            form,
            steering,
            highlights,
            reading_focus = recheck_question(
              store,
              reader_id,
              "newsletter",
              destination,
              focus
            )
          )
        )
      }) |>
      promises::then(write) |>
      promises::then(publish) |>
      promises::then(
        onFulfilled = function(result) {
          published <<- result
          live$settle(\() result$run)
          NULL
        },
        onRejected = function(error) {
          if (!live$ended()) {
            live$error <- error
            live$finish(
              newsletter_failure_reason(error),
              finished = FALSE,
              usage = newsletter_usage(results)
            )
          }
          NULL
        }
      )
  })
  list(status = "running", run = run, live = live, promise = promise)
}

newsletter_minimum_stories <- function() {
  5L
}

# The stories an issue links to, in the order it first does.
newsletter_cited_sources <- function(text, sources) {
  cited <- intersect(newsletter_link_targets(text), names(sources))
  unname(lapply(sources[cited], function(source) {
    source[c("id", "entry_id", "document_id", "title", "site", "url")]
  }))
}
