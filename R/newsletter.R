# The newsletter: one issue a week about what came in, written by an agent in
# the manner of a writer the Reader likes. An issue is Rill's own writing, never
# a source, so it is kept apart from the Library. See ADR 0017.

# In the order Rill first tries them. After that, they take turns.
newsletter_styles <- function() {
  c(
    levine = "Matt Levine",
    cowen = "Tyler Cowen",
    hankgreen = "Hank Green",
    collison = "Patrick Collison",
    johngreen = "John Green",
    thompson = "Ben Thompson"
  )
}

# The writer who has waited longest comes next. Waiting counts double for one the
# Reader wants more of, and half for one they want less of. `ratings` has the
# latest rating of each, by style.
newsletter_next_style <- function(issues, ratings = character()) {
  styles <- names(newsletter_styles())
  used <- vapply(issues, `[[`, "", "style")
  # Issues come newest first. A writer who hasn't had a turn has waited at least
  # a full round.
  waited <- match(
    styles,
    used,
    nomatch = max(length(used) + 1L, length(styles))
  )
  rating <- unname(ratings[styles])
  waited <- waited *
    ifelse(rating %in% "helpful", 2, ifelse(rating %in% "not_helpful", 0.5, 1))
  first <- which(waited == max(waited))
  liked <- first[rating[first] %in% "helpful"]
  styles[[c(liked, first)[[1L]]]]
}

# Consent ---------------------------------------------------------------------

# Whether Rill may write a newsletter for this Reader: "on", "off",
# "unconfirmed" before they agree to this exact provider, "unconfigured" when a
# setting is missing, or "unavailable" in the demo. It sends stories without
# being asked, so even a model inside the installation waits for a yes.
newsletter_destination_state <- function(store, reader_id, config) {
  destination <- rill_agent_data_destination_details(
    config$agent_model,
    base_url = config$agent_base_url %||% "",
    policy_url = config$agent_policy_url %||% ""
  )
  record <- data_destination_record(store, reader_id, "newsletter")
  missing <- data_destination_missing_setting(destination)
  list(
    destination = destination,
    missing = missing,
    status = if (isTRUE(config$demo_mode)) {
      "unavailable"
    } else if (!is.null(missing)) {
      "unconfigured"
    } else if (is.null(record)) {
      "unconfirmed"
    } else if (!isTRUE(record$enabled)) {
      "off"
    } else if (!identical(record$destination_id, destination$id)) {
      "unconfirmed"
    } else {
      "on"
    }
  )
}

assert_newsletter_destination <- function(state, destination_id = NULL) {
  if (
    !identical(state$status, "on") ||
      !(is.null(destination_id) ||
        identical(state$destination$id, destination_id))
  ) {
    cli::cli_abort(
      "The newsletter is off, or its model provider changed.",
      class = "rill_newsletter_destination_disabled"
    )
  }
  state$destination
}

set_newsletter_enabled <- function(store, reader_id, enabled, config) {
  state <- newsletter_destination_state(store, reader_id, config)
  if (enabled && identical(state$status, "unavailable")) {
    cli::cli_abort(
      "The demo doesn't write newsletters.",
      class = "rill_newsletter_unavailable"
    )
  }
  if (enabled && !is.null(state$missing)) {
    cli::cli_abort(
      "Set {.envvar {state$missing}} before turning on the newsletter.",
      class = "rill_newsletter_unconfigured"
    )
  }
  save_destination_choice(
    store,
    reader_id,
    "newsletter",
    enabled,
    state$destination
  )
  newsletter_destination_state(store, reader_id, config)
}

# Schedule --------------------------------------------------------------------

# A new edition is due on Sunday at 5 in the morning where the Reader is, but
# never within three days of the last one.
newsletter_next_edition <- function(written_at, timezone = Sys.timezone()) {
  earliest <- as.POSIXlt(written_at + 3 * 86400, tz = timezone)
  edition <- function(day) as.POSIXct(paste(day, "05:00:00"), tz = timezone)
  sunday <- as.Date(earliest) + (7 - earliest$wday) %% 7
  if (edition(sunday) < as.POSIXct(earliest)) {
    sunday <- sunday + 7
  }
  edition(sunday)
}

# When Rill should next write without being asked. A run that failed is tried
# again later the same day.
newsletter_due_at <- function(store, reader_id, timezone = Sys.timezone()) {
  latest <- store_list_newsletter_issues(store, reader_id, limit = 1L)
  due <- if (length(latest)) {
    newsletter_next_edition(latest[[1L]]$written_at, timezone)
  } else {
    .POSIXct(0, tz = "UTC")
  }
  run <- store_get_latest_agent_run(store, reader_id, "newsletter")
  if (isTRUE(run$status %in% c("failed", "interrupted"))) {
    ended_at <- as.POSIXct(run$terminal_at %||% run$requested_at, tz = "UTC")
    due <- max(due, ended_at + 6 * 3600)
  }
  due
}

# What the newsletter's page needs to know. `issue` is the one with `issue_id`,
# or else the latest. `history` has the weeks without an issue too, since those
# also took a writer's turn. `problem` says why the last attempt gave no issue:
# "failed", "skipped" by the writer, or "quiet" when too little came in.
newsletter_page_state <- function(store, reader_id, config, issue_id = NULL) {
  if (isTRUE(config$demo_mode)) {
    issue <- sample_newsletter_issue(store, reader_id)
    return(list(
      destination = newsletter_destination_state(store, reader_id, config),
      issues = list(issue),
      history = list(issue),
      issue = issue
    ))
  }
  issues <- store_list_newsletter_issues(store, reader_id)
  last_at <- if (length(issues)) issues[[1L]]$written_at else .POSIXct(0)
  run <- store_get_latest_agent_run(store, reader_id, "newsletter")
  failed <- isTRUE(run$status %in% c("failed", "interrupted")) &&
    as.POSIXct(run$requested_at, tz = "UTC") > last_at
  skipped <- if (length(issues)) issues[[1L]]$skipped
  written <- Filter(\(issue) is.null(issue$skipped), issues)
  ids <- vapply(written, `[[`, "", "issue_id")
  shown <- if (isTRUE(issue_id %in% ids)) issue_id else ids[1L]
  list(
    destination = newsletter_destination_state(store, reader_id, config),
    issues = written,
    history = issues,
    issue = if (!is.na(shown)) {
      store_get_newsletter_issue(store, reader_id, shown)
    },
    problem = if (failed) {
      list(kind = "failed", message = newsletter_failure_message(run))
    } else if (!is.null(skipped)) {
      quiet <- issues[[1L]]$story_count < newsletter_minimum_stories()
      list(kind = if (quiet) "quiet" else "skipped", message = skipped)
    }
  )
}

# The Reader may ask for an issue only when the last attempt didn't give one.
newsletter_can_ask <- function(state) {
  identical(state$destination$status, "on") &&
    (!is.null(state$problem) || !length(state$issues))
}

# Stories ---------------------------------------------------------------------

newsletter_story_limit <- function() {
  600L
}

# An issue covers what came in since the last one, and the first covers a week.
# Rill writes only while it's open, so an issue can be days late. After a longer
# break it covers two weeks.
newsletter_covers_from <- function(issues, now = Sys.time()) {
  written <- Filter(\(issue) is.null(issue$skipped), issues)
  if (!length(written)) {
    return(now - 7 * 86400)
  }
  max(now - 14 * 86400, written[[1L]]$covers_to)
}

# What came in since then, newest first, without the text. A feed can bring a
# story hours after it was published, but the old stories of a new feed aren't
# news. A story of a few lines has nothing to tell.
newsletter_stories <- function(store, reader_id, since, min_words = 150L) {
  entries <- store_list_entries(
    store,
    reader_id,
    view = "all",
    limit = newsletter_story_limit(),
    sort = "newest",
    include_content = FALSE
  )
  arrived <- as.POSIXct(entries$inserted_at, tz = "UTC") >= since
  recent <- entry_effective_time(entries) >= since - 2 * 86400
  entries <- entries[which(arrived & recent), , drop = FALSE]
  documents <- store_list_documents(
    store,
    reader_id,
    entry_ids = entries$entry_id,
    include_text = FALSE
  )
  stories <- lapply(seq_len(nrow(entries)), function(index) {
    entry <- entries[index, , drop = FALSE]
    document <- documents[[entry$entry_id]]
    if (!isTRUE(document$word_count >= min_words)) {
      return(NULL)
    }
    list(
      entry_id = entry$entry_id,
      document_id = document$document_id,
      title = newsletter_label(entry$title, document$title, "Untitled"),
      site = newsletter_label(entry$feed_title, document$site),
      url = newsletter_label(
        entry$canonical_url,
        entry$url,
        document$source_url
      ),
      words = document$word_count
    )
  })
  Filter(Negate(is.null), stories)
}

# The first of these that says something, on one line.
newsletter_label <- function(...) {
  text <- c(unlist(Filter(store_scalar_string, list(...))), "")[[1L]]
  trimws(gsub("[\\s\\p{Z}\\p{C}]+", " ", text, perl = TRUE))
}

# Storage ---------------------------------------------------------------------

# Newest first. The list leaves out the text.
store_list_newsletter_issues <- function(store, reader_id, limit = 60L) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT reader_id, issue_id, style, title, skipped, story_count,",
        "covers_from, covers_to, written_at, opened_at FROM newsletter_issues",
        "WHERE reader_id = $1 ORDER BY written_at DESC, issue_id LIMIT $2"
      ),
      params = list(reader_id, limit)
    )
    return(lapply(seq_len(nrow(rows)), \(index) {
      newsletter_issue_from_row(rows[index, , drop = FALSE])
    }))
  }
  issues <- memory_newsletter_issues(store, reader_id)
  lapply(utils::head(issues, limit), function(issue) {
    issue[setdiff(names(issue), c("body", "sources", "model"))]
  })
}

store_get_newsletter_issue <- function(store, reader_id, issue_id) {
  if (identical(store$mode, "postgres")) {
    rows <- DBI::dbGetQuery(
      store$pool,
      "SELECT * FROM newsletter_issues WHERE reader_id = $1 AND issue_id = $2",
      params = list(reader_id, issue_id)
    )
    return(if (nrow(rows)) newsletter_issue_from_row(rows))
  }
  Find(
    \(issue) identical(issue$issue_id, issue_id),
    memory_newsletter_issues(store, reader_id)
  )
}

memory_newsletter_issues <- function(store, reader_id) {
  issues <- unname(store$memory$newsletter_issues[[reader_id]] %||% list())
  written <- vapply(issues, \(issue) as.numeric(issue$written_at), numeric(1))
  issues[order(-written)]
}

newsletter_issue_from_row <- function(row) {
  issue <- lapply(row, `[[`, 1L)
  if (!is.null(issue$sources)) {
    issue$sources <- jsonlite::fromJSON(
      as.character(issue$sources),
      simplifyVector = FALSE
    )
  }
  Filter(\(value) length(value) != 1L || is.list(value) || !is.na(value), issue)
}

store_save_newsletter_issue <- function(store, issue) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "INSERT INTO newsletter_issues (reader_id, issue_id, style, title,",
        "body, sources, skipped, story_count, model, covers_from, covers_to,",
        "written_at)",
        "VALUES ($1, $2, $3, $4, $5, $6::jsonb, $7, $8, $9, $10, $11, $12)"
      ),
      params = list(
        issue$reader_id,
        issue$issue_id,
        issue$style,
        issue$title %||% NA_character_,
        issue$body %||% NA_character_,
        agent_run_json(issue$sources %||% list()),
        issue$skipped %||% NA_character_,
        issue$story_count,
        issue$model,
        issue$covers_from,
        issue$covers_to,
        issue$written_at
      )
    )
    return(invisible(issue))
  }
  store$memory$newsletter_issues[[issue$reader_id]][[issue$issue_id]] <- issue
  invisible(issue)
}

store_open_newsletter_issue <- function(
  store,
  reader_id,
  issue_id,
  opened_at = Sys.time()
) {
  if (identical(store$mode, "postgres")) {
    DBI::dbExecute(
      store$pool,
      paste(
        "UPDATE newsletter_issues SET opened_at = $3",
        "WHERE reader_id = $1 AND issue_id = $2 AND opened_at IS NULL"
      ),
      params = list(reader_id, issue_id, opened_at)
    )
    return(invisible(NULL))
  }
  issue <- store$memory$newsletter_issues[[reader_id]][[issue_id]]
  if (!is.null(issue) && is.null(issue$opened_at)) {
    issue$opened_at <- opened_at
    store$memory$newsletter_issues[[reader_id]][[issue_id]] <- issue
  }
  invisible(NULL)
}

# Save an issue and end the run that wrote it, or neither. The Reader can turn
# the newsletter off or change its provider while Rill writes, so check their
# choice again here.
store_complete_newsletter_run <- function(
  store,
  issue,
  worker_id,
  usage = list(),
  terminal_reason = "complete"
) {
  complete <- function(target_store) {
    run <- store_get_agent_run(target_store, issue$reader_id, issue$issue_id)
    if (
      !identical(run$kind, "newsletter") ||
        !identical(run$status, "running") ||
        !identical(run$worker_id, worker_id)
    ) {
      cli::cli_abort(
        "This run no longer writes the newsletter.",
        class = "rill_newsletter_publication_rejected"
      )
    }
    reader <- store_resolve_reader(target_store, issue$reader_id, lock = TRUE)
    setting <- data_destination_record(
      target_store,
      issue$reader_id,
      "newsletter",
      lock = TRUE
    )
    if (
      !identical(reader$status, "active") ||
        !isTRUE(setting$enabled) ||
        !identical(
          setting$destination_id,
          run$pinned_inputs$data_destination_id
        )
    ) {
      cli::cli_abort(
        "The newsletter is off, or its model provider changed.",
        class = "rill_newsletter_destination_disabled"
      )
    }
    ended <- store_finish_agent_run(
      target_store,
      reader_id = issue$reader_id,
      run_id = issue$issue_id,
      worker_id = worker_id,
      status = "completed",
      usage = usage,
      terminal_reason = terminal_reason
    )
    store_save_newsletter_issue(target_store, issue)
    ended
  }
  if (identical(store$mode, "postgres")) {
    return(pool::poolWithTransaction(store$pool, function(connection) {
      complete(structure(
        list(mode = "postgres", pool = connection),
        class = "rill_store"
      ))
    }))
  }
  complete(store)
}
