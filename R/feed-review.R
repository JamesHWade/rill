# Suggests archiving Feeds a Reader has stopped opening. Every rule here is one
# the dialog can state in a sentence. Nothing is scored, sent to a model, or
# archived without the Reader.
feed_review_window <- 90
feed_review_arrivals <- 3L
feed_review_openings <- 10L
feed_review_silence <- 365
feed_review_keep <- 180

store_feed_activity <- function(store, reader_id, now = Sys.time()) {
  since <- as.POSIXct(now, tz = "UTC") - feed_review_window * 86400
  feeds <- store_list_feeds(store, reader_id, source_kind = "subscription")
  if (identical(store$mode, "postgres")) {
    activity <- DBI::dbGetQuery(
      store$pool,
      paste(
        "SELECT sub.feed_id, sub.kept_at,",
        "count(e.entry_id) FILTER (WHERE e.inserted_at >= $2)::integer",
        "AS arrived,",
        "count(*) FILTER (WHERE s.last_opened_at >= $2)::integer AS opened,",
        "count(*) FILTER (WHERE e.inserted_at >= $2 AND (s.starred OR s.saved)",
        ")::integer AS flagged,",
        "max(s.last_opened_at) AS last_opened_at,",
        "max(",
        entry_date_sql(),
        ") AS newest_at",
        "FROM subscriptions sub",
        "LEFT JOIN entries e ON e.feed_id = sub.feed_id",
        library_state_sql(),
        "WHERE sub.reader_id = $1 AND sub.status = 'active'",
        "GROUP BY sub.feed_id, sub.kept_at"
      ),
      params = list(reader_id, format(since, tz = "UTC", usetz = TRUE))
    )
  } else {
    subscriptions <- store$memory$subscriptions
    subscriptions <- subscriptions[subscriptions$reader_id == reader_id, ]
    state <- store$memory$state
    state <- state[state$reader_id == reader_id, , drop = FALSE]
    latest <- function(times) {
      times <- times[!is.na(times)]
      if (length(times)) max(times) else as.POSIXct(NA, tz = "UTC")
    }
    activity <- do.call(
      rbind,
      lapply(feeds$feed_id, function(feed_id) {
        entries <- store$memory$entries
        entries <- entries[entries$feed_id == feed_id, , drop = FALSE]
        index <- match(entries$entry_id, state$entry_id)
        opened_at <- as.POSIXct(state$last_opened_at[index], tz = "UTC")
        arrived <- as.POSIXct(entries$inserted_at, tz = "UTC") >= since
        flagged <- (state$starred | state$saved)[index]
        data.frame(
          feed_id = feed_id,
          kept_at = subscriptions$kept_at[
            match(feed_id, subscriptions$feed_id)
          ],
          arrived = sum(arrived),
          opened = sum(opened_at >= since, na.rm = TRUE),
          flagged = sum(arrived & flagged, na.rm = TRUE),
          last_opened_at = latest(opened_at),
          newest_at = latest(entry_effective_time(entries))
        )
      })
    ) %||%
      data.frame(
        feed_id = character(),
        kept_at = character(),
        arrived = integer(),
        opened = integer(),
        flagged = integer(),
        last_opened_at = .POSIXct(numeric(), tz = "UTC"),
        newest_at = .POSIXct(numeric(), tz = "UTC")
      )
  }
  columns <- c("feed_id", "title", "subscribed_at", "poll_status")
  if (!nrow(feeds)) {
    return(cbind(feeds[columns], activity[0L, -1L]))
  }
  activity <- activity[match(feeds$feed_id, activity$feed_id), -1L]
  rownames(activity) <- NULL
  cbind(feeds[columns], activity)
}

# The Feeds worth asking about, the busiest first, and why.
feeds_to_review <- function(activity, now = Sys.time()) {
  days_since <- function(times) {
    as.numeric(difftime(now, as.POSIXct(times, tz = "UTC"), units = "days"))
  }
  # A Reader who has been away hasn't lost interest in anything.
  reading <- sum(activity$opened) >= feed_review_openings
  settled <- days_since(activity$subscribed_at) >= feed_review_window
  gone <- activity$poll_status %in% "gone"
  silent <- settled &
    activity$opened == 0L &
    days_since(activity$newest_at) >= feed_review_silence
  unopened <- reading &
    settled &
    activity$arrived >= feed_review_arrivals &
    activity$opened == 0L &
    activity$flagged == 0L
  activity$reason <- ifelse(
    gone,
    "gone",
    ifelse(silent %in% TRUE, "silent", ifelse(unopened, "unopened", NA))
  )
  kept <- days_since(activity$kept_at) < feed_review_keep
  suggested <- !is.na(activity$reason) & !kept %in% TRUE
  activity <- activity[suggested, , drop = FALSE]
  activity[order(-activity$arrived, tolower(activity$title)), , drop = FALSE]
}

# Keeping a Feed stops the suggestion for six months. NA takes that back.
store_keep_feed <- function(store, reader_id, feed_id, now = utc_now()) {
  if (identical(store$mode, "postgres")) {
    updated <- DBI::dbExecute(
      store$pool,
      paste(
        "UPDATE subscriptions SET kept_at = $3",
        "WHERE reader_id = $1 AND feed_id = $2 AND status = 'active'"
      ),
      params = list(reader_id, feed_id, now)
    )
  } else {
    subscriptions <- store$memory$subscriptions
    index <- which(
      subscriptions$reader_id == reader_id &
        subscriptions$feed_id == feed_id &
        subscriptions$status == "active"
    )
    store$memory$subscriptions$kept_at[index] <- now
    updated <- length(index)
  }
  if (updated != 1L) {
    cli::cli_abort(
      "That Subscription is not active.",
      class = "rill_subscription_inactive"
    )
  }
  invisible(feed_id)
}

feed_review_reason <- function(feed) {
  month <- function(time) format(as.POSIXct(time, tz = "UTC"), "%B %Y")
  switch(
    feed$reason,
    gone = "The site says this feed is gone for good.",
    silent = paste0("Nothing new since ", month(feed$newest_at), "."),
    unopened = paste0(
      feed$arrived,
      " new stories in the last three months, none opened. ",
      if (is.na(feed$last_opened_at)) {
        "You haven't opened one yet."
      } else {
        paste0("You last opened one in ", month(feed$last_opened_at), ".")
      }
    )
  )
}

# `input` receives the action and the rows it's for. Undo and other quiet choices
# look like links beside the one that changes something.
feed_row_button <- function(
  label,
  action,
  ids,
  input,
  name = ids,
  class = if (action %in% c("archive", "add")) "btn-default" else "btn-quiet"
) {
  shiny::tags$button(
    type = "button",
    class = paste("btn btn-sm", class),
    `data-input` = input,
    `data-action` = action,
    `data-ids` = as.character(jsonlite::toJSON(as.character(ids))),
    onclick = "rillFeedRow(this)",
    label,
    if (!is.null(name)) shiny::tags$span(class = "visually-hidden", name)
  )
}

# `decisions` names the Feeds the Reader has settled since opening the dialog.
# They stay in place, so each one can be taken back where it was made.
feed_review_ui <- function(feeds, decisions = character()) {
  if (!nrow(feeds)) {
    return(NULL)
  }
  waiting <- setdiff(feeds$feed_id, names(decisions))
  shiny::tags$section(
    class = "feed-tool-section feed-review",
    shiny::tags$h3("Ready to archive?"),
    shiny::tags$p(
      class = "feed-tool-help",
      paste(
        "Archiving stops new stories. The ones you opened, starred, or saved",
        "stay in your Library, and you can restore a feed at any time."
      )
    ),
    shiny::tags$ul(lapply(seq_len(nrow(feeds)), function(index) {
      feed <- as.list(feeds[index, , drop = FALSE])
      settled <- feed$feed_id %in% names(decisions)
      shiny::tags$li(
        `data-row` = feed$feed_id,
        class = if (settled) "is-settled",
        source_mark_ui(feed$title),
        shiny::tags$div(
          shiny::tags$strong(feed$title),
          shiny::tags$p(switch(
            if (settled) decisions[[feed$feed_id]] else "open",
            archive = "Archived.",
            keep = "Rill won't ask about this one for six months.",
            open = feed_review_reason(feed)
          ))
        ),
        shiny::tags$div(
          class = "feed-review-actions",
          lapply(
            if (settled) "Undo" else c("Archive", "Keep"),
            \(label) {
              feed_row_button(
                label,
                tolower(label),
                feed$feed_id,
                "review_feeds",
                name = feed$title
              )
            }
          )
        )
      )
    })),
    if (length(waiting) > 1L) {
      feed_row_button(
        paste("Archive all", length(waiting)),
        "archive",
        waiting,
        "review_feeds",
        name = NULL,
        class = "btn-outline-primary"
      )
    }
  )
}

# `start()` looks for Feeds to suggest and returns the list, so the dialog opens
# with it and nothing moves under the Reader.
feed_review_server <- function(
  input,
  session,
  store,
  actor_id,
  selected_feed,
  record_event,
  bump_refresh
) {
  feeds <- shiny::reactiveVal(NULL)
  decisions <- shiny::reactiveVal(character())
  session$output$feed_review <- shiny::renderUI({
    shiny::req(feeds())
    feed_review_ui(feeds(), decisions())
  })
  start <- function() {
    found <- feeds_to_review(store_feed_activity(store, actor_id))
    decisions(character())
    feeds(utils::head(found, 8L))
    feed_review_ui(shiny::isolate(feeds()))
  }

  # An open story has been opened, so it stays in the Library and on screen.
  archive <- function(feed_id) {
    store_unsubscribe_feed(store, actor_id, feed_id)
    if (identical(selected_feed(), feed_id)) {
      selected_feed(NULL)
    }
    record_event(
      "feed_unsubscribed",
      surface = "sidebar",
      payload = list(feed_id = feed_id)
    )
    bump_refresh(feeds_changed = TRUE)
  }
  restore <- function(feed_id) {
    store_subscribe_feed(store, actor_id, feed_id)
    record_event(
      "feed_restored",
      surface = "sidebar",
      payload = list(feed_id = feed_id)
    )
    bump_refresh(feeds_changed = TRUE)
  }
  keep <- function(feed_id, now = utc_now()) {
    store_keep_feed(store, actor_id, feed_id, now)
  }

  shiny::observeEvent(input$review_feeds, {
    choice <- input$review_feeds$action
    settled <- decisions()
    shiny::req(choice %in% c("archive", "keep", "undo"))
    shown <- feeds()$feed_id
    undo <- identical(choice, "undo")
    ids <- intersect(
      as.character(input$review_feeds$ids),
      if (undo) names(settled) else setdiff(shown, names(settled))
    )
    for (id in ids) {
      act <- if (undo) {
        switch(
          settled[[id]],
          archive = restore,
          keep = \(id) keep(id, NA_character_)
        )
      } else {
        switch(choice, archive = archive, keep = keep)
      }
      result <- tryCatch(act(id), error = identity)
      if (inherits(result, "error")) {
        shiny::showNotification(conditionMessage(result), type = "error")
      } else if (undo) {
        settled <- settled[names(settled) != id]
      } else {
        settled[[id]] <- choice
      }
    }
    decisions(settled)
  })

  list(start = start, archive = archive, restore = restore)
}
