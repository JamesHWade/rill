story_sidebar_ui <- function() {
  bslib::sidebar(
    shiny::tags$header(
      class = "pane-header",
      icon_button(
        "Show Library",
        "layout-sidebar",
        class = "library-toggle",
        onclick = "rillToggleLibrary()"
      ),
      shiny::tags$div(
        class = "queue-title",
        shiny::uiOutput("list_title", container = shiny::tags$div),
        shiny::uiOutput("story_count", container = shiny::tags$div)
      ),
      search_ui(),
      shiny::tags$div(
        class = "queue-controls",
        shiny::tags$button(
          type = "button",
          class = "reader-return",
          onclick = "rillReturnToReading()",
          hidden = NA,
          bsicons::bs_icon("book"),
          shiny::tags$span("Reading")
        ),
        icon_button(
          "Search stories",
          "search",
          class = "search-open",
          onclick = "rillOpenSearch()",
          `aria-keyshortcuts` = "/"
        ),
        shiny::tags$div(
          class = "story-sort",
          htmltools::tagQuery(
            shiny::selectInput(
              "story_sort",
              label = NULL,
              choices = c(
                "Newest" = "newest",
                "Oldest" = "oldest",
                "Recently added" = "recently_added",
                "Feed A\u2013Z" = "feed",
                "Title A\u2013Z" = "title"
              ),
              selected = "newest",
              selectize = FALSE,
              width = "auto"
            )
          )$find("select")$addAttrs(
            `aria-label` = "Sort stories"
          )$allTags()
        ),
        shiny::uiOutput(
          "read_actions",
          container = shiny::tags$div,
          class = "read-actions"
        )
      )
    ),
    shiny::uiOutput(
      "search_status",
      container = shiny::tags$div,
      role = "status"
    ),
    shiny::uiOutput(
      "calendar_context",
      container = shiny::tags$div,
      class = "calendar-context-slot"
    ),
    shiny::uiOutput(
      "prepare_today_control",
      container = shiny::tags$div,
      class = "prepare-today-control"
    ),
    shiny::uiOutput(
      "orientation_queue_status",
      container = shiny::tags$div,
      class = "orientation-queue-status-slot"
    ),
    shiny::uiOutput(
      "story_list",
      container = shiny::tags$div,
      class = "story-list",
      `aria-keyshortcuts` = "j k"
    ),
    notice_ui("queue-notice", "queue-undo", "Queue action"),
    id = "story_sidebar",
    class = "story-pane",
    width = "372px",
    open = list(desktop = "open", mobile = "closed"),
    resizable = TRUE,
    fillable = TRUE,
    padding = 0,
    gap = 0
  )
}

# The field takes the place of the queue's title while a search is open.
search_ui <- function() {
  field <- shiny::textInput(
    "story_search",
    label = NULL,
    placeholder = "Search stories"
  )
  field <- htmltools::tagQuery(field)$find("input")$removeAttrs(
    "type"
  )$addAttrs(
    type = "search",
    `aria-label` = "Search stories",
    autocomplete = "off",
    enterkeyhint = "search",
    maxlength = search_query_limit
  )$allTags()
  shiny::tags$div(
    class = "queue-search",
    role = "search",
    field,
    icon_button(
      "Close search",
      "x-lg",
      class = "search-close",
      onclick = "rillCloseSearch()"
    )
  )
}

prepare_today_button <- function() {
  shiny::actionButton(
    "prepare_today",
    "Prepare",
    icon = bsicons::bs_icon("cloud-arrow-down"),
    class = "btn-prepare-today",
    title = "Prepare today\u2019s reading copies",
    `aria-label` = "Prepare today\u2019s reading copies"
  )
}

preparation_failures_ui <- function(failures) {
  title_id <- "preparation-details-title"
  modal <- shiny::modalDialog(
    title = shiny::tags$span(id = title_id, "Preparation details"),
    easyClose = TRUE,
    shiny::tags$p(
      "Stories keep the copies they already have. Choose Prepare to try again, ",
      "or open a story's original. If a failure keeps happening, send its ",
      "reference to whoever runs this Rill; it matches an entry in the server log."
    ),
    shiny::tags$ul(lapply(failures, function(failure) {
      shiny::tags$li(
        shiny::tags$strong(failure$title %||% "Today's reading copies"),
        shiny::tags$p(failure$message),
        shiny::tags$p(
          paste0("Stage: ", failure$stage, ". Reference: "),
          shiny::tags$code(failure$reference)
        )
      )
    }))
  )
  htmltools::tagQuery(modal)$addAttrs(
    role = "dialog",
    `aria-labelledby` = title_id
  )$allTags()
}

read_actions_ui <- function() {
  rill_menu(
    icon_button("Mark several as read", "check2-all", "read-actions-trigger"),
    class = "read-actions-menu",
    shiny::uiOutput("read_action_choices")
  )
}

count_stories <- function(count) {
  paste(
    format(count, big.mark = ",", trim = TRUE),
    if (count == 1L) "story" else "stories"
  )
}

read_action_choices_ui <- function(unread, older, feed_title = NULL) {
  scope <- feed_title %||% "all feeds"
  if (!unread) {
    return(shiny::tags$p(
      class = "read-actions-scope",
      paste0("Nothing is unread in ", scope, ".")
    ))
  }
  shiny::tagList(
    shiny::tags$p(
      class = "read-actions-scope",
      paste("Applies to", scope, "in every view.")
    ),
    shiny::actionButton(
      "mark_all_read",
      paste("Mark", count_stories(unread), "as read"),
      class = "btn-read-action"
    ),
    if (older) {
      shiny::actionButton(
        "mark_older_read",
        paste("Mark", count_stories(older), "older than a day as read"),
        class = "btn-read-action"
      )
    }
  )
}

source_initials <- function(source) {
  words <- strsplit(source, "[^\\p{L}\\p{N}]+", perl = TRUE)[[1L]]
  words <- words[nzchar(words)]
  names <- words[!tolower(words) %in% c("a", "an", "the")]
  if (length(names)) {
    words <- names
  }
  if (!length(words)) {
    return(toupper(substr(source, 1L, 2L)))
  }
  if (length(words) == 1L) {
    return(toupper(substr(words[[1L]], 1L, 2L)))
  }
  toupper(paste0(substr(words[[1L]], 1L, 1L), substr(words[[2L]], 1L, 1L)))
}

story_card <- function(
  entry,
  index,
  selected = FALSE,
  preview_src = NULL,
  time_label = format_story_time(entry$published_at),
  match = NULL
) {
  entry_id <- as.character(entry$entry_id)
  is_read <- !is.na(entry$read_at) && nzchar(as.character(entry$read_at))
  saved <- isTRUE(entry$saved)
  title <- if (store_scalar_string(entry$title)) entry$title else "Untitled"
  source <- if (store_scalar_string(entry$feed_title)) {
    entry$feed_title
  } else {
    "Source"
  }
  author <- if (
    store_scalar_string(entry$author) && !identical(entry$author, source)
  ) {
    entry$author
  }
  image <- if (
    store_scalar_string(preview_src) && startsWith(preview_src, "session/")
  ) {
    preview_src
  } else {
    NA_character_
  }
  description_id <- paste0(
    "story-description-",
    digest::digest(entry_id, algo = "xxhash64")
  )
  summary_id <- paste0(description_id, "-summary")
  summary <- if (!is.null(match$snippet)) {
    search_marks_ui(match$snippet)
  } else if (store_scalar_string(entry$summary)) {
    entry$summary
  }
  image_id <- paste0(description_id, "-image")
  descriptions <- c(
    if (!is.null(summary)) summary_id,
    if (!is.na(image) && store_scalar_string(entry$preview_image_alt)) image_id
  )
  read_action <- if (is_read) "mark_unread" else "mark_read"
  read_label <- if (is_read) "Mark unread" else "Mark read"
  action_button <- function(action, label, icon, class, ...) {
    shiny::tags$button(
      type = "button",
      class = class,
      `data-queue-action` = action,
      `data-entry-id` = entry_id,
      title = label,
      ...,
      queue_icon(icon),
      shiny::tags$span(label)
    )
  }
  shiny::tags$article(
    class = paste(
      c("story-row", if (is_read) "is-read", if (selected) "is-selected"),
      collapse = " "
    ),
    `data-entry-id` = entry_id,
    `data-queue-index` = as.integer(index),
    `aria-label` = title,
    shiny::tags$div(
      class = "story-swipe-tray",
      `aria-hidden` = "true",
      inert = NA,
      action_button(
        read_action,
        read_label,
        if (is_read) "circle" else "check2-circle",
        "story-swipe-button",
        tabindex = "-1"
      ),
      shiny::tags$span(class = "story-swipe-release", "Release")
    ),
    shiny::tags$div(
      class = "story-front",
      shiny::tags$div(
        class = "story-source",
        if (is_read) {
          shiny::tags$span(class = "visually-hidden", "Read")
        } else {
          shiny::tags$span(
            class = "story-unread",
            role = "img",
            `aria-label` = "Unread"
          )
        },
        source_mark_ui(source),
        shiny::tags$span(
          class = "story-origin",
          shiny::tags$strong(source),
          if (!is.null(author)) paste("\u00b7", author)
        ),
        shiny::tags$span(class = "story-time", time_label),
        if (isTRUE(entry$starred)) {
          shiny::tags$span(
            class = "story-starred",
            queue_icon("star-fill", title = "Starred")
          )
        }
      ),
      shiny::tags$button(
        type = "button",
        class = paste(
          c("story-card", if (is_read) "is-read", if (selected) "is-selected"),
          collapse = " "
        ),
        `data-entry-id` = entry_id,
        `aria-current` = if (selected) "true" else NULL,
        `aria-label` = paste("Open", title),
        `aria-describedby` = if (length(descriptions)) {
          paste(descriptions, collapse = " ")
        } else {
          NULL
        },
        onclick = sprintf(
          "rillSelectEntry(%s, Number(this.closest('.story-row').dataset.queueIndex))",
          jsonlite::toJSON(entry_id, auto_unbox = TRUE)
        ),
        shiny::tags$span(
          class = "story-text",
          shiny::tags$h3(
            if (length(match$title) > 1L) {
              search_marks_ui(match$title)
            } else {
              title
            }
          ),
          if (!is.null(summary)) shiny::tags$p(id = summary_id, summary)
        ),
        if (!is.na(image)) {
          shiny::tags$img(
            class = "story-preview-image",
            id = image_id,
            src = image,
            alt = if (store_scalar_string(entry$preview_image_alt)) {
              entry$preview_image_alt
            } else {
              ""
            },
            loading = "lazy",
            decoding = "async",
            referrerpolicy = "no-referrer",
            draggable = "false"
          )
        }
      ),
      shiny::tags$div(
        class = "story-actions",
        role = "group",
        `aria-label` = paste("Actions for", title),
        action_button(
          if (saved) "unsave" else "save",
          if (saved) "Saved" else "Save",
          if (saved) "bookmark-fill" else "bookmark",
          "story-action story-save",
          `aria-pressed` = if (saved) "true" else "false"
        ),
        action_button(
          read_action,
          read_label,
          if (is_read) "circle" else "check2-circle",
          "story-action story-read"
        )
      )
    )
  )
}

# These shortcuts change the Library's own view. They never add a second filter.
compact_navigation_ui <- function() {
  item <- function(name, label, icon, action) {
    shiny::tags$button(
      type = "button",
      onclick = action,
      `data-rill-nav` = name,
      bsicons::bs_icon(icon),
      shiny::tags$span(label)
    )
  }
  shiny::tags$nav(
    class = "compact-navigation",
    `aria-label` = "Rill",
    item("orientation", "Orientation", "compass", "rillShowOrientation()"),
    item(
      "newsletter",
      "Newsletter",
      "envelope-paper",
      "rillShowNewsletter()"
    ),
    item("queue", "Stories", "inbox", "rillQueueView('unread')"),
    item("saved", "Saved", "bookmark", "rillQueueView('saved')"),
    item("library", "Library", "collection", "rillOpenLibrary()")
  )
}

# Day headings give a long list a sense of time. They only make sense when the
# list is in date order.
queue_day_headings <- function(rows, timezone, now = Sys.time()) {
  if (!nrow(rows)) {
    return(character())
  }
  added <- is.na(rows$published_at) | !nzchar(rows$published_at)
  shown <- ifelse(added, rows$inserted_at, rows$published_at)
  days <- as.Date(format(
    as.POSIXct(shown, tz = "UTC"),
    "%Y-%m-%d",
    tz = timezone
  ))
  today <- as.Date(format(now, "%Y-%m-%d", tz = timezone))
  age <- as.integer(today - days)
  labels <- ifelse(
    format(days, "%Y") == format(today, "%Y"),
    format(days, "%A, %B %e"),
    format(days, "%B %e, %Y")
  )
  labels[age %in% 2:6] <- format(days, "%A")[age %in% 2:6]
  labels[age %in% 1L] <- "Yesterday"
  labels[age %in% 0L] <- "Today"
  labels[is.na(days)] <- "Undated"
  labels <- gsub(" +", " ", labels)
  labels[
    duplicated(labels) & c(FALSE, labels[-1L] == labels[-nrow(rows)])
  ] <- NA
  labels
}

interleave_day_headings <- function(cards, labels) {
  if (is.null(labels)) {
    return(cards)
  }
  Map(
    function(card, label) {
      shiny::tagList(
        if (!is.na(label)) shiny::tags$h2(class = "queue-day", label),
        card
      )
    },
    cards,
    labels
  )
}

# What just happened, with a way to take it back. notice.js shows it and hides it
# again after a few seconds.
notice_ui <- function(id, undo_id, label, undo = "Undo") {
  shiny::tags$aside(
    id = id,
    class = "rill-notice",
    hidden = NA,
    `aria-label` = label,
    shiny::tags$span(
      id = paste0(id, "-message"),
      class = "rill-notice-message",
      role = "status",
      `aria-live` = "polite"
    ),
    shiny::tags$button(
      type = "button",
      id = undo_id,
      class = "rill-notice-undo",
      hidden = NA,
      undo
    ),
    shiny::tags$button(
      type = "button",
      id = paste0(id, "-dismiss"),
      class = "rill-notice-dismiss",
      `aria-label` = "Dismiss message",
      bsicons::bs_icon("x-lg")
    )
  )
}

empty_search_ui <- function(search, narrowed = FALSE) {
  shiny::tags$div(
    class = "empty-list",
    shiny::tags$h3("No matches"),
    shiny::tags$p(paste0("Nothing here matches \u201c", search, "\u201d.")),
    if (narrowed) {
      shiny::actionButton(
        "search_everywhere",
        "Search all stories",
        class = "btn-outline-primary"
      )
    } else {
      shiny::tags$p(
        "Rill looks for the start of each word in titles, authors, and articles.",
        "Quotes find an exact phrase, and a minus sign leaves a word out."
      )
    }
  )
}

empty_story_list <- function(view, feed_title = NULL) {
  scoped_feed <- !is.null(feed_title) && nzchar(feed_title)
  state <- switch(
    view,
    unread = list(
      title = "You're all caught up",
      body = if (scoped_feed) {
        paste0(
          "Nothing unread from ",
          feed_title,
          " in the last ",
          unread_days,
          " days. Older stories are in All stories."
        )
      } else {
        "New stories will land here after the next refresh."
      }
    ),
    starred = list(
      title = "No starred stories yet",
      body = "Star a story to keep it here."
    ),
    saved = list(
      title = "Nothing saved yet",
      body = "Save a story to come back to it later."
    ),
    today = list(
      title = "Nothing published today",
      body = if (scoped_feed) {
        paste0("No stories from ", feed_title, " were published today.")
      } else {
        "Stories published today will appear here."
      }
    ),
    week = list(
      title = "Nothing published this week",
      body = if (scoped_feed) {
        paste0("No stories from ", feed_title, " were published this week.")
      } else {
        "Stories published since Monday will appear here."
      }
    ),
    month = list(
      title = "Nothing published this month",
      body = if (scoped_feed) {
        paste0("No stories from ", feed_title, " were published this month.")
      } else {
        "Stories published this calendar month will appear here."
      }
    ),
    list(
      title = "No stories yet",
      body = if (scoped_feed) {
        paste0("There are no stories from ", feed_title, " yet.")
      } else {
        "Add a feed from Manage feeds to start reading."
      }
    )
  )

  shiny::tags$div(
    class = "empty-list",
    rill_reading_otter("empty-otter"),
    shiny::tags$h3(state$title),
    shiny::tags$p(state$body)
  )
}
