feed_navigation_ui <- function(
  feed_rows,
  navigation_groups,
  selected_feed,
  selected_group_ids,
  selected_ungrouped,
  selected_folder,
  open_feed_groups,
  unread
) {
  feed_link <- function(feed) {
    library_link_ui(
      feed$title[[1L]],
      feed$unread_count[[1L]],
      active = identical(selected_feed(), as.character(feed$feed_id[[1L]])),
      select = "rillSelectFeed",
      id = as.character(feed$feed_id[[1L]]),
      mark = source_mark_ui(feed$title[[1L]])
    )
  }

  # Groups the Reader expanded stay open when counts re-render.
  open_groups <- unlist(open_feed_groups(), use.names = FALSE)
  index <- navigation_groups()
  groups <- lapply(seq_along(index$group_ids), function(i) {
    id <- index$group_ids[[i]]
    name <- index$names[[i]]
    rows <- feed_rows[index$rows[[i]], , drop = FALSE]
    key <- if (nzchar(id)) id else "ungrouped"
    open <- key %in% open_groups || isTRUE(selected_feed() %in% rows$feed_id)
    shiny::tags$div(
      class = "feed-folder",
      library_link_ui(
        name,
        index$unread[[i]],
        active = if (nzchar(id)) {
          id %in% selected_group_ids()
        } else {
          selected_ungrouped()
        },
        select = "rillSelectGroup",
        id = id
      ),
      shiny::tags$details(
        `data-group-key` = key,
        open = if (open) "open",
        shiny::tags$summary(
          bsicons::bs_icon("chevron-right"),
          shiny::tags$span(
            class = "visually-hidden",
            paste(
              nrow(rows),
              if (nrow(rows) == 1L) "feed in" else "feeds in",
              name
            )
          )
        ),
        lapply(seq_len(nrow(rows)), \(row) feed_link(rows[row, , drop = FALSE]))
      )
    )
  })
  # Nothing is left of them once the Reader deletes the last page.
  captures <- feed_rows[
    feed_rows$source_kind == "capture" & feed_rows$entry_count > 0L,
    ,
    drop = FALSE
  ]

  shiny::tagList(
    library_link_ui(
      "All feeds",
      unread,
      active = is.null(selected_feed()) &&
        !length(selected_group_ids()) &&
        !selected_ungrouped() &&
        is.null(selected_folder()),
      select = "rillSelectFeed"
    ),
    groups,
    lapply(
      seq_len(nrow(captures)),
      \(row) feed_link(captures[row, , drop = FALSE])
    )
  )
}

library_link_ui <- function(
  title,
  unread,
  active,
  select,
  id = NULL,
  mark = NULL
) {
  shiny::tags$button(
    type = "button",
    class = paste(c("feed-link", if (active) "is-active"), collapse = " "),
    `aria-current` = if (active) "true",
    onclick = sprintf(
      "%s(%s)",
      select,
      jsonlite::toJSON(id, auto_unbox = TRUE, null = "null")
    ),
    title = title,
    mark,
    shiny::tags$span(class = "feed-link-title", title),
    if (isTRUE(unread > 0L)) shiny::tags$small(unread)
  )
}

library_view_choices <- function() {
  views <- list(
    unread = c("inbox", "Unread"),
    all = c("archive", "All stories"),
    starred = c("star", "Starred"),
    saved = c("bookmark", "Saved"),
    # Other calendar icons name a day or month, whatever the date is.
    today = c("calendar3-event", "Today"),
    week = c("calendar3-week", "This week"),
    month = c("calendar3", "This month")
  )
  list(
    names = lapply(unname(views), function(view) {
      shiny::tags$span(
        class = "nav-choice",
        bsicons::bs_icon(view[[1L]]),
        view[[2L]]
      )
    }),
    values = names(views)
  )
}

navigation_sidebar_ui <- function(config) {
  views <- library_view_choices()
  bslib::sidebar(
    shiny::tags$header(
      class = "brand",
      rill_otter_mark("brand-mark"),
      shiny::tags$h2(
        class = "library-heading",
        config$app_name,
        shiny::tags$span(class = "visually-hidden", "Library")
      ),
      if (config$demo_mode) {
        shiny::tags$small("Demo", title = "Changes reset when Rill restarts")
      },
      icon_button(
        "Hide Library",
        "layout-sidebar",
        class = "library-hide",
        onclick = "rillToggleLibrary()"
      )
    ),
    shiny::tags$div(
      class = "library-views",
      shiny::tags$button(
        type = "button",
        class = "feed-link",
        `data-rill-page` = "orientation",
        onclick = "rillShowOrientation()",
        bsicons::bs_icon("compass"),
        shiny::tags$span("Orientation")
      ),
      shiny::tags$button(
        type = "button",
        class = "feed-link",
        `data-rill-page` = "newsletter",
        onclick = "rillShowNewsletter()",
        bsicons::bs_icon("envelope-paper"),
        shiny::tags$span("Newsletter"),
        shiny::uiOutput("newsletter_badge", inline = TRUE)
      ),
      shiny::tags$button(
        type = "button",
        class = "feed-link",
        `data-rill-page` = "highlights",
        onclick = "rillShowHighlights()",
        bsicons::bs_icon("pencil"),
        shiny::tags$span("Highlights")
      ),
      shiny::radioButtons(
        "view",
        label = shiny::tags$span(class = "visually-hidden", "Stories to show"),
        choiceNames = views$names,
        choiceValues = views$values,
        selected = "unread"
      )
    ),
    shiny::tags$div(
      class = "feed-heading",
      shiny::tags$h2("Feeds"),
      shiny::actionButton(
        "refresh_feeds",
        label = bsicons::bs_icon("arrow-repeat"),
        class = "icon-button",
        onclick = "rillRefreshQueue()",
        title = "Refresh feeds",
        `aria-label` = "Refresh feeds"
      )
    ),
    shiny::uiOutput("feed_refresh_activity"),
    shiny::tags$div(
      class = "feed-scroll",
      shiny::uiOutput(
        "feed_nav",
        container = shiny::tags$nav,
        class = "feed-list",
        `aria-label` = "Feeds"
      ),
      group_reading_control_ui()
    ),
    shiny::tags$footer(
      class = "sidebar-footer",
      shiny::uiOutput(
        "sidebar_status",
        container = shiny::tags$div,
        `aria-live` = "polite",
        `aria-atomic` = "true"
      ),
      shiny::uiOutput("recent_answer_control"),
      shiny::tags$div(
        class = "sidebar-tools",
        shiny::actionButton(
          "manage_feeds",
          "Manage feeds",
          icon = bsicons::bs_icon("plus-lg"),
          class = "btn-manage-feeds"
        ),
        settings_menu_ui(config)
      )
    ),
    id = "navigation_sidebar",
    class = "nav-sidebar",
    width = "236px",
    open = list(desktop = "open", mobile = "closed"),
    resizable = TRUE,
    fillable = TRUE,
    padding = 0,
    gap = 0
  )
}

settings_menu_ui <- function(config) {
  rill_menu(
    icon_button("Settings", "gear", class = "settings-trigger"),
    class = "settings-menu",
    shiny::tags$section(
      shiny::tags$h3("Appearance"),
      appearance_control_ui()
    ),
    shiny::tags$section(
      shiny::tags$h3("Ask Rill"),
      shiny::uiOutput("question_destination_settings")
    ),
    shiny::tags$section(
      shiny::tags$h3("Orientation"),
      shiny::uiOutput("orientation_destination_settings")
    ),
    shiny::tags$section(
      shiny::tags$h3("Newsletter"),
      shiny::uiOutput("newsletter_destination_settings")
    ),
    if (isTRUE(config$reader_memory_enabled)) {
      shiny::tags$section(
        shiny::tags$h3("Reader Memory"),
        reader_memory_ui("memory")
      )
    },
    shiny::uiOutput(shiny::NS("access_requests", "launcher")),
    shiny::tags$section(
      class = "shortcut-help-entry",
      shiny::tags$button(
        type = "button",
        class = "btn-link",
        onclick = "rillShowShortcuts()",
        "Keyboard shortcuts"
      )
    ),
    identity_sign_out_ui(config)
  )
}

feed_refresh_status_ui <- function(result) {
  if (is.null(result)) {
    return(shiny::tags$p("Check your feeds for new stories."))
  }
  if (!identical(result$status, "running")) {
    return(shiny::tags$p(role = "status", feed_refresh_summary(result)))
  }
  shiny::tags$div(
    role = "status",
    `aria-live` = "polite",
    shiny::tags$p(
      if (is.null(result$total)) {
        "Starting background refresh. You can keep reading."
      } else {
        paste0(
          result$index,
          " of ",
          result$total,
          " feeds checked \u00b7 ",
          result$title
        )
      }
    ),
    shiny::tags$progress(
      `aria-label` = "Feed refresh progress",
      value = result$index,
      max = result$total
    )
  )
}

feed_manager_choices <- function(feeds) {
  organization <- if ("groups" %in% names(feeds)) {
    vapply(
      feeds$groups,
      function(groups) {
        if (length(groups)) paste(groups, collapse = ", ") else "Ungrouped"
      },
      character(1)
    )
  } else {
    feeds$folder
  }
  if ("source_kind" %in% names(feeds)) {
    organization[feeds$source_kind == "capture"] <- "Captures"
  }
  inactive <- feeds$status == "inactive"
  attention <- !inactive & feeds$poll_status %in% c("failed", "gone")
  labels <- paste(feeds$title, "\u00b7", organization)
  labels[attention] <- paste("Needs attention \u00b7", labels[attention])
  labels[inactive] <- paste("Archived \u00b7", labels[inactive])
  index <- order(!attention, inactive, tolower(feeds$title))
  c(
    "Choose a feed" = "",
    stats::setNames(feeds$feed_id[index], labels[index])
  )
}

feed_manager_ui <- function(
  feeds,
  selected = NULL,
  address = "",
  review = NULL,
  suggestions = NULL
) {
  rill_modal_dialog(
    title = "Manage feeds",
    feed_tools_ui(feeds, selected, address, review, suggestions),
    id = "feed-manager",
    size = "l",
    easyClose = TRUE,
    footer = shiny::modalButton("Done")
  )
}

feed_search_ui <- function(search) {
  if (identical(search$status, "choosing")) {
    return(feed_choices_ui(search$feeds))
  }
  if (!identical(search$status, "looking")) {
    return(NULL)
  }
  shiny::tags$div(
    class = "feed-search-progress",
    shiny::tags$p("Looking for a feed at ", shiny::tags$b(search$address)),
    shiny::actionButton(
      "cancel_feed_search",
      "Stop looking",
      class = "btn-sm"
    )
  )
}

feed_choices_ui <- function(feeds) {
  shiny::tags$div(
    class = "feed-choices",
    role = "group",
    `aria-label` = "Feeds this site offers",
    shiny::tags$p("This site offers several feeds. Which one would you like?"),
    lapply(seq_len(nrow(feeds)), function(index) {
      shiny::tags$button(
        type = "button",
        class = "btn btn-sm btn-outline-primary",
        title = feeds$url[[index]],
        value = feeds$url[[index]],
        onclick = paste0(
          "Shiny.setInputValue('add_feed_choice', this.value, ",
          "{priority: 'event'})"
        ),
        if (nzchar(feeds$title[[index]])) {
          feeds$title[[index]]
        } else {
          feeds$url[[index]]
        }
      )
    })
  )
}

feed_tools_ui <- function(
  feeds = NULL,
  selected = NULL,
  address = "",
  review = NULL,
  suggestions = NULL
) {
  shiny::tags$div(
    class = "feed-tools",
    bslib::layout_columns(
      col_widths = c(6, 6),
      fill = FALSE,
      class = "feed-tool-section",
      shiny::tags$div(
        shiny::tags$h3("Add a feed"),
        shiny::tags$label(
          class = "visually-hidden",
          `for` = "new_feed_url",
          "Website or feed address"
        ),
        shiny::textInput(
          "new_feed_url",
          label = NULL,
          value = address,
          placeholder = "Website or feed, such as example.com"
        ),
        bslib::input_task_button(
          "add_feed",
          "Add feed",
          label_busy = "Looking\u2026",
          class = "btn-add-feed"
        ),
        shiny::uiOutput(
          "feed_search",
          container = shiny::tags$div,
          `aria-live` = "polite"
        )
      ),
      sent_link_form_ui()
    ),
    shiny::tags$div(
      id = "feed_suggestions",
      class = "shiny-html-output",
      suggestions
    ),
    shiny::tags$div(id = "feed_review", class = "shiny-html-output", review),
    bslib::layout_columns(
      col_widths = c(6, 6),
      fill = FALSE,
      class = "feed-tool-section",
      shiny::tags$section(
        shiny::tags$h3("Check for new stories"),
        shiny::uiOutput("feed_refresh_status"),
        shiny::tags$div(
          class = "feed-tool-actions",
          bslib::input_task_button(
            "refresh_library",
            "Refresh all feeds",
            auto_reset = FALSE
          ),
          bslib::input_task_button(
            "retry_failed_feeds",
            "Retry failed feeds",
            type = "default",
            auto_reset = FALSE
          )
        )
      ),
      shiny::tags$section(
        class = "opml-tools",
        shiny::tags$h3("Import and export"),
        shiny::tags$div(
          class = "opml-actions",
          shiny::tags$div(
            class = "opml-upload",
            shiny::fileInput(
              "import_opml",
              label = NULL,
              accept = c(".opml", ".xml", "text/x-opml", "application/xml"),
              buttonLabel = shiny::tagList(
                bsicons::bs_icon("upload"),
                "Import OPML"
              ),
              placeholder = "No file selected"
            )
          ),
          shiny::downloadButton(
            "export_opml",
            "Export OPML",
            icon = bsicons::bs_icon("download"),
            class = "btn-opml-export"
          )
        ),
        shiny::tags$p(
          class = "feed-tool-help",
          paste(
            "Exports keep every Group a feed belongs to. Other readers may",
            "keep only one per feed."
          )
        )
      )
    ),
    shiny::tags$section(
      class = "feed-tool-section rename-feed-tools",
      shiny::tags$h3("Edit a feed"),
      shiny::selectizeInput(
        "managed_feed",
        "Find a feed by name, Group, or status",
        choices = if (is.null(feeds)) {
          c("Choose a feed" = "")
        } else {
          feed_manager_choices(feeds)
        },
        selected = selected %||% "",
        options = list(
          onDropdownOpen = I(
            "function(list) { list[0].scrollIntoView({block: 'nearest'}); }"
          ),
          onType = I(
            "function(query) {
              const empty = query && !this.hasOptions;
              $('#feed-matches').text(empty ? 'No matching feeds.' : '');
            }"
          ),
          onBlur = I("function() { $('#feed-matches').empty(); }")
        ),
        width = "100%"
      ),
      shiny::tags$div(id = "feed-matches", role = "status"),
      shiny::uiOutput("feed_organization_control")
    ),
    shiny::uiOutput("group_management_control")
  )
}

feed_poll_status_ui <- function(feed) {
  shiny::tags$p(
    role = "status",
    if (identical(feed$poll_status, "failed")) {
      paste(
        "The last check failed, and automatic retries slow down after",
        "repeated failures. Refresh this feed to try now, or check its",
        "address."
      )
    } else if (identical(feed$poll_status, "gone")) {
      paste(
        "The site says this feed is gone for good, so Rill no longer checks",
        "it. Its stories stay in your Library. If the feed moved, add its new",
        "address and archive this one."
      )
    } else {
      checked <- format_checked_time(feed$last_polled_at)
      if (is.null(checked)) {
        "Not checked yet."
      } else {
        paste("Last checked", checked)
      }
    }
  )
}

feed_group_ids <- function(feed) {
  unlist(feed$group_ids, use.names = FALSE) %||% character()
}

feed_organization_control_ui <- function(
  feed = NULL,
  folders = character(),
  groups = NULL
) {
  if (is.null(feed)) {
    return(shiny::tags$p(
      class = "feed-tool-help",
      paste(
        "Feeds that need attention come first.",
        "Search for \u201carchived\u201d to restore a feed."
      )
    ))
  }

  if (identical(feed$status, "inactive")) {
    return(shiny::tagList(
      shiny::tags$p(
        "Archived. Restore this feed with its saved Groups and reading state."
      ),
      shiny::actionButton("restore_feed", "Restore feed")
    ))
  }

  shiny::tagList(
    shiny::textOutput(
      "managed_feed_url",
      container = \(...) shiny::tags$p(class = "feed-source-url", ...)
    ),
    if (identical(feed$source_kind %||% "subscription", "subscription")) {
      shiny::tagList(
        shiny::uiOutput("managed_feed_status"),
        bslib::input_task_button(
          "refresh_selected_feed",
          "Refresh this feed",
          auto_reset = FALSE
        )
      )
    },
    shiny::textInput(
      "feed_title",
      label = "Name in your Library",
      value = feed$title
    ),
    shiny::actionButton(
      "rename_feed",
      "Rename feed",
      class = "btn-rename-feed"
    ),
    if (identical(feed$source_kind %||% "subscription", "subscription")) {
      shiny::tagList(
        shiny::selectizeInput(
          "feed_groups",
          label = "Groups",
          choices = if (is.null(groups)) {
            character()
          } else {
            stats::setNames(groups$group_id, groups$name)
          },
          selected = feed_group_ids(feed),
          multiple = TRUE,
          options = list(closeAfterSelect = TRUE),
          width = "100%"
        ),
        shiny::actionButton("save_feed_groups", "Save Groups")
      )
    },
    if (identical(feed$source_kind %||% "subscription", "subscription")) {
      shiny::actionButton(
        "archive_feed",
        "Archive feed",
        class = "btn-archive-feed"
      )
    },
    shiny::tags$p(
      class = "feed-tool-help",
      if (identical(feed$source_kind %||% "subscription", "subscription")) {
        paste(
          "Archiving stops new stories. The ones you opened, starred, or saved",
          "stay in your Library, and you can restore the feed later."
        )
      } else {
        paste(
          "Pages you captured can't be archived.",
          "To delete one, open it and choose Delete."
        )
      }
    )
  )
}

feed_refresh_summary <- function(result) {
  if (identical(result$status, "error")) {
    return("Refresh stopped. Please try again.")
  }
  if (identical(result$status, "skipped_overlap")) {
    return("Another refresh is running. Try again shortly.")
  }
  if (!result$due_count) {
    return("There are no feeds to check here.")
  }
  added <- sum(vapply(result$outcomes, \(x) x$added_count, integer(1)))
  paste0(
    result$due_count,
    " feed",
    if (result$due_count == 1L) "" else "s",
    " checked \u00b7 ",
    added,
    " new stor",
    if (added == 1L) "y" else "ies",
    if (result$failed_count) {
      paste0(
        " \u00b7 ",
        result$failed_count,
        " failed. Retry failed feeds in Manage feeds."
      )
    } else {
      "."
    }
  )
}

parse_story_time <- function(value) {
  tryCatch(
    suppressWarnings(as.POSIXct(value, tz = "UTC")),
    error = function(error) as.POSIXct(NA)
  )
}

format_checked_time <- function(value, now = Sys.time()) {
  parsed <- parse_story_time(value)
  if (length(parsed) == 0L || is.na(parsed)) {
    return(NULL)
  }
  minutes <- floor(as.numeric(difftime(now, parsed, units = "mins")))
  ago <- function(count, unit) {
    paste(count, if (count == 1) unit else paste0(unit, "s"), "ago")
  }
  if (minutes < 1) {
    return("just now")
  }
  if (minutes < 60) {
    return(ago(minutes, "minute"))
  }
  if (minutes < 1440) {
    return(ago(floor(minutes / 60), "hour"))
  }
  if (minutes < 10080) {
    return(ago(floor(minutes / 1440), "day"))
  }
  paste("on", gsub(" +", " ", format(parsed, "%b %e, %Y")))
}

format_story_time <- function(value, now = Sys.time()) {
  parsed <- parse_story_time(value)
  if (length(parsed) == 0L || is.na(parsed)) {
    return("")
  }
  seconds <- as.numeric(difftime(now, parsed, units = "secs"))
  if (seconds < 3600) {
    return(paste0(max(1L, floor(seconds / 60)), "m"))
  }
  if (seconds < 86400) {
    return(paste0(floor(seconds / 3600), "h"))
  }
  if (seconds < 604800) {
    return(paste0(floor(seconds / 86400), "d"))
  }
  format(parsed, "%b %e")
}
