rill_copy_text_ui <- function(label) {
  shiny::tagList(
    shiny::tags$button(
      type = "button",
      class = "btn btn-sm btn-outline-secondary",
      `data-rill-copy-text` = "",
      label
    ),
    shiny::tags$span(class = "rill-copy-status", role = "status")
  )
}

# One button both focuses a pane and restores the layout, so it's always where
# the Reader last used it.
pane_focus_button <- function(pane, label) {
  icon_button(
    label,
    "arrows-angle-expand",
    class = "pane-focus",
    `data-rill-pane-focus` = pane,
    `data-label` = label,
    `aria-pressed` = "false"
  )
}

reader_pane_ui <- function(config) {
  bslib::layout_sidebar(
    shiny::tags$section(
      class = "reader-surface",
      `aria-label` = "Reading",
      shiny::uiOutput(
        "reader_toolbar",
        container = shiny::tags$div,
        class = "reader-toolbar-slot"
      ),
      shiny::tags$div(
        class = "reader-swipe-preview",
        `aria-hidden` = "true",
        shiny::tags$span(class = "swipe-arrow")
      ),
      shiny::tags$div(
        id = "rill-primary-surface",
        class = "reader-scroll",
        tabindex = "-1",
        shiny::uiOutput("reader_header", container = shiny::tags$div),
        shiny::uiOutput("changed_highlights", container = shiny::tags$div),
        shiny::tags$div(id = "passage-returns"),
        shiny::uiOutput("reader_body", container = shiny::tags$div),
        shiny::uiOutput("story_notes", container = shiny::tags$div),
        shiny::uiOutput("story_highlights", container = shiny::tags$div),
        passage_actions_ui(),
        highlight_actions_ui()
      ),
      queue_end_ui(),
      reader_note_template_ui(),
      notice_ui("reader-notice", "reader-undo", "Highlights and notes")
    ),
    sidebar = bslib::sidebar(
      shiny::tags$header(
        class = "reader-agent-header",
        shiny::tags$div(
          class = "reader-agent-heading",
          shiny::tags$h2(id = "reader-agent-title", "Ask Rill"),
          pane_focus_button("ask", "Focus Ask Rill"),
          icon_button(
            "Close Ask Rill",
            "x-lg",
            class = "reader-agent-close",
            onclick = "rillCloseAskRill()"
          )
        ),
        shiny::uiOutput(
          "reader_agent_context",
          container = shiny::tags$div,
          class = "reader-agent-context-slot"
        )
      ),
      shiny::uiOutput(
        "reader_agent_status",
        container = shiny::tags$div,
        class = "reader-agent-status-slot"
      ),
      shinychat::chat_ui(
        "reader_chat",
        greeting = ask_rill_greeting(),
        placeholder = "Ask about this story\u2026",
        height = "100%",
        fill = TRUE,
        enable_cancel = TRUE,
        allow_attachments = FALSE,
        footer = shiny::tags$span(
          paste0(
            if (isTRUE(config$reader_memory_enabled)) {
              paste(
                "Your questions, the story's text, your highlights and notes,",
                "your accepted Reader Memory, and what Rill looks up in your",
                "Library go to "
              )
            } else {
              paste(
                "Your questions, the story's text, your highlights and notes,",
                "and what Rill looks up in your Library go to "
              )
            },
            rill_agent_data_destination(
              config$agent_model,
              config$agent_base_url %||% ""
            ),
            "."
          )
        )
      ),
      shiny::uiOutput(
        "reader_feedback_actions",
        class = "reader-feedback-actions"
      ),
      id = "reader_agent_sidebar",
      class = "reader-agent-sidebar",
      width = "380px",
      position = "right",
      open = list(desktop = "closed", mobile = "closed"),
      resizable = TRUE,
      fillable = TRUE,
      padding = 0,
      gap = 0
    ),
    fillable = TRUE,
    fill = TRUE,
    border = FALSE,
    border_radius = FALSE,
    padding = 0,
    gap = 0,
    height = "100%"
  )
}

# A phone shows this after the last story in the queue. The browser fills it in,
# because it already has the queue.
queue_end_ui <- function() {
  shiny::tags$section(
    id = "queue-end",
    class = "queue-end",
    `aria-labelledby` = "queue-end-title",
    hidden = NA,
    rill_reading_otter("empty-otter"),
    shiny::tags$h1(id = "queue-end-title", tabindex = "-1"),
    shiny::tags$p(class = "queue-end-detail"),
    shiny::tags$button(
      type = "button",
      class = "queue-end-next",
      onclick = "rillOpenNextUnread()",
      shiny::tags$small("Next unread"),
      shiny::tags$strong(class = "queue-end-story"),
      bsicons::bs_icon("arrow-right")
    ),
    shiny::tags$div(
      class = "queue-end-actions",
      shiny::tags$button(
        type = "button",
        class = "btn btn-outline-secondary",
        onclick = "rillLeaveQueueEnd()",
        "Back to the story"
      ),
      shiny::tags$button(
        type = "button",
        class = "btn btn-outline-secondary",
        onclick = "rillOpenQueue()",
        "Open the queue"
      )
    )
  )
}

# One choice in a menu over the story. A phone shows the `short` label.
passage_action_ui <- function(label, icon, onclick, short = NULL, ...) {
  shiny::tags$button(
    type = "button",
    onclick = onclick,
    `aria-label` = label,
    ...,
    icon,
    shiny::tags$span(class = if (!is.null(short)) "label-long", label),
    if (!is.null(short)) shiny::tags$span(class = "label-short", short)
  )
}

# Appears beside text the Reader selects in a story.
passage_actions_ui <- function() {
  shiny::tags$div(
    id = "passage-actions",
    class = "passage-actions",
    role = "toolbar",
    `aria-label` = "Selected passage",
    hidden = NA,
    passage_action_ui(
      "Highlight",
      shiny::tags$span(class = "highlight-swatch", `aria-hidden` = "true"),
      "rillHighlight()",
      title = "Highlight (h)",
      `aria-keyshortcuts` = "h"
    ),
    passage_action_ui(
      "Add a note",
      bsicons::bs_icon("pencil"),
      "rillHighlight(true)",
      short = "Note"
    ),
    passage_action_ui(
      "Explain",
      bsicons::bs_icon("stars"),
      "rillAskAboutPassage('explain', this)"
    ),
    passage_action_ui(
      "Ask about this\u2026",
      bsicons::bs_icon("chat-left-quote"),
      "rillAskAboutPassage('ask', this)",
      short = "Ask\u2026"
    )
  )
}

entry_source_url <- function(entry, document) {
  source_url <- rill_document_original_source_url(document)
  if (is.na(source_url)) entry$url else source_url
}

reader_toolbar_ui <- function(
  entry,
  document,
  path = NULL,
  page = NULL
) {
  action <- function(label, icon, class = NULL, key = NULL, ...) {
    shiny::tags$button(
      type = "button",
      class = paste(c("reader-action", class), collapse = " "),
      title = if (is.null(key)) label else paste0(label, " (", key, ")"),
      `aria-keyshortcuts` = key,
      ...,
      bsicons::bs_icon(icon),
      shiny::tags$span(class = "tool-label", label)
    )
  }
  state_action <- function(
    id,
    label,
    icon,
    class = NULL,
    key = NULL,
    pressed = NULL
  ) {
    shiny::actionButton(
      id,
      shiny::tagList(
        bsicons::bs_icon(icon),
        shiny::tags$span(class = "tool-label", label)
      ),
      title = if (is.null(key)) label else paste0(label, " (", key, ")"),
      `aria-keyshortcuts` = key,
      `aria-pressed` = if (!is.null(pressed)) tolower(pressed),
      class = paste(
        c("reader-action", class, if (isTRUE(pressed)) "is-active"),
        collapse = " "
      )
    )
  }
  starred <- isTRUE(entry$starred)
  saved <- isTRUE(entry$saved)
  is_read <- store_scalar_string(as.character(entry$read_at %||% ""))

  shiny::tags$div(
    class = "reader-toolbar",
    `data-story` = entry$entry_id,
    role = "group",
    `aria-label` = "Story actions",
    if (!is.null(page)) {
      action(
        switch(page, newsletter = "Newsletter", highlights = "Highlights"),
        "arrow-left",
        class = "path-return",
        key = "Escape",
        onclick = switch(
          page,
          newsletter = "rillShowNewsletter()",
          highlights = "rillShowHighlights()"
        )
      )
    } else if (is.null(path)) {
      action(
        "Queue",
        "arrow-left",
        class = "queue-return",
        key = "Escape",
        onclick = "rillOpenQueue()"
      )
    } else {
      action(
        "Orientation",
        "arrow-left",
        class = "path-return",
        key = "Escape",
        onclick = "rillShowOrientation()"
      )
    },
    pane_focus_button("reading", "Focus Reading"),
    action(
      "Previous",
      "chevron-up",
      class = "reader-previous icon-only",
      key = "k",
      onclick = "rillMoveStory(-1)"
    ),
    action(
      "Next",
      "chevron-down",
      class = "reader-next icon-only",
      key = "j",
      onclick = "rillMoveStory(1)"
    ),
    if (length(path$picks)) {
      orientation_path_ui(path)
    } else {
      shiny::tags$span(class = "toolbar-gap")
    },
    story_notes_toggle_ui(),
    if (isTRUE(entry$library_access)) {
      shiny::tagList(
        state_action(
          if (is_read) "mark_unread" else "mark_read",
          if (is_read) "Mark unread" else "Mark read",
          if (is_read) "circle" else "check2-circle",
          class = "reader-read-state",
          key = "m"
        ),
        state_action(
          "toggle_star",
          if (starred) "Starred" else "Star",
          if (starred) "star-fill" else "star",
          key = "f",
          pressed = starred
        ),
        state_action(
          "toggle_save",
          if (saved) "Saved" else "Save",
          if (saved) "bookmark-fill" else "bookmark",
          key = "s",
          pressed = saved
        )
      )
    },
    shiny::tags$a(
      class = "reader-action original-link",
      href = entry_source_url(entry, document),
      target = "_blank",
      rel = "noopener noreferrer",
      title = "Original (o)",
      `aria-keyshortcuts` = "o",
      onclick = "rillTrack('open_original')",
      bsicons::bs_icon("box-arrow-up-right"),
      shiny::tags$span(class = "tool-label", "Original")
    ),
    text_settings_ui(),
    action(
      "Ask Rill",
      "chat-left-text",
      class = "reader-agent-trigger",
      `aria-controls` = "reader_agent_sidebar",
      `aria-expanded` = "false",
      onclick = "rillToggleAskRill(this)"
    )
  )
}

reader_article_header_ui <- function(
  entry,
  document,
  can_prepare = TRUE,
  preparation = "missing",
  older_copy = NULL
) {
  is_fallback <- identical(document$acquisition_method, "feed_fallback")
  reading_minutes <- max(
    1L,
    ceiling(as.integer(document$word_count %||% 0L) / 225)
  )
  source_name <- Find(
    store_scalar_string,
    list(document$site, entry$feed_title, "Source")
  )
  player <- feed_copy_player(document)
  copy <- reading_copy_label(document, player)
  ready <- identical(preparation, "ready")

  shiny::tags$header(
    class = "article-header",
    `data-story` = entry$entry_id,
    shiny::tags$p(
      class = "article-source",
      source_mark_ui(source_name),
      shiny::tags$a(
        href = entry_source_url(entry, document),
        target = "_blank",
        rel = "noopener noreferrer",
        source_name
      )
    ),
    shiny::tags$h1(document$title %||% entry$title),
    shiny::tags$div(
      class = "article-byline",
      if (
        store_scalar_string(document$author) &&
          !identical(document$author, source_name)
      ) {
        shiny::tags$span(document$author)
      },
      shiny::tags$span(format_story_time(entry$published_at)),
      if (is.null(player)) shiny::tags$span(paste(reading_minutes, "min read"))
    ),
    shiny::tags$div(
      class = "article-copy-status",
      title = "Details about this copy are at the end of the story.",
      shiny::tags$strong(copy$label),
      shiny::tags$span(
        class = "article-copy-producer",
        if (identical(older_copy, "newsletter")) {
          "The copy the newsletter used"
        } else if (identical(older_copy, "highlight")) {
          "The copy you highlighted"
        } else if (identical(older_copy, "answer")) {
          "The copy Rill's answer quotes"
        } else if (is_fallback && (is.null(player) || isTRUE(can_prepare))) {
          switch(
            preparation,
            ready = "Full article ready",
            running = "Fetching the full article\u2026",
            waiting = "Full article unavailable for now",
            copy$detail
          )
        } else {
          copy$detail
        }
      ),
      if (!is.null(older_copy) && isTRUE(entry$library_access)) {
        shiny::actionButton(
          "read_current_copy",
          "Read the current copy",
          class = "btn-prepare-today",
          title = switch(
            older_copy,
            highlight = "This story has changed since you highlighted it",
            answer = "This story has changed since Rill answered",
            "This story has changed since the newsletter was written"
          )
        )
      } else if (
        is_fallback && isTRUE(can_prepare) && isTRUE(entry$library_access)
      ) {
        shiny::actionButton(
          if (ready) "use_prepared_article" else "prepare_article",
          if (ready) "Load full article" else "Prepare full article",
          icon = bsicons::bs_icon("cloud-arrow-down"),
          class = "btn-prepare-today",
          disabled = preparation %in% c("running", "waiting"),
          title = if (ready) {
            "Replace the feed copy with the full article"
          } else {
            "Fetch the full article in the background"
          }
        )
      } else if (
        document$acquisition_method %in%
          private_acquisition_methods &&
          isTRUE(entry$library_access)
      ) {
        shiny::actionButton(
          "delete_capture",
          "Delete\u2026",
          class = "btn-prepare-today"
        )
      }
    )
  )
}

reader_document_ui <- function(
  document,
  entry_id,
  selection_surface,
  open_id = NULL
) {
  source_url <- rill_document_original_source_url(document)
  captured_at <- format(
    as.POSIXct(document$captured_at, tz = "UTC"),
    "%Y-%m-%d %H:%M UTC",
    tz = "UTC"
  )
  html <- render_document(document)
  player <- feed_copy_player(document, html)
  copy <- reading_copy_label(document, player)

  provenance <- bslib::accordion(
    bslib::accordion_panel(
      shiny::tagList(
        bsicons::bs_icon("info-circle"),
        "About this copy"
      ),
      shiny::tags$p(
        class = "reading-copy-limitations",
        rill_document_limitations(document, player)
      ),
      shiny::tags$dl(
        class = "reading-copy-metadata",
        shiny::tags$dt("Original source"),
        shiny::tags$dd(
          if (!is.na(source_url)) {
            shiny::tags$a(
              href = source_url,
              target = "_blank",
              rel = "noopener noreferrer",
              source_url
            )
          } else {
            "Unavailable"
          }
        ),
        shiny::tags$dt("Copy"),
        shiny::tags$dd(paste(copy$label, "\u00b7", copy$detail)),
        shiny::tags$dt("Saved"),
        shiny::tags$dd(captured_at),
        shiny::tags$dt("Copy ID"),
        shiny::tags$dd(shiny::tags$code(document$document_id))
      ),
      value = "reading-copy-provenance"
    ),
    open = FALSE,
    class = "reading-provenance"
  )

  shiny::tags$article(
    id = "reader-document",
    class = "reader-document",
    `data-entry-id` = entry_id,
    `data-document-id` = document$document_id,
    `data-title` = document$title,
    `data-open-id` = open_id,
    `data-selection-surface` = selection_surface,
    html,
    shiny::tags$footer(
      class = "article-footer",
      if (identical(selection_surface, "orientation")) {
        shiny::uiOutput("pick_rating", container = shiny::tags$div)
      },
      shiny::tags$button(
        type = "button",
        class = "next-story",
        onclick = "rillNextStory()",
        hidden = NA,
        shiny::tags$small("Next story"),
        shiny::tags$strong(class = "next-story-title"),
        bsicons::bs_icon("arrow-right")
      ),
      provenance
    )
  )
}

reader_agent_context_ui <- function(entry, document) {
  title <- document$title %||% entry$title
  shiny::tags$p(
    id = "reader-agent-context",
    class = "reader-agent-context",
    title = title,
    "Answers start from ",
    shiny::tags$strong(title)
  )
}

reading_copy_label <- function(document, player = feed_copy_player(document)) {
  producer <- document$producer %||% "an unknown tool"
  switch(
    document$acquisition_method %||% "",
    feed_fallback = list(
      label = "Feed copy",
      detail = player %||% "May be an excerpt"
    ),
    web_extraction = list(
      label = "Extracted copy",
      detail = paste("Made with", producer)
    ),
    browser_capture = list(
      label = "Captured copy",
      detail = paste("Sent by", producer)
    ),
    link_capture = list(
      label = "Captured copy",
      detail = "Added from a link preview"
    ),
    sample = list(label = "Demo copy", detail = "Bundled with Rill"),
    list(label = "Saved copy", detail = paste("Made by", producer))
  )
}
