# The Highlights page. highlights.js lets the Reader edit and remove from it, as
# in a story.

# `kind` says what there is to show: "some", "none", or "problem". The list, its
# count, and the file come apart from the page, so a search keeps its place.
# `reader` keeps an unsaved note from showing to someone else, as in a story.
highlights_page_ui <- function(kind, reader, query = "") {
  unsaved <- shiny::tags$section(
    class = "unsaved-notes",
    `aria-labelledby` = "unsaved-notes-title",
    `data-reader` = digest::digest(reader, algo = "xxhash64"),
    hidden = NA,
    shiny::tags$h2(id = "unsaved-notes-title", "Not saved yet")
  )
  content <- switch(
    kind,
    some = shiny::tagList(
      shiny::tags$header(
        class = "highlights-head",
        shiny::tags$h1("Highlights"),
        shiny::tags$p(
          `aria-live` = "polite",
          shiny::textOutput("highlights_count", inline = TRUE)
        ),
        shiny::tags$p(
          class = "highlights-uses",
          shiny::textOutput("highlights_uses", inline = TRUE)
        ),
        shiny::tags$div(
          class = "highlights-tools",
          shiny::tags$div(
            class = "highlights-search",
            role = "search",
            bsicons::bs_icon("search"),
            highlights_search_ui(query)
          ),
          shiny::downloadButton(
            "download_highlights",
            "Download",
            class = "highlights-download",
            icon = bsicons::bs_icon("download"),
            title = "Save these as a Markdown file"
          )
        )
      ),
      shiny::uiOutput("reading_question"),
      unsaved,
      shiny::uiOutput("highlights_list")
    ),
    none = highlights_message_ui(
      "Nothing highlighted yet",
      shiny::tags$p(
        "Select some text in a story, then choose ",
        shiny::tags$strong("Highlight"),
        " or ",
        shiny::tags$strong("Add a note", .noWS = "after"),
        ". The passages you keep are listed here."
      )
    ),
    problem = highlights_message_ui(
      "Rill couldn\u2019t get your highlights",
      shiny::actionButton("retry_highlights", "Try again")
    )
  )
  shiny::tags$div(
    id = "rill-highlights",
    class = "highlights",
    content,
    if (kind == "none") shiny::uiOutput("reading_question"),
    if (kind != "some") unsaved
  )
}

highlights_search_ui <- function(query) {
  field <- shiny::textInput(
    "highlight_search",
    label = NULL,
    value = query,
    placeholder = "Search highlights and notes"
  )
  htmltools::tagQuery(field)$find("input")$removeAttrs("type")$addAttrs(
    type = "search",
    `aria-label` = "Search highlights and notes",
    autocomplete = "off",
    enterkeyhint = "search",
    maxlength = search_query_limit
  )$allTags()
}

highlights_message_ui <- function(title, ...) {
  shiny::tags$div(
    class = "highlights-message",
    shiny::tags$img(
      src = "rill-assets/rill-otter-reading.png",
      alt = ""
    ),
    shiny::tags$h1(title),
    ...
  )
}

# Says when they leave Rill, for a Reader who has agreed to it.
highlight_uses_text <- function(questions, newsletter) {
  when <- c(
    if (identical(questions$status, "allowed")) {
      "when you ask about their story"
    },
    if (identical(newsletter$status, "on")) "each week for your newsletter"
  )
  if (length(when)) {
    paste0(
      "They go to ",
      questions$destination$name,
      " ",
      paste(when, collapse = " and "),
      "."
    )
  }
}

highlights_count_text <- function(listed, all, query = "") {
  passages <- count_highlights(all)
  if (nzchar(query)) {
    return(sprintf(
      "%d of %s",
      count_highlights(listed),
      passage_count(passages)
    ))
  }
  sprintf(
    "%s from %s",
    passage_count(passages),
    if (length(all) == 1L) "1 story" else sprintf("%d stories", length(all))
  )
}

passage_count <- function(count) {
  if (count == 1L) "1 passage" else sprintf("%d passages", count)
}

highlights_list_ui <- function(
  stories,
  timezone = "UTC",
  now = Sys.time()
) {
  if (!length(stories)) {
    return(shiny::tags$p(
      class = "highlights-unmatched",
      "None of your highlights match."
    ))
  }
  shiny::tags$div(
    class = "highlights-list",
    lapply(stories, highlighted_story_ui, timezone = timezone, now = now)
  )
}

highlighted_story_ui <- function(story, timezone, now) {
  title_id <- paste0("highlighted-", story$entry_id)
  about <- c(story$site, story$author)
  shiny::tags$section(
    class = "highlighted-story",
    `aria-labelledby` = title_id,
    shiny::tags$h2(
      id = title_id,
      shiny::tags$button(
        type = "button",
        `data-entry-id` = story$entry_id,
        `data-highlight-id` = story$highlights[[1L]]$highlight_id,
        story$title
      )
    ),
    shiny::tags$p(
      class = "highlighted-story-source",
      paste(unique(about[nzchar(about)]), collapse = " \u00b7 ")
    ),
    lapply(story$highlights, function(highlight) {
      highlight_row_ui(highlight, timezone, now)
    })
  )
}

highlight_row_ui <- function(highlight, timezone, now) {
  noted <- !is.null(highlight$note)
  shiny::tags$div(
    class = "highlight-row",
    `data-row` = highlight$highlight_id,
    `data-document-id` = highlight$document_id,
    `data-occurrence` = highlight$occurrence,
    shiny::tags$button(
      type = "button",
      class = "highlight-row-passage",
      `data-entry-id` = highlight$entry_id,
      `data-highlight-id` = highlight$highlight_id,
      shiny::tags$span(highlight$passage)
    ),
    shiny::tags$p(
      class = "highlight-row-note",
      hidden = if (!noted) NA,
      highlight$note
    ),
    shiny::tags$div(
      class = "highlight-row-actions",
      shiny::tags$time(
        datetime = format(highlight$created_at, "%Y-%m-%d", tz = timezone),
        highlight_day(highlight$created_at, timezone, now)
      ),
      shiny::tags$button(
        type = "button",
        `data-row-action` = "note",
        if (noted) "Edit note" else "Add a note"
      ),
      shiny::tags$button(
        type = "button",
        `data-row-action` = "remove",
        "Remove"
      )
    )
  )
}

highlight_day <- function(time, timezone, now = Sys.time()) {
  day <- \(time) as.Date(format(time, "%Y-%m-%d", tz = timezone))
  ago <- as.integer(day(now) - day(time))
  if (ago == 0L) {
    "Today"
  } else if (ago == 1L) {
    "Yesterday"
  } else if (ago %in% 2:6) {
    format(time, "%A", tz = timezone)
  } else {
    newsletter_day(time, timezone, weekday = FALSE, now = now)
  }
}
