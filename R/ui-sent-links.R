# A link that the Reader sent and Rill has no text for (ADR 0033). What Rill says
# about it is in the header, outside `#reader-document`, so nobody can highlight
# or quote it as the page's words.

sent_link_reasons <- c(
  blocked = "The site didn't let Rill in. It may want you to sign in.",
  missing = "The site says there's no such page.",
  file = "It's a file, and Rill reads only web pages.",
  no_article = "Rill couldn't find an article on the page.",
  too_long = "The page is longer than Rill can fetch.",
  private = "The link leads to an address that isn't public.",
  port = "Its address names a port, and Rill opens only the usual ones.",
  busy = "The site was too busy to answer.",
  unreachable = "Rill couldn't reach the site."
)

# A browser can read these pages, even when Rill can't.
sent_link_browser_reasons <- c(
  "blocked",
  "no_article",
  "too_long",
  "port",
  "busy",
  "unreachable"
)

sent_link_status <- function(link, now = Sys.time()) {
  state <- sent_link_state(link, now)
  reason <- if (store_scalar_string(link$reason)) {
    sent_link_reasons[link$reason]
  }
  if (is.null(reason) || is.na(reason)) {
    reason <- if (identical(state, "stopped")) "Rill couldn't get the page."
  }
  # A first try needs no explanation, and neither does one under way.
  trying <- identical(state, "fetching") || is.null(reason)
  list(
    fetching = identical(state, "fetching"),
    text = if (trying) {
      "Rill is getting the text of this page\u2026"
    } else {
      paste(
        "Rill doesn't have the text of this page.",
        reason,
        if (identical(state, "waiting")) "Rill will try again within the hour."
      )
    },
    hint = if (!trying && isTRUE(link$reason %in% sent_link_browser_reasons)) {
      paste(
        "To read it here, open it in Chrome and choose Save to Rill in the",
        "toolbar."
      )
    }
  )
}

sent_link_header_ui <- function(entry, link, now = Sys.time()) {
  status <- sent_link_status(link, now)
  host <- link_preview_host(entry$url)
  sent <- format_story_time(entry$inserted_at, now)
  shiny::tags$header(
    class = "article-header link-without-text",
    `data-story` = entry$entry_id,
    shiny::tags$p(
      class = "article-source",
      source_mark_ui(host),
      shiny::tags$a(
        href = entry$url,
        target = "_blank",
        rel = "noopener noreferrer",
        host
      )
    ),
    shiny::tags$h1(entry$title),
    shiny::tags$div(
      class = "article-byline",
      shiny::tags$span(paste0(
        "Sent ",
        sent,
        if (grepl("^[0-9]+[mhd]$", sent)) " ago"
      ))
    ),
    shiny::tags$p(class = "link-status", role = "status", status$text),
    if (!is.null(status$hint)) {
      shiny::tags$p(class = "link-hint", status$hint)
    },
    shiny::tags$div(
      class = "link-actions",
      shiny::tags$a(
        class = "btn btn-primary",
        href = entry$url,
        target = "_blank",
        rel = "noopener noreferrer",
        onclick = "rillTrack('open_original')",
        "Open original",
        bsicons::bs_icon("box-arrow-up-right")
      ),
      if (!status$fetching) {
        shiny::actionButton(
          "retry_link",
          "Try again",
          class = "btn-outline-secondary"
        )
      },
      shiny::actionButton(
        "delete_capture",
        "Delete\u2026",
        class = "btn-outline-secondary"
      )
    )
  )
}

# The page finds the open story by this element. It has no Document to name.
sent_link_body_ui <- function(entry, selection_surface, open_id = NULL) {
  shiny::tags$article(
    id = "reader-document",
    class = "reader-document",
    `data-entry-id` = entry$entry_id,
    `data-title` = entry$title,
    `data-open-id` = open_id,
    `data-selection-surface` = selection_surface,
    shiny::tags$footer(class = "article-footer", next_story_ui())
  )
}

# Gives the open page its link as last seen. `arrived()` runs when there's news
# of the story itself: its text, a better title, or that it was deleted.
sent_link_watch <- function(
  session,
  store,
  reader_id,
  entry_id,
  copy,
  arrived
) {
  seen <- shiny::reactiveVal(NULL)
  shiny::observe({
    id <- entry_id()
    if (is.null(id) || !is.null(copy())) {
      seen(NULL)
      return()
    }
    found <- tryCatch(
      {
        link <- store_get_sent_link(store, reader_id, id)
        # The text, or a deletion from another page, can come before the first
        # look.
        settled <- is.null(link) &&
          (!is.null(store_get_document(store, reader_id, id)) ||
            is.null(store_get_entry(store, reader_id, id)))
        list(link = link, settled = settled)
      },
      error = function(error) NULL
    )
    # An error here would end the session. The next look may go better.
    if (is.null(found)) {
      shiny::invalidateLater(30000, session)
      return()
    }
    link <- found$link
    if (is.null(link)) {
      if (found$settled) {
        arrived(id)
      }
      return()
    }
    # Most pages take a few seconds. After a failure, the next try is far off.
    soon <- is.na(link$reason) || identical(sent_link_state(link), "fetching")
    shiny::invalidateLater(if (soon) 2000 else 30000, session)
    last <- shiny::isolate(seen())
    seen(link)
    # A failed try can still tell what the page is called.
    if (identical(last$entry_id, id) && !identical(last, link)) {
      arrived(id)
    }
  })
  seen
}

sent_link_form_ui <- function() {
  shiny::tags$div(
    shiny::tags$h3("Save a link"),
    shiny::tags$label(
      class = "visually-hidden",
      `for` = "new_link_url",
      "Address of a page"
    ),
    shiny::textInput(
      "new_link_url",
      label = NULL,
      placeholder = "Page to read, such as example.com/story"
    ),
    shiny::actionButton(
      "save_link",
      "Save link",
      class = "btn-primary btn-add-feed"
    )
  )
}
