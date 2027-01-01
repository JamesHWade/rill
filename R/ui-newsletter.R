# The newsletter's page: the issue, or what Rill needs before it can write one.

# `step` is what Rill is doing for the next issue, or NULL.
newsletter_ui <- function(
  state,
  step = NULL,
  timezone = "UTC",
  next_at = NULL,
  reconsidering = FALSE,
  rating = NULL
) {
  consent <- state$destination
  status <- consent$status
  asking <- reconsidering && status %in% c("off", "unconfirmed")
  issue <- if (!asking) state$issue
  content <- if (!is.null(issue)) {
    shiny::tagList(
      if (identical(status, "unavailable")) {
        newsletter_notice_ui("This is a sample. The demo doesn't use a model.")
      } else if (!is.null(step)) {
        newsletter_notice_ui(
          "Rill is writing a new issue.",
          newsletter_step_text(step),
          working = TRUE
        )
      } else if (!identical(status, "on")) {
        newsletter_off_notice_ui(consent)
      } else {
        newsletter_problem_ui(state$problem)
      },
      newsletter_issue_ui(
        issue,
        timezone,
        next_at,
        if (!is.null(rating)) newsletter_rating_ui(issue, rating, consent),
        always_on = consent$always_on
      ),
      newsletter_archive_ui(state$issues, issue$issue_id, timezone)
    )
  } else if (!is.null(step)) {
    newsletter_writing_ui(step)
  } else if (identical(status, "on")) {
    newsletter_none_ui(state$problem)
  } else {
    newsletter_invitation_ui(consent)
  }
  shiny::tags$div(
    id = "rill-newsletter",
    class = "newsletter",
    `data-issue-id` = issue$issue_id,
    content
  )
}

newsletter_day <- function(
  time,
  timezone,
  weekday = TRUE,
  now = Sys.time()
) {
  day <- format(time, if (weekday) "%A, %B %e" else "%B %e", tz = timezone)
  year <- \(time) format(time, "%Y", tz = timezone)
  if (year(time) != year(now)) {
    day <- paste0(day, ", ", year(time))
  }
  gsub(" +", " ", day)
}

# An issue --------------------------------------------------------------------

newsletter_issue_ui <- function(
  issue,
  timezone,
  next_at = NULL,
  rating = NULL,
  always_on = FALSE
) {
  writer <- newsletter_styles()[[issue$style]]
  shiny::tags$article(
    class = "newsletter-issue",
    `aria-labelledby` = "newsletter-title",
    shiny::tags$header(
      class = "newsletter-masthead",
      shiny::tags$p(
        class = "newsletter-date",
        shiny::tags$time(
          datetime = format(issue$written_at, "%Y-%m-%d", tz = timezone),
          newsletter_day(issue$written_at, timezone)
        )
      ),
      shiny::tags$h1(id = "newsletter-title", issue$title),
      shiny::tags$p(class = "newsletter-manner", "In the manner of ", writer)
    ),
    shiny::tags$div(
      class = "reader-document newsletter-body",
      newsletter_body_html(issue)
    ),
    rating,
    shiny::tags$footer(
      class = "newsletter-foot",
      newsletter_sources_ui(issue),
      newsletter_colophon_ui(issue, writer, timezone, next_at, always_on)
    )
  )
}

# The placeholder address keeps the links through the sanitizer, which drops
# anything that isn't a web address. No real site can have this name.
newsletter_placeholder <- "https://newsletter.invalid/"

newsletter_body_html <- function(issue) {
  sources <- stats::setNames(
    issue$sources,
    vapply(issue$sources, `[[`, "", "id")
  )
  # Only a link to one of the stories stays a link.
  markdown <- gsub(
    "\\[([^][]*)\\]\\((?!\\s*S[0-9]+\\s*\\))[^()]*\\)",
    "\\1",
    issue$body,
    perl = TRUE
  )
  markdown <- gsub(
    "\\[([^][]*)\\]\\(\\s*(S[0-9]+)\\s*\\)",
    paste0("[\\1](", newsletter_placeholder, "\\2)"),
    markdown
  )
  html <- sanitize_rendered_html(commonmark::markdown_html(markdown))
  html <- gsub("\\^([0-9]+)\\^", "<sup>\\1</sup>", html)
  page <- xml2::read_html(paste0("<div id='issue'>", html, "</div>"))
  root <- xml2::xml_find_first(page, "//*[@id='issue']")
  for (link in xml2::xml_find_all(root, ".//a")) {
    id <- sub(newsletter_placeholder, "", xml2::xml_attr(link, "href"))
    attributes <- newsletter_link_attributes(sources[[id]])
    if (is.null(attributes)) {
      xml2::xml_name(link) <- "span"
    }
    xml2::xml_attrs(link) <- attributes %||% character()
  }
  shiny::HTML(paste(as.character(xml2::xml_contents(root)), collapse = ""))
}

# A click opens the story in Rill, and newsletter.js leaves a click that asks
# for a new tab to the browser. NULL when there is nowhere to go.
newsletter_link_attributes <- function(source) {
  url <- tryCatch(
    document_http_url(source$url, "url"),
    error = \(error) NULL
  )
  if (is.null(url)) {
    return(NULL)
  }
  c(
    href = url,
    target = "_blank",
    rel = "noopener noreferrer",
    title = paste(c(source$title, source$site), collapse = " \u00b7 "),
    if (!is.null(source$document_id)) {
      c(
        `data-entry-id` = source$entry_id,
        `data-document-id` = source$document_id
      )
    }
  )
}

newsletter_sources_ui <- function(issue) {
  if (!length(issue$sources)) {
    return(NULL)
  }
  shiny::tags$section(
    class = "newsletter-sources",
    shiny::tags$h2("Stories in this issue"),
    shiny::tags$ul(lapply(issue$sources, function(source) {
      attributes <- newsletter_link_attributes(source)
      shiny::tags$li(
        if (is.null(attributes)) {
          source$title
        } else {
          do.call(shiny::tags$a, c(as.list(attributes), source$title))
        },
        shiny::tags$small(source$site)
      )
    }))
  )
}

newsletter_colophon_ui <- function(
  issue,
  writer,
  timezone,
  next_at = NULL,
  always_on = FALSE
) {
  if (is.null(issue$model)) {
    return(NULL)
  }
  count <- length(issue$sources)
  shiny::tags$div(
    class = "newsletter-colophon",
    shiny::tags$p(paste0(
      "Written by ",
      issue$model,
      " from ",
      count,
      " of the ",
      format(issue$story_count, big.mark = ","),
      " stories that came in after ",
      newsletter_day(issue$covers_from, timezone, weekday = FALSE),
      ". ",
      writer,
      " had nothing to do with it."
    )),
    shiny::tags$p(
      paste(
        "Rill checks that quotations are word for word and that links go to",
        "your stories. The rest can still be wrong, so follow the links."
      )
    ),
    if (!is.null(next_at)) {
      shiny::tags$p(paste0(
        "The next issue is due ",
        newsletter_day(next_at, timezone),
        if (isTRUE(always_on)) ", whether or not Rill is open",
        "."
      ))
    }
  )
}

newsletter_archive_ui <- function(issues, shown_id, timezone) {
  others <- Filter(\(issue) !identical(issue$issue_id, shown_id), issues)
  if (!length(others)) {
    return(NULL)
  }
  shiny::tags$nav(
    class = "newsletter-archive",
    `aria-labelledby` = "newsletter-archive-title",
    shiny::tags$h2(id = "newsletter-archive-title", "Other issues"),
    shiny::tags$ul(lapply(others, function(issue) {
      shiny::tags$li(
        shiny::tags$button(
          type = "button",
          onclick = "rillShowNewsletter(this.dataset.issueId)",
          `data-issue-id` = issue$issue_id,
          shiny::tags$span(issue$title),
          shiny::tags$small(paste(
            newsletter_day(issue$written_at, timezone, weekday = FALSE),
            newsletter_styles()[[issue$style]],
            sep = " \u00b7 "
          ))
        )
      )
    }))
  )
}

# Everything else -------------------------------------------------------------

newsletter_notice_ui <- function(..., action = NULL, working = FALSE) {
  shiny::tags$div(
    class = paste("newsletter-notice", if (working) "is-working"),
    role = "status",
    if (working) newsletter_pen_ui(),
    shiny::tags$div(lapply(Filter(Negate(is.null), list(...)), shiny::tags$p)),
    action
  )
}

newsletter_write_button <- function(label, class = "btn-outline-secondary") {
  shiny::actionButton("newsletter_write", label, class = class)
}

newsletter_off_notice_ui <- function(consent) {
  newsletter_notice_ui(
    if (identical(consent$status, "off")) {
      "The newsletter is off, so there are no new issues."
    } else {
      "The model provider changed, so there are no new issues for now."
    },
    action = if (is.null(consent$missing)) {
      shiny::actionButton(
        "newsletter_reconsider",
        "Turn it on again",
        class = "btn-outline-secondary"
      )
    }
  )
}

newsletter_problem_ui <- function(problem) {
  if (!is.null(problem)) {
    newsletter_notice_ui(
      if (!identical(problem$kind, "failed")) "There's no new issue this week.",
      problem$message,
      action = newsletter_write_button(newsletter_ask_label(problem))
    )
  }
}

newsletter_ask_label <- function(problem) {
  switch(
    problem$kind %||% "none",
    failed = "Try again",
    skipped = "Try another writer",
    quiet = "Check again",
    none = "Write one now"
  )
}

newsletter_step_text <- function(step) {
  switch(
    step,
    pick = "Choosing from the week's titles",
    write = "Writing from the stories it chose",
    edit = "Checking the draft against the stories",
    "Getting started"
  )
}

newsletter_writing_ui <- function(step) {
  shiny::tags$section(
    class = "newsletter-message is-working",
    newsletter_pen_ui(),
    shiny::tags$h1("Writing your first issue"),
    shiny::tags$p(
      class = "newsletter-step",
      role = "status",
      newsletter_step_text(step)
    ),
    shiny::tags$p("This takes a few minutes. You can keep reading meanwhile.")
  )
}

# Lines that write themselves while Rill works.
newsletter_pen_ui <- function() {
  shiny::tags$svg(
    class = "newsletter-pen",
    viewBox = "0 0 120 52",
    `aria-hidden` = "true",
    shiny::tags$path(
      d = "M4 10Q12 2 20 10T36 10T52 10T68 10T84 10T100 10T116 10"
    ),
    shiny::tags$path(d = "M4 27Q12 19 20 27T36 27T52 27T68 27T84 27T100 27"),
    shiny::tags$path(d = "M4 44Q12 36 20 44T36 44T52 44T68 44")
  )
}

newsletter_none_ui <- function(problem) {
  failed <- identical(problem$kind, "failed")
  shiny::tags$section(
    class = "newsletter-message",
    shiny::tags$h1(
      if (failed) "No issue yet" else "Nothing to send this week"
    ),
    shiny::tags$p(
      role = "status",
      problem$message %||% "Rill hasn't written an issue yet."
    ),
    newsletter_write_button(
      newsletter_ask_label(problem),
      class = "btn-primary"
    )
  )
}

newsletter_disclosure <- function(destination) {
  list(
    sent = paste0(
      "Once a week, the title, site and length of every story that came in, up ",
      "to ",
      newsletter_story_limit(),
      ". Then the text of up to 14 that ",
      destination$name,
      " picks from those. The week's highlights and your notes on them, to ",
      "show what caught your eye. If you rate an issue, your choice and the ",
      "titles in it, for 60 days."
    ),
    kept = paste(
      "Which stories you've read, starred or saved, your questions, Reader",
      "Memory, and any reasons or comments you add to a rating."
    ),
    outside = if (identical(destination$kind, "external")) {
      paste0(
        destination$name,
        " runs outside this Rill installation, so Rill can't control whether ",
        "it keeps or trains on this text. Your agreement with ",
        destination$name,
        " does."
      )
    }
  )
}

newsletter_invitation_ui <- function(consent) {
  destination <- consent$destination
  disclosure <- newsletter_disclosure(destination)
  writers <- unname(newsletter_styles())
  shiny::tags$section(
    class = "orientation-canvas orientation-invite",
    `aria-labelledby` = "newsletter-invite-title",
    shiny::tags$img(
      class = "orientation-invite-otter",
      src = "rill-assets/rill-otter-reading.png",
      alt = ""
    ),
    shiny::tags$div(
      shiny::tags$h1(
        id = "newsletter-invite-title",
        "Get a weekly letter about your feeds"
      ),
      shiny::tags$p(
        class = "orientation-invite-lede",
        paste0(
          "Rill picks a few stories you might have missed and writes about ",
          "them, each week in the manner of a different writer: ",
          paste(utils::head(writers, -1L), collapse = ", "),
          " or ",
          utils::tail(writers, 1L),
          ". A week without good stories gets no letter.",
          if (isTRUE(consent$always_on)) {
            paste(
              " Rill writes early on Sunday, whether or not you have it open."
            )
          }
        )
      ),
      if (is.null(consent$missing)) {
        shiny::tagList(
          shiny::tags$div(
            class = "orientation-split",
            shiny::tags$section(
              shiny::tags$h2(paste("Goes to", destination$name)),
              shiny::tags$p(disclosure$sent),
              data_destination_endpoint_ui(destination)
            ),
            shiny::tags$section(
              shiny::tags$h2("Stays in Rill"),
              shiny::tags$p(disclosure$kept)
            )
          ),
          if (!is.null(disclosure$outside)) {
            shiny::tags$p(
              class = "orientation-invite-fine",
              disclosure$outside,
              " ",
              data_policy_link_ui(
                destination,
                "Read the provider's data policy (opens in a new tab)"
              )
            )
          },
          shiny::tags$div(
            class = "orientation-actions",
            shiny::actionButton(
              "newsletter_start",
              paste("Turn on with", destination$name),
              class = "btn-primary"
            ),
            shiny::tags$span(
              class = "orientation-invite-fine",
              "The first issue takes a few minutes."
            )
          )
        )
      } else {
        newsletter_notice_ui(newsletter_missing_text(consent))
      }
    )
  )
}

newsletter_missing_text <- function(consent) {
  switch(
    consent$missing,
    RILL_AGENT_BASE_URL = paste(
      "Rill can't write a newsletter yet. Set RILL_AGENT_BASE_URL to the",
      "model's endpoint."
    ),
    RILL_AGENT_POLICY_URL = paste0(
      "Rill can't write a newsletter yet. Set RILL_AGENT_POLICY_URL to ",
      consent$destination$name,
      "'s data policy."
    )
  )
}

newsletter_destination_settings_ui <- function(consent) {
  destination <- consent$destination
  setup <- shiny::tags$button(
    type = "button",
    class = "btn btn-sm btn-outline-secondary",
    onclick = "rillShowNewsletter()",
    "Set up the newsletter"
  )
  data_destination_settings_ui(
    "newsletter",
    destination,
    status = switch(
      consent$status,
      on = "Newsletter on",
      off = "Newsletter off",
      unconfirmed = "Not set up",
      unavailable = "Demo sample",
      unconfigured = if (consent$missing == "RILL_AGENT_BASE_URL") {
        "Endpoint needed"
      } else {
        "Policy link needed"
      }
    ),
    explanation = if (identical(consent$status, "unavailable")) {
      "The demo shows a fixed sample. Nothing is sent to a model."
    } else if (!is.null(consent$missing)) {
      newsletter_missing_text(consent)
    } else if (identical(destination$kind, "installation")) {
      "Runs inside this Rill installation."
    } else {
      paste0(
        "Each week, sends the titles of new stories, the text of a few, and ",
        "your highlights and notes to ",
        destination$label,
        ", outside this installation."
      )
    },
    caveat = identical(destination$kind, "external") &&
      !identical(consent$status, "unavailable"),
    action = switch(
      consent$status,
      on = shiny::actionButton(
        "newsletter_disable",
        "Turn off the newsletter",
        class = "btn-sm btn-outline-secondary"
      ),
      off = ,
      unconfirmed = setup
    )
  )
}
