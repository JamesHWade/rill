orientation_destination_settings_ui <- function(state) {
  destination <- state$destination
  status <- if (isTRUE(state$demo_mode)) {
    "Demo sample"
  } else if (!isTRUE(state$available)) {
    "Orientation off"
  } else if (isTRUE(state$needs_endpoint_configuration)) {
    "Endpoint needed"
  } else if (isTRUE(state$needs_configuration)) {
    "Policy link needed"
  } else if (isTRUE(state$enabled)) {
    "Orientation on"
  } else if (isTRUE(state$needs_confirmation)) {
    "Confirmation needed"
  } else {
    "Orientation off"
  }
  locality <- if (identical(destination$kind, "installation")) {
    "Runs inside this Rill installation."
  } else {
    paste0(
      "Sends story text to ",
      destination$label,
      ", outside this installation."
    )
  }

  data_destination_settings_ui(
    "orientation",
    destination,
    status = status,
    explanation = if (isTRUE(state$demo_mode)) {
      "The demo shows a fixed sample. No story text is sent to a model."
    } else if (!isTRUE(state$available)) {
      paste(
        "This installation hasn't turned on Orientation.",
        "Reading and Ask Rill still work."
      )
    } else if (isTRUE(state$needs_endpoint_configuration)) {
      paste(
        "Set RILL_AGENT_BASE_URL to the model's endpoint before turning",
        "on Orientation."
      )
    } else if (isTRUE(state$needs_configuration)) {
      paste(
        "Set RILL_AGENT_POLICY_URL to the provider's data policy before",
        "turning on Orientation."
      )
    } else {
      locality
    },
    caveat = identical(destination$kind, "external") &&
      !isTRUE(state$demo_mode),
    action = if (
      isTRUE(state$available) &&
        !isTRUE(state$demo_mode) &&
        !isTRUE(state$needs_configuration)
    ) {
      if (isTRUE(state$enabled)) {
        shiny::actionButton(
          "orientation_disable",
          "Turn off Orientation",
          class = "btn-sm btn-outline-secondary"
        )
      } else {
        shiny::actionButton(
          "orientation_enable",
          "Turn on Orientation",
          class = "btn-sm btn-outline-secondary"
        )
      }
    }
  )
}

# What turning Orientation on means. The dialog and the page say the same thing.
orientation_disclosure <- function(destination) {
  list(
    sent = paste0(
      "Each time Orientation updates, Rill sends ",
      destination$label,
      " the titles of your unread stories, up to ",
      orientation_candidate_limit(),
      ", and the text of the newest ",
      rill_orientation_text_count(),
      " and of any it stops to read. That tells the provider which of those ",
      "stories you haven't read."
    ),
    ratings = paste(
      "If you ask for more or less like a pick, or mark a note as not",
      "useful, later updates include that choice with the story's title or",
      "the note. If you say how an Orientation did, they include your answers,",
      "the titles of its picks, and what you wrote. You can take any of it back."
    ),
    kept = paste(
      "Rill doesn't send the rest of your Library, your reading history,",
      "your highlights and notes, Reader Memory, or any credentials."
    ),
    outside = paste0(
      destination$name,
      " runs outside this Rill installation, so Rill can't control whether ",
      "it keeps or trains on this text. Your agreement with ",
      destination$name,
      " does."
    )
  )
}

orientation_policy_link_ui <- function(destination) {
  data_policy_link_ui(
    destination,
    "Read the provider's data policy (opens in a new tab)"
  )
}

orientation_destination_confirmation_ui <- function(state) {
  destination <- state$destination
  if (!isTRUE(state$policy_ready) || is.na(destination$policy_url)) {
    cli::cli_abort(
      "Orientation needs a link to the provider's data policy.",
      class = "rill_orientation_policy_required"
    )
  }
  title_id <- "orientation-confirmation-title"
  disclosure <- orientation_disclosure(destination)
  modal <- shiny::modalDialog(
    title = shiny::tags$span(
      id = title_id,
      "Turn on Orientation?"
    ),
    easyClose = TRUE,
    size = "m",
    shiny::tags$p(disclosure$sent),
    shiny::tags$p(disclosure$kept),
    shiny::tags$p(disclosure$ratings),
    shiny::tags$p(orientation_policy_link_ui(destination)),
    shiny::tags$p(disclosure$outside),
    footer = shiny::tagList(
      shiny::modalButton("Not now"),
      shiny::actionButton(
        "orientation_confirm",
        paste("Turn on with", destination$name),
        class = "btn-primary"
      )
    )
  )
  htmltools::tagQuery(modal)$addAttrs(
    role = "dialog",
    `aria-labelledby` = title_id,
    `data-rill-destination-confirmation` = "orientation"
  )$allTags()
}

# With a pick still open, the picks stay while Rill looks again. `verdict` has
# the questions about this Orientation, and what it was told. `held` says that
# the Reader has started it, and `waiting` has the picks that came since.
orientation_ui <- function(
  orientation,
  candidates,
  preparing = FALSE,
  processing_note = NULL,
  failure = NULL,
  verdict = NULL,
  unread_total = NULL,
  can_look_again = FALSE,
  destination = NULL,
  held = FALSE,
  waiting = NULL
) {
  unread_total <- as.integer(
    unread_total %||% orientation_unread_total(candidates)
  )
  picks <- orientation$picks %||% list()
  open <- orientation_open_picks(picks)
  if (preparing && !length(open)) {
    return(orientation_looking_ui(candidates, processing_note))
  }
  if (is.null(orientation)) {
    if (isTRUE(destination$needs_confirmation) && is.null(failure)) {
      return(orientation_invitation_ui(
        destination$destination,
        processing_note
      ))
    }
    return(orientation_empty_ui(failure, processing_note))
  }

  themes <- orientation_live_themes(
    orientation$themes %||% list(),
    candidates,
    open
  )
  basis <- orientation_evaluated_basis(
    orientation,
    orientation_boundary(candidates),
    preparing
  )
  rest <- shiny::tagList(
    orientation_themes_ui(themes, candidates),
    orientation_totals_ui(orientation, candidates, unread_total, themes)
  )

  shiny::tags$section(
    id = if (length(picks) || length(themes)) "rill-orientation",
    class = "orientation-canvas",
    `aria-labelledby` = "orientation-title",
    orientation_notice_ui(failure, kept = length(picks) > 0L),
    if (isTRUE(destination$outgrown)) {
      orientation_outgrown_ui(destination$destination)
    },
    if (length(open)) {
      shiny::tags$div(
        class = "stream",
        `data-stream` = NA,
        orientation_river_ui(),
        shiny::tags$header(
          class = "stream-spring",
          shiny::tags$h1(id = "orientation-title", orientation$question),
          verdict$told,
          basis,
          orientation_stay_ui(
            orientation,
            waiting,
            arrived = if (held && can_look_again && !preparing) {
              length(orientation_arrivals(orientation, candidates))
            }
          )
        ),
        orientation_picks_ui(picks, orientation),
        shiny::tags$div(class = "stream-mouth", verdict$questions, rest),
        orientation_otter_ui()
      )
    } else {
      shiny::tagList(
        orientation_rest_ui(
          orientation,
          picks,
          basis,
          can_look_again,
          verdict,
          waiting
        ),
        if (length(picks)) {
          shiny::tags$section(
            class = "orientation-finished",
            `aria-label` = "The picks you finished",
            orientation_picks_ui(picks, orientation)
          )
        },
        rest
      )
    },
    orientation_foot_ui(processing_note),
    if (length(open)) {
      shiny::tags$p(
        class = "visually-hidden orientation-live-status",
        role = "status",
        `aria-live` = "polite",
        orientation$status
      )
    }
  )
}

# Orientation has a page of its own, and it goes on under a pick that the Reader
# has open. `after` is that pick's card, or NULL on the page. Under a story, the
# headings are one level down.
orientation_section_ui <- function(after, ..., class = NULL) {
  page <- is.null(after)
  shiny::tags$section(
    id = if (page) "rill-orientation" else "stream-after",
    class = paste(
      c("orientation-canvas", if (!page) "stream-after", class),
      collapse = " "
    ),
    `data-after` = after,
    `aria-labelledby` = if (page) "orientation-title" else "stream-after-title",
    ...
  )
}

orientation_heading_ui <- function(after, ...) {
  if (is.null(after)) {
    shiny::tags$h1(id = "orientation-title", ...)
  } else {
    shiny::tags$h2(id = "stream-after-title", tabindex = "-1", ...)
  }
}

# The rest of the stream, under the pick that the Reader has open, so one story
# leads to the next. It starts with the pick that comes after this one and goes
# round to the earlier ones. Picks they've read aren't here, and the page with
# all of them has the topics and totals until no pick is left.
orientation_after_ui <- function(
  orientation,
  candidates,
  provenance,
  preparing = FALSE,
  processing_note = NULL,
  failure = NULL,
  verdict = NULL,
  can_look_again = FALSE,
  waiting = NULL
) {
  if (is.null(orientation) || is.null(provenance)) {
    return(NULL)
  }
  after <- provenance$card_id
  picks <- orientation$picks %||% list()
  order <- orientation_after_order(orientation, provenance)
  if (length(orientation_open_picks(picks[order]))) {
    return(orientation_section_ui(
      after,
      orientation_notice_ui(failure, kept = TRUE),
      shiny::tags$div(
        class = "stream",
        `data-stream` = NA,
        orientation_river_ui(),
        shiny::tags$header(
          class = "stream-spring",
          orientation_heading_ui(
            after,
            if (is.null(orientation_open_card(orientation, provenance))) {
              "New in the stream"
            } else {
              "Next in the stream"
            }
          )
        ),
        orientation_picks_ui(picks, orientation, order, after = after),
        shiny::tags$div(
          class = "stream-mouth",
          orientation_stay_ui(orientation, waiting),
          shiny::tags$button(
            type = "button",
            class = "orientation-text-button",
            onclick = "rillShowOrientation()",
            "All picks and topics"
          )
        ),
        orientation_otter_ui()
      ),
      orientation_foot_ui(processing_note)
    ))
  }
  if (preparing) {
    return(orientation_looking_ui(candidates, processing_note, after = after))
  }

  themes <- orientation_live_themes(
    orientation$themes %||% list(),
    candidates,
    orientation_open_picks(picks)
  )
  orientation_section_ui(
    after,
    orientation_notice_ui(failure),
    orientation_rest_ui(
      orientation,
      picks,
      orientation_evaluated_basis(
        orientation,
        orientation_boundary(candidates)
      ),
      can_look_again,
      verdict,
      waiting,
      after = after
    ),
    # Undo stays where the Reader can reach it.
    if (length(order)) {
      shiny::tags$section(
        class = "orientation-finished",
        `aria-label` = "The picks you passed on",
        orientation_picks_ui(picks, orientation, order, after = after)
      )
    },
    orientation_themes_ui(themes, candidates),
    orientation_totals_ui(
      orientation,
      candidates,
      orientation_unread_total(candidates),
      themes
    ),
    orientation_foot_ui(processing_note)
  )
}

# The picks to show under an open one, by their place on the page: the ones after
# it, and then the ones before. A pick that was passed on stays, with its Undo.
orientation_after_order <- function(orientation, provenance) {
  picks <- orientation$picks %||% list()
  here <- match(
    orientation_open_card(orientation, provenance) %||% NA_character_,
    vapply(picks, `[[`, character(1), "card_id")
  )
  order <- seq_along(picks)
  if (!is.na(here)) {
    order <- c(order[order > here], order[order < here])
  }
  Filter(\(index) !identical(picks[[index]]$state, "read"), order)
}

orientation_empty_ui <- function(failure = NULL, processing_note = NULL) {
  shiny::tags$section(
    class = "orientation-canvas orientation-quiet",
    `aria-labelledby` = "orientation-title",
    rill_reading_otter("welcome-otter"),
    shiny::tags$h1(id = "orientation-title", "Choose something worth reading"),
    orientation_failure_ui(failure %||% "No picks yet."),
    orientation_retry_button(failure, "retry_orientation"),
    orientation_processing_ui(processing_note),
    orientation_browse_button()
  )
}

# The Reader decides here, with everything the dialog says in view. "Not now"
# is remembered on this device, and shows the plain page instead.
orientation_invitation_ui <- function(destination, processing_note = NULL) {
  disclosure <- orientation_disclosure(destination)
  shiny::tags$div(
    class = "orientation-invitation",
    `data-destination` = destination$id,
    shiny::tags$section(
      class = "orientation-canvas orientation-invite",
      `aria-labelledby` = "orientation-invite-title",
      shiny::tags$img(
        class = "orientation-invite-otter",
        src = "rill-assets/rill-otter-choosing.png",
        alt = "",
        width = 524,
        height = 544
      ),
      shiny::tags$div(
        shiny::tags$h1(
          id = "orientation-invite-title",
          "Let Rill suggest what to read next"
        ),
        shiny::tags$p(
          class = "orientation-invite-lede",
          paste(
            "Rill looks through your unread stories, picks up to three,",
            "and shows you the passage behind each one. You decide what's",
            "worth your time."
          )
        ),
        shiny::tags$div(
          class = "orientation-split",
          shiny::tags$section(
            shiny::tags$h2(paste("Goes to", destination$name)),
            shiny::tags$p(disclosure$sent),
            shiny::tags$p(disclosure$ratings),
            data_destination_endpoint_ui(destination)
          ),
          shiny::tags$section(
            shiny::tags$h2("Stays in Rill"),
            shiny::tags$p(disclosure$kept)
          )
        ),
        shiny::tags$p(
          class = "orientation-invite-fine",
          disclosure$outside,
          " ",
          orientation_policy_link_ui(destination)
        ),
        shiny::tags$div(
          class = "orientation-actions",
          shiny::tags$button(
            type = "button",
            class = "btn btn-primary",
            onclick = "rillTurnOnOrientation(this)",
            paste("Turn on with", destination$name)
          ),
          shiny::tags$button(
            type = "button",
            class = "orientation-quiet-button",
            onclick = "rillDeclineOrientation()",
            "Not now"
          )
        )
      )
    ),
    htmltools::tagAppendChildren(
      orientation_empty_ui(processing_note = processing_note),
      shiny::tags$button(
        type = "button",
        class = "orientation-text-button",
        onclick = "rillInviteOrientation()",
        "See what Orientation does"
      )
    )
  )
}

orientation_looking_ui <- function(
  candidates,
  processing_note = NULL,
  after = NULL
) {
  count <- length(candidates)
  titles <- vapply(
    candidates,
    \(candidate) {
      as.character(candidate$document$title %||% candidate$entry$title %||% "")
    },
    character(1)
  )
  titles <- titles[!is.na(titles) & nzchar(titles)]
  orientation_section_ui(
    after,
    class = "is-looking",
    shiny::tags$div(
      class = "stream",
      `data-stream` = NA,
      orientation_river_ui(),
      shiny::tags$header(
        class = "stream-spring",
        role = "status",
        orientation_heading_ui(
          after,
          paste(
            "Looking through",
            count,
            if (count == 1L) "unread story" else "unread stories"
          )
        ),
        shiny::tags$p(
          class = "orientation-lede",
          paste(
            "This can take up to five minutes. Read something else, and the",
            "picks will be here when you're back."
          )
        )
      ),
      shiny::tags$div(
        class = "orientation-drift",
        `aria-hidden` = "true",
        style = paste0("--titles: ", length(titles), ";"),
        # The second copy lets the list go round without a gap.
        lapply(1:2, \(copy) shiny::tags$ul(lapply(titles, shiny::tags$li)))
      ),
      shiny::tags$div(
        class = "stream-mouth orientation-actions",
        orientation_browse_button(),
        shiny::tags$button(
          type = "button",
          class = "orientation-text-button orientation-pause",
          onclick = "rillPauseDrift(this)",
          "Pause the titles"
        ),
        orientation_processing_ui(processing_note)
      ),
      orientation_otter_ui()
    )
  )
}

# Nothing left to choose: the Reader finished the picks, or there were none.
orientation_rest_ui <- function(
  orientation,
  picks,
  basis,
  can_look_again = FALSE,
  verdict = NULL,
  waiting = NULL,
  after = NULL
) {
  states <- vapply(picks, `[[`, character(1), "state")
  read <- sum(states == "read")
  # The Reader can mark the story they have open as unread again.
  kept <- any(states == "open")
  shiny::tags$header(
    class = "orientation-rest",
    orientation_lagoon_ui(picks),
    orientation_heading_ui(
      after,
      if (!length(picks)) {
        "Nothing stands out"
      } else if (!read && !kept && length(picks) > 1L) {
        "None of those, then"
      } else {
        "That's all for now"
      }
    ),
    shiny::tags$p(
      class = "orientation-lede",
      role = "status",
      `aria-live` = "polite",
      if (kept) {
        "You've been through the picks, and this story is still unread."
      } else if (length(picks)) {
        orientation_finished_sentence(read, length(picks))
      } else {
        orientation$status
      }
    ),
    verdict$told,
    if (!length(picks)) basis,
    # The Reader says how it did, and then Look again can use it.
    verdict$questions,
    if (length(waiting)) {
      shiny::tags$div(
        class = "orientation-more",
        orientation_new_picks_ui(orientation$waiting, waiting, primary = TRUE)
      )
    } else if (can_look_again) {
      shiny::tagList(
        shiny::tags$p(
          class = "orientation-lede",
          paste(
            "Rill looks again after",
            orientation_arrival_limit(),
            "new stories arrive, or when you ask."
          )
        ),
        orientation_look_again_button("btn btn-outline-secondary")
      )
    }
  )
}

# What came in since the Reader started these picks, and how to get to it. They
# decide when, because showing it takes the picks they have away.
orientation_stay_ui <- function(orientation, waiting, arrived = NULL) {
  content <- if (length(waiting)) {
    orientation_new_picks_ui(orientation$waiting, waiting)
  } else if (
    !is.null(orientation$waiting) && !length(orientation$waiting$cards)
  ) {
    shiny::tags$span("Rill looked again, and nothing new stands out.")
  } else if (isTRUE(arrived > 0L)) {
    shiny::tagList(
      shiny::tags$span(paste(
        arrived,
        if (arrived == 1L) "story has" else "stories have",
        "arrived since. These picks stay while you read them."
      )),
      orientation_look_again_button()
    )
  }
  if (!is.null(content)) {
    shiny::tags$p(class = "orientation-more", content)
  }
}

orientation_new_picks_ui <- function(orientation, picks, primary = FALSE) {
  count <- length(picks)
  shiny::tagList(
    shiny::tags$span(paste(
      count,
      if (count == 1L) "new pick is ready." else "new picks are ready."
    )),
    shiny::tags$button(
      type = "button",
      class = if (primary) "btn btn-primary" else "orientation-text-button",
      `data-renews-orientation` = NA,
      onclick = sprintf(
        "rillShowNewPicks(this, %s)",
        jsonlite::toJSON(orientation$revision_id, auto_unbox = TRUE)
      ),
      if (count == 1L) "Show the new pick" else "Show the new picks"
    )
  )
}

orientation_look_again_button <- function(class = "orientation-text-button") {
  shiny::tags$button(
    type = "button",
    class = class,
    `data-renews-orientation` = NA,
    onclick = "rillLookAgain(this)",
    "Look again"
  )
}

orientation_finished_sentence <- function(read, total) {
  words <- c("one", "two", "three")
  all <- c("it", "both", "all three")[[total]]
  if (read == total) {
    return(paste0("You read ", all, "."))
  }
  if (!read) {
    return(paste0("You passed on ", all, "."))
  }
  paste0(
    "You read ",
    words[[read]],
    " and passed on ",
    words[[total - read]],
    "."
  )
}

orientation_notice_ui <- function(failure, kept = FALSE) {
  if (is.null(failure)) {
    return(NULL)
  }
  shiny::tags$div(
    class = "orientation-notice",
    shiny::tags$div(
      orientation_failure_ui(failure),
      if (kept) shiny::tags$p("These are the picks from last time.")
    ),
    orientation_retry_button(failure, "retry_orientation")
  )
}

# Orientation stops for a Reader who agreed to send less than it sends now. Like
# the invitation, this says everything the dialog does, so its button is the
# confirmation.
orientation_outgrown_ui <- function(destination) {
  disclosure <- orientation_disclosure(destination)
  shiny::tags$div(
    class = "orientation-notice",
    shiny::tags$div(
      shiny::tags$p(paste0(
        "Orientation can now look through ",
        orientation_candidate_limit(),
        " unread stories instead of 36. That sends ",
        destination$name,
        " more than you agreed to, so it won't update until you say yes."
      )),
      shiny::tags$details(
        shiny::tags$summary("What it sends"),
        shiny::tags$p(disclosure$sent),
        shiny::tags$p(disclosure$kept),
        shiny::tags$p(disclosure$ratings),
        shiny::tags$p(
          disclosure$outside,
          " ",
          orientation_policy_link_ui(destination)
        )
      )
    ),
    shiny::tags$button(
      type = "button",
      class = "btn btn-outline-secondary",
      onclick = "rillTurnOnOrientation(this)",
      paste("Continue with", destination$name)
    )
  )
}

orientation_foot_ui <- function(processing_note) {
  shiny::tags$footer(
    class = "orientation-foot",
    shiny::tags$p(
      paste(
        "Passages are quoted from the stories. The notes and topics are Rill's",
        "interpretation."
      ),
      orientation_processing_ui(processing_note)
    )
  )
}

# The picture ---------------------------------------------------------------

# Rill draws the page as a stream: a stone for each pick, and a fork for each
# topic. stream.js measures the page, then draws the water and places the
# stones. None of it carries meaning that the text doesn't.
orientation_river_ui <- function() {
  shiny::tags$svg(class = "river", `aria-hidden` = "true")
}

orientation_otter_ui <- function() {
  rill_reading_otter("stream-otter")
}

orientation_stone_ui <- function(index, state = "open") {
  rocks <- c(
    "M5 17C4 9 12 4 21 4s17 5 16 13-8 12-18 12S6 25 5 17Z",
    "M4 18C4 11 9 6 18 5s19 3 19 11-6 13-17 13S4 25 4 18Z",
    "M6 15C8 7 15 3 24 5s14 8 12 15-10 10-18 9S4 22 6 15Z"
  )
  shiny::tags$span(
    class = paste0("stone is-", state),
    `aria-hidden` = "true",
    shiny::tags$svg(
      viewBox = "0 0 42 34",
      shiny::tags$path(
        class = "rock",
        d = rocks[[(index - 1L) %% length(rocks) + 1L]]
      ),
      shiny::tags$path(class = "fleck", d = "M13 13q4-3 8-2M25 22q4 0 6-3"),
      shiny::tags$path(class = "tick", d = "M14 17l5 5 9-10")
    )
  )
}

# Still water, with a stone for each story the Reader read.
orientation_lagoon_ui <- function(picks) {
  shiny::tags$div(
    class = "lagoon",
    `aria-hidden` = "true",
    shiny::tags$svg(
      viewBox = "0 0 300 170",
      shiny::tags$ellipse(
        class = "bank",
        cx = 150,
        cy = 104,
        rx = 146,
        ry = 60
      ),
      shiny::tags$ellipse(
        class = "pool",
        cx = 150,
        cy = 104,
        rx = 118,
        ry = 45
      ),
      shiny::tags$ellipse(
        class = "glint",
        cx = 150,
        cy = 104,
        rx = 98,
        ry = 34
      ),
      shiny::tags$ellipse(
        class = "glint",
        cx = 150,
        cy = 104,
        rx = 130,
        ry = 51
      )
    ),
    orientation_otter_ui(),
    lapply(seq_along(picks), function(index) {
      if (identical(picks[[index]]$state, "read")) {
        orientation_stone_ui(index, "read")
      }
    })
  )
}

# The picks -----------------------------------------------------------------

# `order` has the picks to show, by their place on the page with all of them.
orientation_picks_ui <- function(
  picks,
  orientation,
  order = seq_along(picks),
  after = NULL
) {
  heading <- if (is.null(after)) shiny::tags$h2 else shiny::tags$h3
  open <- Filter(\(index) identical(picks[[index]]$state, "open"), order)
  lapply(order, function(index) {
    if (index %in% open) {
      orientation_card_ui(
        picks[[index]],
        index,
        orientation,
        first = index == open[[1L]],
        heading = heading
      )
    } else {
      orientation_finished_pick_ui(
        picks[[index]],
        index,
        orientation,
        heading = heading
      )
    }
  })
}

# One line for a pick the Reader has finished with, in the same place.
orientation_finished_pick_ui <- function(
  pick,
  index,
  orientation,
  heading = shiny::tags$h2
) {
  dismissed <- identical(pick$state, "dismissed")
  title <- pick$document$title %||% pick$entry$title
  shiny::tags$article(
    class = "orientation-step is-finished",
    `data-card-id` = pick$card_id,
    `data-document-id` = pick$document_id,
    `data-revision-id` = orientation$revision_id,
    `data-state` = pick$state,
    orientation_stone_ui(index, pick$state),
    shiny::tags$p(
      class = "orientation-source",
      shiny::tags$span(
        class = "orientation-step-state",
        if (dismissed) "Not for me" else "Read"
      ),
      if (dismissed && isTRUE(pick$current)) {
        shiny::tags$button(
          type = "button",
          class = "orientation-restore",
          onclick = sprintf(
            "rillRestoreOrientation(%s, %s)",
            jsonlite::toJSON(pick$card_id, auto_unbox = TRUE),
            jsonlite::toJSON(orientation$revision_id, auto_unbox = TRUE)
          ),
          `aria-label` = paste("Undo not for me:", title),
          "Undo"
        )
      }
    ),
    heading(
      if (dismissed) {
        shiny::tags$span(class = "orientation-step-title", title)
      } else {
        shiny::tags$button(
          type = "button",
          class = "orientation-read",
          onclick = orientation_select_action(pick, index, orientation),
          title
        )
      }
    )
  )
}

# Opens a pick with its provenance. A pick whose copy was replaced after it was
# read opens as an ordinary story, in the copy the Reader has now.
orientation_select_action <- function(card, index, orientation) {
  entry_id <- jsonlite::toJSON(card$entry_id, auto_unbox = TRUE)
  if (identical(card$current, FALSE)) {
    return(sprintf("rillSelectEntry(%s, %d)", entry_id, as.integer(index)))
  }
  sprintf(
    "rillSelectEntry(%s, %d, 'orientation', %s)",
    entry_id,
    as.integer(index),
    jsonlite::toJSON(
      list(
        orientation_id = orientation$orientation_id,
        revision_id = orientation$revision_id,
        card_id = card$card_id,
        document_id = card$document_id,
        basis_hash = card$basis_hash,
        rationale_hash = card$rationale_hash
      ),
      auto_unbox = TRUE
    )
  )
}

orientation_themes_ui <- function(themes, candidates) {
  if (!length(themes)) {
    return(NULL)
  }
  feed_titles <- stats::setNames(
    vapply(
      candidates,
      \(candidate) {
        as.character(
          candidate$document$site %||% candidate$entry$feed_title %||% ""
        )
      },
      character(1)
    ),
    vapply(
      candidates,
      \(candidate) as.character(candidate$entry$entry_id),
      character(1)
    )
  )

  shiny::tags$section(
    class = "orientation-themes",
    `aria-labelledby` = "orientation-themes-title",
    shiny::tags$h2(id = "orientation-themes-title", "More in your unread"),
    shiny::tags$p(
      class = "orientation-themes-note",
      "Rill grouped these by title and opening lines."
    ),
    lapply(themes, function(theme) {
      count <- length(theme$entry_ids)
      sources <- unique(feed_titles[theme$entry_ids])
      sources <- sources[!is.na(sources) & nzchar(sources)]
      shiny::tags$article(
        class = "orientation-theme",
        `data-theme-id` = theme$theme_id,
        shiny::tags$span(
          class = "orientation-theme-count",
          `aria-hidden` = "true",
          # A pool holds as much water as its topic has stories.
          style = sprintf("--pool:%.2f", sqrt(count)),
          `data-count` = count,
          count
        ),
        shiny::tags$button(
          type = "button",
          class = "orientation-theme-name",
          onclick = sprintf(
            "rillBrowseOrientationTheme(%s)",
            jsonlite::toJSON(theme$theme_id, auto_unbox = TRUE)
          ),
          `aria-label` = paste0(
            theme$name,
            " (",
            count,
            if (count == 1L) " unread story)" else " unread stories)"
          ),
          theme$name
        ),
        shiny::tags$p(class = "orientation-theme-note", theme$note),
        if (length(sources)) {
          shiny::tags$span(
            class = "orientation-theme-sources",
            paste(utils::head(sources, 3L), collapse = " \u00b7 ")
          )
        }
      )
    })
  )
}

# What the page leaves out, and the way to it.
orientation_totals_ui <- function(
  orientation,
  candidates,
  unread_total,
  themes
) {
  if (!unread_total) {
    return(NULL)
  }
  # A pick the Reader passed on stays unread, but isn't a candidate any more.
  passed <- Filter(
    \(pick) identical(pick$state, "dismissed"),
    orientation$picks %||% list()
  )
  checked <- intersect(
    orientation_boundary_entry_ids(orientation$boundary),
    c(
      vapply(candidates, \(x) as.character(x$entry$entry_id), character(1)),
      vapply(passed, `[[`, character(1), "entry_id")
    )
  )
  shown <- c(
    vapply(orientation$cards %||% list(), `[[`, character(1), "entry_id"),
    unlist(lapply(themes, `[[`, "entry_ids"))
  )
  loose <- length(setdiff(checked, shown))
  unchecked <- max(0L, unread_total - length(checked))
  parts <- c(
    if (loose) {
      paste(
        loose,
        if (!length(themes)) {
          if (loose == 1L) "other wasn't picked" else "others weren't picked"
        } else if (loose == 1L) {
          "more fits no topic"
        } else {
          "more fit no topic"
        }
      )
    },
    if (unchecked) {
      paste0(
        unchecked,
        if (!loose) " more",
        if (unchecked == 1L) " wasn't checked" else " weren't checked"
      )
    }
  )
  shiny::tags$div(
    class = "orientation-totals",
    if (length(parts)) {
      shiny::tags$p(paste0(paste(parts, collapse = ", and "), "."))
    },
    orientation_browse_button(unread_total)
  )
}

# The whole passage, or its opening sentences when it's long. What shows is
# always a verbatim stretch of the source.
orientation_passage_shown <- function(evidence, limit = 420L) {
  if (nchar(evidence) <= limit) {
    return(evidence)
  }
  ends <- gregexpr("[.!?][\"\u201d\u2019')]*(?=\\s)", evidence, perl = TRUE)[[
    1L
  ]]
  ends <- ends + attr(ends, "match.length") - 1L
  ends <- ends[ends > 0L & ends <= limit]
  if (length(ends)) {
    return(substr(evidence, 1L, max(ends)))
  }
  sub("\\s+\\S*$", "", substr(evidence, 1L, limit))
}

orientation_processing_ui <- function(processing_note) {
  if (is.null(processing_note) || !nzchar(processing_note)) {
    return(NULL)
  }
  shiny::tags$small(
    class = "orientation-destination",
    processing_note
  )
}

orientation_queue_status_ui <- function(
  orientation,
  candidates,
  preparing = FALSE,
  processing_note = NULL,
  failure = NULL
) {
  if (length(orientation$cards)) {
    return(NULL)
  }

  status <- if (is.null(orientation)) {
    if (preparing) {
      "Checking your unread stories\u2026"
    } else {
      failure %||% "No picks yet."
    }
  } else {
    orientation$status
  }

  shiny::tags$aside(
    class = "orientation-queue-status",
    `aria-label` = "Orientation status",
    shiny::tags$strong("Orientation"),
    orientation_failure_ui(status),
    if (!is.null(orientation)) {
      orientation_evaluated_basis(
        orientation,
        orientation_boundary(candidates),
        preparing
      )
    },
    if (!is.null(orientation)) orientation_failure_ui(failure),
    orientation_retry_button(failure, "retry_orientation_queue"),
    orientation_processing_ui(processing_note)
  )
}

orientation_failure_ui <- function(failure) {
  if (is.null(failure)) {
    return(NULL)
  }
  if (inherits(failure, "condition")) {
    return(shiny::tags$div(
      class = "orientation-status",
      shiny::tags$p(
        role = "status",
        `aria-live` = "polite",
        conditionMessage(failure)
      ),
      shiny::tags$details(
        shiny::tags$summary("Error details"),
        shiny::tags$pre(paste(format(failure), collapse = "\n"))
      )
    ))
  }
  shiny::tags$p(
    class = "orientation-status",
    role = "status",
    `aria-live` = "polite",
    failure
  )
}

orientation_retry_button <- function(failure, input_id) {
  if (is.null(failure)) {
    return(NULL)
  }
  shiny::actionButton(
    input_id,
    "Retry Orientation",
    class = "btn-outline-secondary"
  )
}

orientation_browse_button <- function(unread_total = NULL) {
  shiny::tags$button(
    type = "button",
    class = "orientation-browse",
    onclick = "rillBrowseQueue()",
    if (is.null(unread_total)) {
      "Browse unread stories"
    } else {
      paste("Browse all", unread_total, "unread")
    }
  )
}

orientation_boundary_entry_ids <- function(boundary) {
  candidates <- boundary$candidates %||% list()
  if (!length(candidates) && isTRUE(boundary$candidate_count > 0L)) {
    return(NULL)
  }
  vapply(
    candidates,
    \(candidate) as.character(candidate$entry_id %||% NA_character_),
    character(1)
  )
}

orientation_boundary_change <- function(evaluated, current) {
  if (identical(evaluated$hash, current$hash)) {
    return("Nothing has changed since then.")
  }

  # Compare stories, not copies: a story that gets a new reading copy keeps
  # its entry ID but changes its document ID.
  evaluated_ids <- orientation_boundary_entry_ids(evaluated)
  current_ids <- orientation_boundary_entry_ids(current)
  if (is.null(evaluated_ids) || is.null(current_ids)) {
    return("Since then: The stories it looked at have changed.")
  }
  added <- length(setdiff(current_ids, evaluated_ids))
  removed <- length(setdiff(evaluated_ids, current_ids))
  changes <- c(
    if (added) {
      paste(added, if (added == 1L) "story added" else "stories added")
    },
    if (removed) paste(removed, "removed")
  )
  if (!length(changes)) {
    changes <- "The stories it looked at have changed"
  }
  paste0("Since then: ", paste(changes, collapse = "; "), ".")
}

orientation_evaluated_basis <- function(
  orientation,
  current_boundary,
  preparing = FALSE
) {
  count <- as.integer(orientation$boundary$candidate_count %||% 0L)
  noun <- if (count == 1L) "unread story" else "unread stories"
  evaluated <- gsub(
    " +",
    " ",
    trimws(format(
      orientation$evaluated_at,
      "%b %e at %l:%M %p UTC",
      tz = "UTC"
    ))
  )
  evaluated_at <- format(
    orientation$evaluated_at,
    "%Y-%m-%dT%H:%M:%SZ",
    tz = "UTC"
  )
  added <- length(setdiff(
    orientation_boundary_entry_ids(current_boundary),
    orientation_boundary_entry_ids(orientation$boundary)
  ))
  shiny::tags$details(
    class = "orientation-evaluated",
    shiny::tags$summary(
      if (preparing) "Looking again \u00b7 last checked " else "Checked ",
      shiny::tags$time(
        datetime = evaluated_at,
        evaluated
      ),
      paste0(" \u00b7 ", count, " ", noun),
      if (added) paste0(" \u00b7 ", added, " new since")
    ),
    shiny::tags$p(
      orientation_boundary_change(orientation$boundary, current_boundary)
    )
  )
}

orientation_card_ui <- function(
  card,
  index,
  orientation,
  first = FALSE,
  heading = shiny::tags$h2
) {
  document <- card$document
  entry <- card$entry
  title <- document$title %||% entry$title
  source <- document$site %||% entry$feed_title
  select <- orientation_select_action(card, index, orientation)
  dismiss <- sprintf(
    "rillDismissOrientation(%s, %s, %s)",
    jsonlite::toJSON(card$card_id, auto_unbox = TRUE),
    jsonlite::toJSON(orientation$revision_id, auto_unbox = TRUE),
    jsonlite::toJSON(card$rationale_hash, auto_unbox = TRUE)
  )
  passage <- orientation_passage_shown(card$evidence)
  shortened <- nchar(passage) < nchar(card$evidence)
  player <- feed_copy_player(document)

  shiny::tags$article(
    class = paste0("orientation-step", if (first) " is-next"),
    `data-card-id` = card$card_id,
    `data-revision-id` = orientation$revision_id,
    `data-rationale-hash` = card$rationale_hash,
    `data-state` = "open",
    orientation_stone_ui(index),
    shiny::tags$p(
      class = "orientation-source",
      source_mark_ui(source),
      shiny::tags$b(source),
      shiny::tags$span(format_story_time(entry$published_at)),
      if (is.null(player)) shiny::tags$span(reading_time(document))
    ),
    heading(
      shiny::tags$button(
        type = "button",
        class = "orientation-read",
        onclick = select,
        title
      )
    ),
    shiny::tags$blockquote(
      class = c("orientation-passage", if (shortened) "is-shortened"),
      shiny::tags$mark(passage)
    ),
    shiny::tags$div(
      class = "orientation-note",
      rill_otter_mark("orientation-note-mark"),
      shiny::tags$div(
        shiny::tags$p(class = "orientation-note-label", "Rill's note"),
        shiny::tags$p(
          shiny::tags$strong(class = "orientation-why", card$why_now),
          " ",
          shiny::tags$span(
            class = "orientation-interpretation",
            card$interpretation
          )
        )
      )
    ),
    shiny::tags$div(
      class = "orientation-choices",
      shiny::tags$div(
        class = "orientation-actions",
        shiny::tags$button(
          type = "button",
          class = paste(
            "btn orientation-open",
            if (first) "btn-primary" else "btn-outline-secondary"
          ),
          onclick = select,
          `aria-label` = paste("Read:", title),
          "Read"
        ),
        shiny::tags$button(
          type = "button",
          class = "orientation-start orientation-quiet-button",
          `data-document-id` = card$document_id,
          `data-quote` = card$evidence,
          onclick = sprintf("rillStartAtPassage(this, () => %s)", select),
          `aria-label` = paste("Read from the passage:", title),
          "From the passage"
        ),
        shiny::tags$button(
          type = "button",
          class = "orientation-dismiss orientation-quiet-button",
          onclick = dismiss,
          `aria-label` = paste("Not for me:", title),
          "Not for me"
        )
      ),
      orientation_copy_ui(card, player, if (shortened) card$evidence)
    )
  )
}

# Which reading copy the passage came from.
orientation_copy_ui <- function(card, player, passage = NULL) {
  document <- card$document
  original_source_url <- rill_document_original_source_url(document)
  copy <- reading_copy_label(document, player)
  shiny::tags$details(
    class = "orientation-evidence",
    shiny::tags$summary(
      if (is.null(passage)) "About this copy" else "Whole passage and copy"
    ),
    if (!is.null(passage)) shiny::tags$blockquote(passage),
    shiny::tags$dl(
      class = "orientation-evidence-metadata",
      shiny::tags$dt("Copy ID"),
      shiny::tags$dd(shiny::tags$code(document$document_id)),
      shiny::tags$dt("Original"),
      shiny::tags$dd(
        shiny::tags$a(
          href = original_source_url,
          target = "_blank",
          rel = "noopener noreferrer",
          original_source_url
        )
      ),
      shiny::tags$dt("Copy"),
      shiny::tags$dd(
        paste(
          copy$label,
          "\u00b7",
          copy$detail,
          "\u00b7 saved",
          format(
            as.POSIXct(document$captured_at, tz = "UTC"),
            "%Y-%m-%d %H:%M UTC",
            tz = "UTC"
          )
        )
      ),
      shiny::tags$dt("Limitations"),
      shiny::tags$dd(rill_document_limitations(document, player))
    )
  )
}
