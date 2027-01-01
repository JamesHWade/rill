testthat::test_that("the path holds the picks that can be opened, in page order", {
  withr::local_envvar(DATABASE_URL = "")
  store <- rill_store(rill_config())
  orientation <- orientation_status(store, "reader")$orientation
  picks <- orientation$picks
  provenance <- list(
    orientation_id = orientation$orientation_id,
    revision_id = orientation$revision_id,
    card_id = picks[[3L]]$card_id
  )
  orientation$picks[[1L]]$state <- "dismissed"
  orientation$picks[[2L]]$state <- "read"

  path <- orientation_path(orientation, provenance)
  buttons <- htmltools::tagQuery(orientation_path_ui(path))$find(
    ".path-stone"
  )$selectedTags()

  testthat::expect_identical(path$index, 2L)
  testthat::expect_length(buttons, 2L)
  testthat::expect_identical(
    unname(lapply(buttons, \(button) button$attribs$`aria-current`)),
    list(NULL, "true")
  )
  testthat::expect_match(buttons[[1L]]$attribs$class, "is-read", fixed = TRUE)
  testthat::expect_match(
    buttons[[1L]]$attribs$onclick,
    picks[[2L]]$card_id,
    fixed = TRUE
  )
  testthat::expect_null(orientation_path(orientation, NULL))

  provenance$revision_id <- "an earlier revision"
  testthat::expect_identical(
    orientation_path(orientation, provenance)$index,
    NA_integer_
  )
  testthat::expect_null(
    orientation_path_ui(orientation_path(NULL, provenance))
  )
})

testthat::test_that("a pick's toolbar leads back to Orientation", {
  withr::local_envvar(DATABASE_URL = "")
  store <- rill_store(rill_config())
  orientation <- orientation_status(store, "reader")$orientation
  pick <- orientation$picks[[1L]]
  toolbar <- function(path) {
    htmltools::renderTags(
      reader_toolbar_ui(pick$entry, pick$document, path)
    )$html
  }
  from_picks <- toolbar(orientation_path(orientation, pick))

  testthat::expect_match(from_picks, "rillShowOrientation()", fixed = TRUE)
  testthat::expect_match(from_picks, "reader-path", fixed = TRUE)
  testthat::expect_match(from_picks, "rillToggleNotes()", fixed = TRUE)
  testthat::expect_no_match(from_picks, "rillOpenQueue()", fixed = TRUE)
  testthat::expect_match(toolbar(NULL), "rillOpenQueue()", fixed = TRUE)
  testthat::expect_no_match(toolbar(NULL), "reader-path", fixed = TRUE)
})

testthat::test_that("the stream goes on under a pick with the ones left", {
  withr::local_envvar(DATABASE_URL = "")
  state <- orientation_status(rill_store(rill_config()), "reader")
  orientation <- state$orientation
  titles <- vapply(orientation$picks, \(pick) pick$document$title, character(1))
  provenance <- \(index) {
    c(
      orientation[c("orientation_id", "revision_id")],
      orientation$picks[[index]]["card_id"]
    )
  }
  with_states <- function(...) {
    orientation$picks <- Map(
      \(pick, state) utils::modifyList(pick, list(state = state)),
      orientation$picks,
      c(...)
    )
    orientation
  }
  page <- function(orientation, index, ...) {
    xml2::read_html(as.character(orientation_after_ui(
      orientation,
      state$candidates,
      provenance(index),
      ...
    )))
  }
  text <- \(page, path) {
    trimws(xml2::xml_text(xml2::xml_find_all(page, path)))
  }
  onward <- "//button[text()='All picks and topics']"

  # The one after this comes first, then the ones before it.
  second <- page(with_states("open", "read", "open"), 2L)
  testthat::expect_identical(text(second, "//h3"), titles[c(3L, 1L)])
  testthat::expect_identical(text(second, "//h2"), "Next in the stream")
  testthat::expect_length(text(second, "//h1"), 0L)
  testthat::expect_length(text(second, onward), 1L)
  testthat::expect_identical(
    xml2::xml_attr(
      xml2::xml_find_first(second, "//*[contains(@class, 'is-next')]"),
      "data-card-id"
    ),
    orientation$picks[[3L]]$card_id
  )
  # It keeps its number on the page, for what Rill records about opening it.
  testthat::expect_match(
    xml2::xml_attr(xml2::xml_find_first(second, "//h3/button"), "onclick"),
    sprintf("\"%s\", 3, 'orientation'", orientation$picks[[3L]]$entry_id),
    fixed = TRUE
  )

  # A pick that was passed on keeps its place and its Undo.
  passed <- page(with_states("read", "dismissed", "open"), 1L)
  testthat::expect_identical(text(passed, "//h3"), titles[2:3])
  testthat::expect_identical(
    text(passed, "//button[@class='orientation-restore']"),
    "Undo"
  )

  finished <- page(
    with_states("read", "read", "dismissed"),
    2L,
    can_look_again = TRUE
  )
  testthat::expect_identical(
    text(finished, "//h2")[[1L]],
    "That's all for now"
  )
  testthat::expect_identical(
    xml2::xml_attr(
      xml2::xml_find_first(finished, "//article"),
      "data-document-id"
    ),
    orientation$picks[[3L]]$document_id
  )
  testthat::expect_match(
    text(finished, "//header"),
    "You read two and passed on one.",
    fixed = TRUE
  )
  testthat::expect_identical(text(finished, "//h3"), titles[[3L]])
  testthat::expect_length(text(finished, "//button[text()='Look again']"), 1L)
  testthat::expect_length(text(finished, onward), 0L)

  kept <- page(with_states("open", "dismissed", "dismissed"), 1L)
  testthat::expect_match(
    text(kept, "//header"),
    "this story is still unread",
    fixed = TRUE
  )
  testthat::expect_length(text(kept, "//button[text()='Read']"), 0L)

  looking <- page(
    with_states("read", "read", "read"),
    3L,
    preparing = TRUE
  )
  testthat::expect_match(text(looking, "//h2"), "^Looking through")

  # Picks that came after this story are all new.
  newer <- with_states("open", "open", "open")
  newer$revision_id <- "a later revision"
  newer <- page(newer, 1L)
  testthat::expect_identical(text(newer, "//h2"), "New in the stream")
  testthat::expect_identical(text(newer, "//h3"), titles)

  testthat::expect_null(
    orientation_after_ui(NULL, list(), provenance(1L))
  )
  testthat::expect_null(orientation_after_ui(orientation, list(), NULL))
})

testthat::test_that("the open pick is as read as the story says", {
  orientation <- list(
    orientation_id = "orientation",
    revision_id = "revision",
    picks = list(
      list(card_id = "first", state = "open"),
      list(card_id = "second", state = "open")
    )
  )
  provenance <- c(
    orientation[c("orientation_id", "revision_id")],
    card_id = "second"
  )
  states <- function(read_at, provenance) {
    vapply(
      orientation_with_open_pick(orientation, provenance, read_at)$picks,
      `[[`,
      character(1),
      "state"
    )
  }

  testthat::expect_identical(
    states("2026-01-01", provenance),
    c("open", "read")
  )
  testthat::expect_identical(states(NULL, provenance), c("open", "open"))
  provenance$revision_id <- "another"
  testthat::expect_identical(
    states("2026-01-01", provenance),
    c("open", "open")
  )
  testthat::expect_null(orientation_with_open_pick(NULL, provenance, NULL))
})

testthat::test_that("each note names its passage, its kind and its author", {
  provenance <- list(
    document_id = "document-1",
    evidence = "Volunteers counted 310 otters.",
    interpretation = "A long count of one river.",
    why_now = "It is new.",
    notes = list(list(
      kind = "check",
      passage = "Two sites were added.",
      note = "More places were searched."
    ))
  )
  query <- htmltools::tagQuery(story_notes_ui(provenance, "gpt-test"))
  notes <- query$find(".story-note")$selectedTags()
  html <- lapply(notes, as.character)

  testthat::expect_length(notes, 2L)
  testthat::expect_match(html[[1L]], rill_asset("icon-192.png"), fixed = TRUE)
  testthat::expect_identical(
    unname(lapply(notes, \(note) note$attribs$`data-passage`)),
    list(provenance$evidence, provenance$notes[[1L]]$passage)
  )
  testthat::expect_match(html[[1L]], "Why Rill picked this", fixed = TRUE)
  testthat::expect_match(html[[2L]], "Check this", fixed = TRUE)
  testthat::expect_match(html[[2L]], "Written by gpt-test.", fixed = TRUE)
  testthat::expect_match(
    html[[2L]],
    "An interpretation, not part of the story.",
    fixed = TRUE
  )
  testthat::expect_null(story_notes_ui(NULL))
})
