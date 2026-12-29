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
