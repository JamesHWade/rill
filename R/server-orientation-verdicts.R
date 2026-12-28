# What the Reader says about each Orientation in one browser session. The page
# asks for `view()` whenever it draws an Orientation, and verdict.js sends every
# change with everything the Reader has said about it so far.
orientation_verdicts_server <- function(
  session,
  store,
  reader_id,
  destination_state
) {
  # The latest Orientations this session showed or changed. New picks can arrive
  # while the Reader is writing about the last ones, and Rill keeps only the
  # current Orientation.
  known <- list()
  remember <- function(about, what) {
    known[[about]] <<- NULL
    known[[about]] <<- what
    known <<- utils::tail(known, 5L)
  }

  target <- function(about) {
    record <- orientation_verdict(store, reader_id, about)
    if (!is.null(record)) {
      return(record[c("target_id", "snapshot")])
    }
    what <- known[[about]]
    if (is.null(what)) {
      cli::cli_abort(
        "That Orientation is no longer here.",
        class = c("rill_orientation_gone", "rill_feedback_invalid")
      )
    }
    if (is.null(what$orientation)) {
      return(what)
    }
    feedback_target(
      store,
      reader_id,
      "orientation",
      orientation_feedback_source(
        store,
        reader_id,
        what$orientation,
        what$candidates
      )
    )
  }

  # The Reader presses Look again right after they answer, so this comes first
  # when both arrive together.
  shiny::observeEvent(
    session$input$orientation_verdict,
    {
      request <- session$input$orientation_verdict
      if (
        !is.list(request) ||
          !store_scalar_string(request$request) ||
          !store_scalar_string(request$about)
      ) {
        return()
      }
      problem <- tryCatch(
        {
          about <- target(request$about)
          orientation_verdict_save(
            store,
            reader_id,
            about,
            stories = request$stories,
            notes = request$notes,
            missed = request$missed,
            words = request$words %||% ""
          )
          # Undo can bring back what the Reader just cleared.
          remember(request$about, about)
          NULL
        },
        error = function(error) {
          telemetry_log(
            "warn",
            "orientation.verdict_failed",
            list("error.type" = class(error)[[1L]])
          )
          error
        }
      )
      session$sendCustomMessage(
        "rill-verdict-saved",
        list(
          request = request$request,
          ok = is.null(problem),
          gone = inherits(problem, "rill_orientation_gone")
        )
      )
    },
    priority = 1
  )

  effect <- \() orientation_verdict_effect(destination_state())
  list(
    # The questions about this Orientation, and what it was told.
    view = function(orientation, candidates) {
      if (is.null(orientation)) {
        return(NULL)
      }
      about <- orientation$revision_id
      records <- store_list_reader_feedback(store, reader_id)
      record <- orientation_verdict(store, reader_id, about, records)
      if (is.null(record) && is.null(known[[about]]$target_id)) {
        remember(
          about,
          list(orientation = orientation, candidates = candidates)
        )
      }
      # A record keeps the picks it is about, even if one has left the Library.
      cards <- if (is.null(record)) {
        orientation_judged_cards(store, reader_id, orientation)
      } else {
        record$snapshot$output$cards
      }
      list(
        questions = orientation_verdict_ui(
          reader_id,
          about,
          cards,
          effect(),
          record,
          passed_on = orientation_passed_on(cards, records)
        ),
        told = orientation_told_ui(
          reader_id,
          orientation_told(store, reader_id, orientation, records),
          effect()
        )
      )
    },
    dialog = function(record, return_focus = NULL) {
      orientation_verdict_dialog(record, effect(), return_focus)
    }
  )
}
