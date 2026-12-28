# What the Reader says about a whole Orientation: whether its stories were the
# right ones, whether Rill's notes helped, and anything else in their own words.
# The first two are separate, because one can be good when the other isn't. All
# of it is Reader Feedback, kept with the Orientation it is about. See ADR 0022.

# What Rill asks about an Orientation with this many picks. Without a pick there
# are no notes to ask about, and "Some" of one story means nothing.
orientation_questions <- function(picks) {
  answers <- c("Yes" = "yes", "Some" = "some", "No" = "no")
  if (!picks) {
    return(list(
      stories = list(text = "Is that right?", answers = answers[-2L])
    ))
  }
  list(
    stories = if (picks == 1L) {
      list(text = "Was this the right story?", answers = answers[-2L])
    } else {
      list(text = "Were these the right stories?", answers = answers)
    },
    notes = list(text = "Did Rill's notes help?", answers = answers)
  )
}

orientation_words_limit <- function() {
  500L
}

# Ratings from before Rill asked these questions have one verdict and no answers.
is_orientation_verdict <- function(record) {
  identical(record$snapshot$kind, "orientation") && !is.null(record$answers)
}

# What the Reader said about one Orientation, or NULL.
orientation_verdict <- function(store, reader_id, revision_id) {
  Find(
    function(record) {
      is_orientation_verdict(record) &&
        identical(record$snapshot$source_id, revision_id)
    },
    store_list_reader_feedback(store, reader_id)
  )
}

# Keeps what the Reader said about an Orientation, or withdraws it once nothing
# is left. `missed` names the documents of the picks they crossed out, which
# count only while they say that some stories were right.
orientation_verdict_save <- function(
  store,
  reader_id,
  target,
  stories = NULL,
  notes = NULL,
  missed = character(),
  words = ""
) {
  feedback_check_target(store, reader_id, target)
  cards <- target$snapshot$output$cards
  questions <- orientation_questions(length(cards))
  answers <- list(stories = stories, notes = notes)
  answers <- answers[lengths(answers) > 0L]
  answered <- vapply(
    names(answers),
    \(name) isTRUE(answers[[name]] %in% questions[[name]]$answers),
    logical(1)
  )
  missed <- unique(as.character(unlist(missed)))
  if (
    !all(answered) ||
      !all(missed %in% vapply(cards, `[[`, character(1), "document_id")) ||
      !is.character(words) ||
      length(words) != 1L ||
      is.na(words) ||
      nchar(trimws(words)) > orientation_words_limit()
  ) {
    cli::cli_abort(
      paste(
        "Answer the questions Rill asked, and keep what you write within",
        "{orientation_words_limit()} characters."
      ),
      class = "rill_feedback_invalid"
    )
  }
  words <- trimws(words)
  if (!length(answers) && !nzchar(words)) {
    feedback_withdraw(store, reader_id, target$target_id)
    return(invisible(NULL))
  }
  feedback_write(
    store,
    reader_id,
    target,
    list(
      answers = if (length(answers)) answers else list(),
      missed = if (identical(stories, "some")) as.list(missed) else list(),
      comment = words
    )
  )
}

# What a saved verdict says, for the list of ratings.
orientation_verdict_summary <- function(record) {
  said <- c(
    Stories = record$answers$stories,
    Notes = record$answers$notes
  )
  if (!length(said)) {
    return("Your words")
  }
  paste(paste0(names(said), ": ", said), collapse = " \u00b7 ")
}
