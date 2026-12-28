testthat::test_that("a sound issue passes", {
  testthat::expect_identical(
    newsletter_check(newsletter_test_draft, newsletter_test_sources()),
    list(errors = NULL, warnings = NULL)
  )
})

testthat::test_that("problems that block an issue are explained to the editor", {
  problems <- function(text) {
    newsletter_check(text, newsletter_test_sources())$errors
  }

  testthat::expect_snapshot({
    problems("No title here, though [a goat](S1).")
    problems("# Goats\n\nNothing is linked.")
    problems(
      "# Goats\n\nA [goat](S1) and [a cow](S9) and [a site](example.com)."
    )
    problems(
      "# Goats\n\nA [goat](S1) <b>ate</b> ![it](S1) at https://goat.example."
    )
    problems("# Goats\n\nA [goat](S1) had \u201ca great year\u201d.")
  })
})

testthat::test_that("a link can only be written one way", {
  problems <- function(...) {
    text <- paste0("# Goats\n\nA [goat](S1) met ", ...)
    newsletter_check(text, newsletter_test_sources())$errors
  }

  testthat::expect_null(problems("[a cow](S2) and [the goat](S1)."))
  for (link in c(
    "[a cow][ref].\n\n[ref]: S2",
    "[a goat][ref].\n\n[ref]: S1",
    "[a cow][ref].\n\n[ref]: S9",
    "[cow].\n\n[cow]: S2",
    "[a cow][S2].",
    "a cow [S2].",
    "[a [big] cow](S2)."
  )) {
    testthat::expect_match(problems(link), "Write every link as", all = FALSE)
  }
})

testthat::test_that("a quotation may differ only in marks and punctuation", {
  quotation <- function(words) {
    text <- paste0("# Goats\n\nThe [mayor](S1) said ", words)
    newsletter_check(text, newsletter_test_sources())$errors
  }

  testthat::expect_null(quotation("\u201cit was a lean year.\u201d"))
  testthat::expect_null(quotation("\"it was a lean year,\" and left."))
  testthat::expect_null(quotation("\u201cit was a *lean* year\u201d"))
  testthat::expect_length(quotation("\u201cit was a mean year\u201d"), 1L)
  testthat::expect_length(quotation("\u201cit was \u2026 lean\u201d"), 1L)
})

testthat::test_that("a quotation is checked as far as its paragraph goes", {
  problems <- function(...) {
    text <- paste0("# Goats\n\nThe [mayor](S1) said ", ...)
    newsletter_check(text, newsletter_test_sources())$errors
  }

  testthat::expect_null(problems("\u201cit was\na lean year\u201d."))
  testthat::expect_null(problems("> \u201cit was\n> a lean year\u201d."))
  testthat::expect_match(
    problems("\u201centirely invented\nwords\u201d."),
    "\u201centirely invented words\u201d",
    fixed = TRUE
  )
  testthat::expect_length(problems("\"entirely invented  \n2. words\"."), 1L)
  testthat::expect_length(problems("\u201cinvented\n\nwords\u201d."), 1L)
  testthat::expect_length(
    problems("so:\n\n- \u201cinvented\n  words\u201d"),
    1L
  )
})

testthat::test_that("no other way to quote gets around the check", {
  problems <- function(...) {
    text <- paste0("# Goats\n\nThe [mayor](S1) had ", ...)
    newsletter_check(text, newsletter_test_sources())$errors
  }

  for (quotation in c(
    "\u2018a great year\u2019.",
    "'a great year'.",
    "('a great\nyear').",
    "\u2019a great year\u2019.",
    "\u00aba great year\u00bb.",
    "a \u2018great\u2019 year.",
    "\u201cit was a lean year\u201d and 'a great year'."
  )) {
    testthat::expect_match(problems(quotation), "need double quotation marks")
  }
  testthat::expect_match(
    problems("this to say:\n\n> It was a great year."),
    "\u201cIt was a great year\u201d",
    fixed = TRUE
  )

  for (fine in c(
    "the goats\u2019 pen, the cows' feed and the mayor\u2019s hat.",
    "rock 'n' roll, the '90s and the \u201990s, and the clerks' 'em.",
    "a dog that didn't, wouldn\u2019t and couldn't've.",
    "this to say:\n\n> it was a lean year"
  )) {
    testthat::expect_null(problems(fine))
  }
})

testthat::test_that("the editor hears about odd numbers and machine tells", {
  text <- paste(
    "# Goats\n\nA goat [ate 41 ledgers](S1), or 1,200 pages\u2014quietly.^1^\n\n",
    "---\n\n1. It isn't hunger, it's habit."
  )

  testthat::expect_snapshot(
    newsletter_check(text, newsletter_test_sources())
  )
})

testthat::test_that("the title is plain text", {
  testthat::expect_identical(
    newsletter_parts("\n# The *goat* had [receipts](S1)\n\nBody.\n"),
    list(title = "The goat had receipts", body = "Body.")
  )
  testthat::expect_null(newsletter_parts("# Only a title"))
})

testthat::test_that("words from the Reader's notes block an issue", {
  problems <- function(text, ...) {
    text <- paste0("# Goats\n\nA [goat](S1) ate 41 ledgers. ", text)
    newsletter_check(text, newsletter_test_sources(), list(...))$errors
  }
  note <- "I keep thinking about how the goat had better records than we do."

  testthat::expect_null(problems("It had better manners.", note, NULL))
  testthat::expect_match(
    problems("The *goat* had better records, than we do", note),
    "private notes: \u201cthe goat had better records than\u201d",
  )
  for (hidden in c(
    "The goat had better records than we do.",
    "The goat&nbsp;had better&#32;records than we do.",
    "The go*at* had bet**ter** rec[ords](S1) than we do.",
    "The goat had bet&shy;ter rec\u200bords than we do.",
    "The goat had\nbetter\n\n- records\n- than we do."
  )) {
    testthat::expect_match(problems(hidden, note), "goat had better records")
  }
  testthat::expect_match(
    problems("Just like my office!", "just like my office"),
    "notes"
  )
  testthat::expect_null(problems("Just like that.", "Just like that"))
  # A note that copies the story gives nothing away.
  testthat::expect_null(
    problems(
      "A goat named Clerk 1 ate it.",
      "A goat named Clerk 1 ate 41 ledgers."
    )
  )
})
