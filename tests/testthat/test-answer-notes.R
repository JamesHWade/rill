testthat::test_that("only a Reader on their own computer can have a folder", {
  withr::local_envvar(RILL_NOTES_DIR = NA)
  testthat::expect_identical(notes_dir_config("auth0"), "")
  withr::local_envvar(RILL_NOTES_DIR = "~/notes/Rill/")
  testthat::expect_identical(
    notes_dir_config("tailscale"),
    chartr("\\", "/", path.expand("~/notes/Rill"))
  )
  testthat::expect_identical(
    notes_dir_label(notes_dir_config("tailscale")),
    "~/notes/Rill"
  )
  folder <- function(path, windows) {
    withr::local_envvar(RILL_NOTES_DIR = path)
    notes_dir_config("local", windows = windows)
  }
  testthat::expect_identical(folder("/", windows = FALSE), "/")
  testthat::expect_identical(folder("C:/", windows = TRUE), "C:/")
  testthat::expect_identical(
    folder("C:\\notes\\Rill\\", windows = TRUE),
    "C:/notes/Rill"
  )
  testthat::expect_identical(
    folder("\\\\server\\notes", windows = TRUE),
    "//server/notes"
  )
  for (mode in c("auth0", "oidc_proxy")) {
    testthat::expect_error(
      notes_dir_config(mode),
      class = "rill_notes_dir_invalid"
    )
  }
  # A full path on one system is a folder inside Rill's own on another.
  for (path in c("notes/Rill", "C:/notes", "C:\\notes", "\\\\server\\notes")) {
    testthat::expect_error(
      folder(path, windows = FALSE),
      class = "rill_notes_dir_invalid"
    )
  }
  for (path in c("notes/Rill", "/notes", "C:notes")) {
    testthat::expect_error(
      folder(path, windows = TRUE),
      class = "rill_notes_dir_invalid"
    )
  }
})

testthat::test_that("any title makes a file name", {
  testthat::expect_identical(
    vapply(
      c(
        "Tides: why the *ferry* waits?",
        "../../etc/passwd",
        " .hidden [[link]] #tag ",
        "",
        "\n"
      ),
      note_title,
      "",
      USE.NAMES = FALSE
    ),
    c(
      "Tides - why the ferry waits",
      "etc passwd",
      "hidden link tag",
      "Note from Rill",
      "Note from Rill"
    )
  )
  long <- note_title(strrep("\u6f6e", 200L))
  testthat::expect_identical(long, strrep("\u6f6e", 60L))
})

testthat::test_that("a note starts from the answer, without anything that runs", {
  document <- list(title = "The ferry")
  draft <- function(text) {
    run <- list(
      response_text = text,
      evidence = list(list(id = 1L, quote = "It takes 24 minutes."))
    )
    answer_note_draft(run, document)
  }

  testthat::expect_identical(
    draft("It takes 24 minutes. [^1]"),
    list(title = "The ferry", body = "It takes 24 minutes. [^1]")
  )
  testthat::expect_identical(
    draft(
      "## Tides **and** ferries\n\nThe ferry waits. [^1]\n\n## Later\n\nYes. Sure."
    ),
    list(
      title = "Tides and ferries",
      body = paste0(
        "The ferry waits. [^1]\n\n## Later\n\n",
        "Yes. Sure. *[No passage cited]*"
      )
    )
  )
  testthat::expect_identical(
    draft("It takes a while.")$body,
    "It takes a while.\n\n*No passage cited.*"
  )
  testthat::expect_identical(
    note_safe_markdown(paste0(
      "![x](https://a.example/x.png) ![[Private]] <img src=x> <%* tp %> 1 < 2\n",
      "```dataviewjs\nrun()\n```\n`= this.x` `$= run()`"
    )),
    paste0(
      "[x](https://a.example/x.png) [[Private]] <\u2060img src=x> ",
      "<\u2060%* tp %> 1 < 2\n```\nrun()\n```\n` = this.x` ` $= run()`"
    )
  )
})

testthat::test_that("code for a plugin can't hide in a quote or a list", {
  opening <- c(
    "```",
    "  ```",
    "> ```",
    "> > ~~~~",
    "- ```",
    "1. > ```",
    "2) * ~~~",
    "[^a]: ```",
    "\t+ ```"
  )
  for (fence in opening) {
    testthat::expect_identical(
      note_safe_markdown(paste0("One\n", fence, "dataviewjs `~x\nrun()")),
      if (grepl("~", fence)) {
        paste0("One\n", fence, "\nrun()")
      } else {
        # A backtick after the fence makes it ordinary text.
        paste0("One\n", fence, "dataviewjs `~x\nrun()")
      }
    )
    testthat::expect_identical(
      note_safe_markdown(paste0("One\n", fence, " dataviewjs\nrun()")),
      paste0("One\n", fence, "\nrun()")
    )
  }
  testthat::expect_identical(
    note_safe_markdown("Wait ~~~ then ```code``` and more."),
    "Wait ~~~ then ```code``` and more."
  )
})

testthat::test_that("a note names its sources and the question", {
  run <- list(
    pinned_inputs = list(question = "> The ferry waits.\n\nWhy   is that?"),
    evidence = list(
      list(id = 1L, quote = "The *ferry* waits for [high] tide."),
      list(
        id = 2L,
        quote = "Tides follow the moon. #tides",
        source = list(title = "Tides", document_id = "other", entry_id = "e")
      ),
      list(
        id = 3L,
        quote = "The harbor is full.",
        source = list(title = "Plan", url = "https://harbor.example/a_(b)?c=1")
      ),
      list(id = 4L, quote = "The Reader took this one out.")
    )
  )
  note <- answer_note_markdown(
    "It waits for the tide. [^1] [^2]\n\nThe harbor is full. [^3] So I said. [^9]\n",
    run,
    list(
      document_id = "open",
      title = "The ferry",
      canonical_url = NA_character_,
      source_url = "https://ferry.example/1?id=2"
    ),
    \(passage, document_id) paste0("https://rill.example/#", document_id),
    as.Date("2026-12-05")
  )
  testthat::expect_snapshot(cat(note))
})

testthat::test_that("saving a note never touches another one", {
  vault <- withr::local_tempdir()
  folder <- file.path(vault, "Rill")
  writeLines("mine", file.path(vault, "mine.md"))

  first <- save_note(folder, "Tides", "One \u2014 h\u00f6y\n")
  second <- save_note(folder, "Tides", "Two\n")

  testthat::expect_identical(
    basename(c(first, second)),
    c("Tides.md", "Tides 2.md")
  )
  testthat::expect_identical(
    readLines(first, encoding = "UTF-8"),
    "One \u2014 h\u00f6y"
  )
  testthat::expect_setequal(
    list.files(vault, recursive = TRUE, all.files = TRUE),
    c("mine.md", "Rill/Tides.md", "Rill/Tides 2.md")
  )
  testthat::expect_error(
    save_note(file.path(vault, "none", "Rill"), "Tides", "Three\n"),
    class = "rill_note_not_saved"
  )
})

testthat::test_that("a note never follows a link out of its folder", {
  vault <- withr::local_tempdir()
  folder <- file.path(vault, "Rill")
  dir.create(folder)
  outside <- file.path(vault, "outside.md")
  file.symlink(outside, file.path(folder, "Tides.md"))

  first <- save_note(folder, "Tides", "One\n")
  # As on a disk that has no links.
  testthat::local_mocked_bindings(link_note = \(draft, path) FALSE)
  second <- save_note(folder, "Tides", "Two\n")

  testthat::expect_identical(
    basename(c(first, second)),
    c("Tides 2.md", "Tides 3.md")
  )
  testthat::expect_identical(readLines(second), "Two")
  testthat::expect_identical(file.exists(outside), FALSE)

  # Windows would follow the link, so Rill never tries its name.
  tried <- character()
  testthat::local_mocked_bindings(
    write_new_note = function(bytes, path) {
      tried <<- c(tried, basename(path))
      TRUE
    }
  )
  save_note(folder, "Tides", "Three\n")
  testthat::expect_identical(tried[-1L], "Tides 4.md")
})

testthat::test_that("a file that appears just before a save is left alone", {
  folder <- withr::local_tempdir()
  mine <- file.path(folder, "Tides.md")
  other <- file.path(folder, "other.md")
  writeLines("Mine", mine)
  writeLines("Other", other)

  testthat::expect_identical(link_note(other, mine), FALSE)
  testthat::expect_identical(write_new_note(charToRaw("Two\n"), mine), FALSE)
  testthat::expect_identical(readLines(mine), "Mine")
})

testthat::test_that("a note that can't be written whole leaves nothing behind", {
  folder <- withr::local_tempdir()
  save_note(folder, "Tides", "One\n")
  failures <- list(
    cut_short = \(bytes, note) writeBin(utils::head(bytes, 2L), note),
    stopped = \(bytes, note) stop("No space left on device")
  )
  for (failure in failures) {
    for (good_writes in 0:1) {
      writes <- 0L
      testthat::local_mocked_bindings(
        link_note = \(draft, path) FALSE,
        write_note_bytes = function(bytes, note) {
          writes <<- writes + 1L
          write <- if (writes > good_writes) failure else writeBin
          write(bytes, note)
        }
      )
      testthat::expect_error(
        save_note(folder, "Moon", "Two\n"),
        class = "rill_note_not_saved"
      )
      testthat::expect_identical(
        list.files(folder, all.files = TRUE, no.. = TRUE),
        "Tides.md"
      )
    }
  }
})

testthat::test_that("memory links the place an answer quotes", {
  expect_quote_link_contract("memory")
})

testthat::test_that("PostgreSQL links the place an answer quotes", {
  expect_quote_link_contract("postgres")
})

testthat::test_that("the Reader sees, edits and saves an answer as a note", {
  withr::local_envvar(
    DATABASE_URL = "",
    RILL_LINK_BASE_URL = "https://rill.example/",
    RILL_NOTES_BASE_URL = "https://notes.example/",
    RILL_NOTES_VAULT = "my notes"
  )
  config <- ask_rill_test_config()
  store <- rill_store(config)
  config$notes_dir <- file.path(withr::local_tempdir(), "Rill")
  document <- store$memory$documents[[1L]]
  evidence <- answer_evidence(document)
  evidence$cite("Rill is a feed reader.")
  store$memory$agent_runs$run <- list(
    run_id = "run",
    reader_id = config$actor_id,
    kind = "question",
    status = "completed",
    terminal_reason = "complete",
    response_text = "It reads feeds. [^1]",
    evidence = evidence$passages(),
    pinned_inputs = list(
      question = "What is Rill?",
      document_id = document$document_id,
      document_content_hash = document$content_hash,
      document_record_hash = document$record_hash
    )
  )
  shown <- new.env()
  testthat::local_mocked_bindings(
    save_note_dialog = function(draft, ...) {
      shown$draft <- draft
      NULL
    }
  )

  shiny::testServer(
    function(input, output, session) {
      answer_notes_server(input, session, store, config, config$actor_id)
    },
    {
      session$setInputs(save_as_note = "deleted")
      testthat::expect_null(shown$draft)
      session$setInputs(save_as_note = "run")
      testthat::expect_identical(shown$draft$body, "It reads feeds. [^1]")

      session$setInputs(note_title = "Rill?", note_body = " ")
      session$setInputs(confirm_note = 1L)
      testthat::expect_identical(dir.exists(config$notes_dir), FALSE)

      session$setInputs(note_body = "My words. [^1]", confirm_note = 2L)
      # A second click has nothing left to save.
      session$setInputs(confirm_note = 3L)
    }
  )

  testthat::expect_identical(list.files(config$notes_dir), "Rill.md")
  note <- paste(
    readLines(file.path(config$notes_dir, "Rill.md"), encoding = "UTF-8"),
    collapse = "\n"
  )
  testthat::expect_match(
    note,
    "^My words. \\[\\^1\\]\n\n---\n\n\\*Rill wrote this"
  )
  id <- names(store$memory$passage_links[[config$actor_id]])
  testthat::expect_match(
    note,
    paste0("](https://rill.example/#passage=", id, ")"),
    fixed = TRUE
  )
})
