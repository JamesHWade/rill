# Notes from Ask Rill: an answer saved as a new Markdown file in a folder of the
# Reader's own, such as one in an Obsidian vault. Rill writes only what the
# Reader saw and saved, and never changes a file that is already there. See
# docs/adr/0027-save-an-answer-as-a-note.md.

notes_dir_config <- function(
  identity_mode,
  windows = identical(.Platform$OS.type, "windows")
) {
  folder <- trimws(Sys.getenv("RILL_NOTES_DIR", unset = ""))
  if (!nzchar(folder)) {
    return("")
  }
  if (!identity_mode %in% c("local", "tailscale")) {
    cli::cli_abort(
      c(
        "Rill saves notes only for a Reader on their own computer.",
        "i" = "Unset {.envvar RILL_NOTES_DIR} on a hosted app."
      ),
      class = "rill_notes_dir_invalid"
    )
  }
  folder <- path.expand(folder)
  if (windows) {
    folder <- chartr("\\", "/", folder)
  }
  # Elsewhere, "C:/notes" is a folder inside the one Rill runs in.
  if (!grepl(if (windows) "^([A-Za-z]:/|//[^/])" else "^/", folder)) {
    cli::cli_abort(
      "Set {.envvar RILL_NOTES_DIR} to a full path, such as {.path ~/notes/Rill}.",
      class = "rill_notes_dir_invalid"
    )
  }
  # A disk's own folder, "/" or "C:/", keeps its slash.
  sub("(?<=[^/:])/+$", "", folder, perl = TRUE)
}

# What the Reader starts from, with the labels the chat shows. A note the agent
# was asked to write begins with its title.
answer_note_draft <- function(run, document) {
  text <- trimws(without_footnotes(run$response_text))
  heading <- "(?s)^#{1,6}[ \\t]+([^\\n]+)\\n*(.*)$"
  title <- document$title
  if (grepl(heading, text, perl = TRUE)) {
    title <- answer_plain_text(sub(heading, "\\1", text, perl = TRUE))
    text <- sub(heading, "\\2", text, perl = TRUE)
  }
  text <- answer_with_gap_notes(text, cited_evidence(text, run$evidence))
  list(
    title = note_title(title),
    body = note_safe_markdown(answer_labeled_text(run, text))
  )
}

# A story can talk a model into Markdown that does something once it is a note:
# load an image, or run in a plugin such as Dataview or Templater.
note_safe_markdown <- function(text) {
  # What can come before a fence on its line: quote and list marks, or the label
  # of a footnote.
  before <- "(?m)^((?:\\[\\^[^\\]\\n]+\\]:|[0-9]+[.)]|[^\\p{L}\\p{N}\\n`~])*+"
  text <- gsub("<(?=[A-Za-z/!?%])", "<\u2060", text, perl = TRUE)
  text <- gsub("!(?=\\[)", "", text, perl = TRUE)
  text <- gsub(paste0(before, "`{3,})[^`\\n]*$"), "\\1", text, perl = TRUE)
  text <- gsub(paste0(before, "~{3,}).*$"), "\\1", text, perl = TRUE)
  gsub("`(?=\\$?=)", "` ", text, perl = TRUE)
}

# Someone else's words, shown as they are.
note_quoted <- function(text) {
  text <- gsub("[[:space:]]+", " ", trimws(text %||% ""))
  text <- gsub("<(?=\\S)", "<\u2060", text, perl = TRUE)
  gsub("([\\\\`*_\\[\\]#|~$=%^])", "\\\\\\1", text, perl = TRUE)
}

# A title that every system takes as a file name, and Obsidian as a link.
note_title <- function(title) {
  title <- gsub("[[:space:][:cntrl:]]+", " ", enc2utf8(title %||% ""))
  title <- gsub(": +", " - ", title)
  title <- gsub("[]\\\\/:*?\"<>|#^[%`]+", " ", title)
  title <- trimws(gsub(" +", " ", title))
  title <- sub("^[. ]+", "", title)
  # File systems count bytes, up to 255.
  while (nchar(title, type = "bytes") > 180L) {
    title <- substr(title, 1L, nchar(title) - 1L)
  }
  title <- sub("[. ]+$", "", title)
  if (nzchar(title)) title else "Note from Rill"
}

note_link <- function(label, url) {
  label <- note_quoted(label)
  if (
    !store_scalar_string(url) || !grepl("^https?://", url, ignore.case = TRUE)
  ) {
    return(label)
  }
  for (character in c(" ", "(", ")", "<", ">", "|")) {
    url <- gsub(
      character,
      utils::URLencode(character, reserved = TRUE),
      url,
      fixed = TRUE
    )
  }
  paste0("[", label, "](", url, ")")
}

# The Reader's words in a question, without the passage they asked about.
note_question <- function(question) {
  lines <- strsplit(question %||% "", "\n", fixed = TRUE)[[1L]]
  words <- paste(lines[!grepl("^\\s*>", lines)], collapse = " ")
  words <- trimws(gsub("[[:space:]]+", " ", words))
  if (nchar(words) > 200L) paste0(substr(words, 1L, 199L), "\u2026") else words
}

# The note as it will be saved: the text, where it comes from, and a footnote for
# each passage that the text still cites.
answer_note_markdown <- function(
  body,
  run,
  document,
  passage_url,
  date = Sys.Date()
) {
  passages <- cited_evidence(body, run$evidence)
  footnotes <- vapply(
    passages,
    function(passage) {
      source <- passage$source
      paste0(
        "[^",
        passage$id,
        "]: \u201c",
        note_quoted(passage$quote),
        "\u201d ",
        note_link(
          source$title %||% document$title,
          if (store_scalar_string(source$url)) {
            source$url
          } else {
            passage_url(passage, source$document_id %||% document$document_id)
          }
        )
      )
    },
    ""
  )
  question <- note_question(run$pinned_inputs$question)
  about <- paste0(
    "*Rill wrote this on ",
    trimws(format(date, "%B")),
    " ",
    as.integer(format(date, "%d")),
    ", ",
    format(date, "%Y"),
    ", about ",
    note_link(
      document$title,
      if (store_scalar_string(document$canonical_url)) {
        document$canonical_url
      } else {
        document$source_url
      }
    ),
    ".",
    if (nzchar(question)) {
      paste0(" The question was \u201c", note_quoted(question), "\u201d")
    },
    "*"
  )
  # Without its passage, a marker is only noise.
  body <- answer_known_markers(trimws(body), passages)
  paste0(
    paste(c(body, "---", about, footnotes), collapse = "\n\n"),
    "\n"
  )
}

# Saves a new file and says where. A note with this name stays as it is, and the
# new one gets a number.
save_note <- function(folder, title, markdown) {
  if (
    !dir.exists(folder) &&
      !(dir.exists(dirname(folder)) && dir.create(folder, showWarnings = FALSE))
  ) {
    abort_note("Rill can't find the folder for notes.")
  }
  bytes <- charToRaw(enc2utf8(markdown))
  # Obsidian ignores hidden files, so it never sees half a note.
  draft <- tempfile(".rill-", folder)
  on.exit(unlink(draft), add = TRUE)
  if (!write_new_note(bytes, draft)) {
    abort_note_unwritten()
  }
  title <- note_title(title)
  # On Windows, opening a new file follows a link to a file that's gone, so skip
  # any name the folder lists.
  taken <- tolower(list.files(folder, all.files = TRUE))
  for (number in seq_len(200L)) {
    name <- paste0(title, if (number > 1L) paste0(" ", number), ".md")
    if (tolower(name) %in% taken) {
      next
    }
    path <- file.path(folder, name)
    # Some disks have no links.
    if (link_note(draft, path) || write_new_note(bytes, path)) {
      return(path)
    }
  }
  abort_note("There are too many notes with this name. Choose another one.")
}

# This and write_new_note() fail when a file already has the name, so two saves
# can't share one.
link_note <- function(draft, path) {
  suppressWarnings(file.link(draft, path))
}

write_new_note <- function(bytes, path) {
  note <- tryCatch(
    suppressWarnings(file(path, "wxb")),
    error = \(error) NULL
  )
  if (is.null(note)) {
    return(FALSE)
  }
  tryCatch(
    write_note_bytes(bytes, note),
    warning = \(warning) NULL,
    error = \(error) NULL
  )
  # A full disk can cut a file short with only a warning, so its size decides.
  suppressWarnings(close(note))
  if (!identical(file.size(path), as.numeric(length(bytes)))) {
    unlink(path)
    abort_note_unwritten()
  }
  TRUE
}

write_note_bytes <- function(bytes, note) {
  writeBin(bytes, note)
}

abort_note_unwritten <- function() {
  abort_note("Rill can't write in the folder for notes.")
}

abort_note <- function(message) {
  cli::cli_abort(message, class = "rill_note_not_saved")
}

# The page ----------------------------------------------------------------------

notes_enabled <- function(config) {
  store_scalar_string(config$notes_dir)
}

notes_dir_label <- function(folder) {
  home <- chartr("\\", "/", path.expand("~"))
  if (startsWith(folder, paste0(home, "/"))) {
    folder <- paste0("~", substring(folder, nchar(home) + 1L))
  }
  folder
}

save_note_dialog <- function(draft, passages, folder) {
  shiny::modalDialog(
    title = "Save as note",
    class = "answer-note",
    shiny::textInput("note_title", "Title", draft$title, width = "100%"),
    shiny::textAreaInput(
      "note_body",
      "Note",
      draft$body,
      width = "100%",
      rows = 12L
    ),
    shiny::tags$p(
      class = "answer-note-about",
      if (passages) {
        paste(
          "Rill adds the passage behind each number, such as [^1], and names the",
          "story and question this came from."
        )
      } else {
        "Rill adds the story and question this came from."
      }
    ),
    shiny::tags$p(
      class = "answer-note-about",
      "It's saved as a new file in ",
      shiny::tags$strong(notes_dir_label(folder), .noWS = "outside"),
      ". Your other notes stay as they are."
    ),
    footer = shiny::tagList(
      shiny::actionButton("cancel_note", "Cancel"),
      shiny::actionButton("confirm_note", "Save note", class = "btn-primary")
    )
  )
}

# The address a passage opens at. Rill doesn't always know its own.
passage_link_url <- function(id, session) {
  base <- passage_link_base()
  if (!nzchar(base)) {
    page <- shiny::isolate(shiny::reactiveValuesToList(session$clientData))
    port <- page$url_port %||% ""
    base <- paste0(
      page$url_protocol,
      "//",
      page$url_hostname,
      if (nzchar(port)) paste0(":", port),
      page$url_pathname
    )
  }
  paste0(base, "#passage=", id)
}

answer_notes_server <- function(
  input,
  session,
  store,
  config,
  reader_id,
  active_run
) {
  chosen <- shiny::reactiveVal(NULL)
  say <- function(...) {
    shiny::showNotification(shiny::tagList(...), type = "message")
  }

  shiny::observeEvent(input$save_as_note, {
    shiny::req(notes_enabled(config))
    run <- active_run()
    if (
      !identical(run$run_id, input$save_as_note) ||
        !store_scalar_string(run$response_text)
    ) {
      say("The answer changed. Choose Save as note again.")
      return()
    }
    document <- store_get_document_by_id(
      store,
      reader_id,
      run$pinned_inputs$document_id
    )
    shiny::req(document)
    run <- verified_answer(run, document)
    chosen(list(run = run, document = document))
    shiny::showModal(save_note_dialog(
      answer_note_draft(run, document),
      length(run$evidence) > 0L,
      config$notes_dir
    ))
  })

  shiny::observeEvent(input$cancel_note, {
    chosen(NULL)
    shiny::removeModal()
  })

  shiny::observeEvent(input$confirm_note, {
    answer <- chosen()
    shiny::req(answer)
    body <- input$note_body %||% ""
    if (!grepl("\\S", body)) {
      shiny::showNotification("The note is empty.", type = "warning")
      return()
    }
    path <- tryCatch(
      save_note(
        config$notes_dir,
        input$note_title,
        answer_note_markdown(
          body,
          answer$run,
          answer$document,
          function(passage, document_id) {
            passage_link_url(
              passage_link_quote(store, reader_id, document_id, passage),
              session
            )
          }
        )
      ),
      error = identity
    )
    if (inherits(path, "error")) {
      shiny::showNotification(
        if (inherits(path, "rill_note_not_saved")) {
          paste(conditionMessage(path), "Your text is still here.")
        } else {
          "Rill couldn't save the note. Your text is still here. Try again."
        },
        type = "error"
      )
      return()
    }
    chosen(NULL)
    shiny::removeModal()
    notes <- notes_link_base()
    vault <- Sys.getenv("RILL_NOTES_VAULT")
    say(
      "Saved ",
      shiny::tags$strong(sub("\\.md$", "", basename(path)), .noWS = "after"),
      paste0(" in ", notes_dir_label(config$notes_dir), "."),
      if (nzchar(notes)) {
        shiny::tagList(
          " ",
          shiny::tags$a(
            href = paste0(
              notes,
              if (nzchar(vault)) {
                paste0("?vault=", utils::URLencode(vault, reserved = TRUE))
              }
            ),
            target = "_blank",
            rel = "noopener",
            "Open Notes"
          )
        )
      }
    )
  })
}
