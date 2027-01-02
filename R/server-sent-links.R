# The address a Reader typed or pasted, ready to open. Most sites answer over
# HTTPS, so a bare name gets that.
typed_link_address <- function(address) {
  address <- trimws(address %||% "")
  if (!grepl("^[A-Za-z][A-Za-z0-9+.-]*://", address)) {
    address <- paste0("https://", address)
  }
  host <- sub("^[^/]*//([^/?#]*).*$", "\\1", address)
  if (grepl("[[:space:]]", address) || !grepl("^[^@]*[^.@][.][^.@]", host)) {
    return(NULL)
  }
  address
}

# Save a link, in Manage feeds.
sent_link_form_server <- function(input, session, store, actor_id, links) {
  notice_id <- "save-link-notice"
  mark_address <- function(problem = NULL) {
    session$sendCustomMessage(
      "rill-input-validity",
      list(
        id = "new_link_url",
        invalid = !is.null(problem),
        message = problem
      )
    )
  }
  shiny::observeEvent(
    input$save_link,
    {
      address <- typed_link_address(input$new_link_url)
      sent <- tryCatch(
        if (!is.null(address)) {
          send_link(store, actor_id, address, sent_from = "library")
        },
        rill_capture_invalid = \(error) NULL,
        error = function(error) {
          telemetry_log(
            "warn",
            "link.save_failed",
            list("error.type" = class(error)[[1L]])
          )
          error
        }
      )
      if (is.null(sent)) {
        return(mark_address(paste(
          "Enter the address of a page on the web, such as example.com/story."
        )))
      }
      mark_address()
      if (inherits(sent, "error")) {
        return(shiny::showNotification(
          "Rill couldn't save the link. Try again.",
          id = notice_id,
          type = "error"
        ))
      }
      shiny::updateTextInput(session, "new_link_url", value = "")
      if (sent$created) {
        links$request(actor_id, sent$entry_id)
      }
      shiny::showNotification(
        if (sent$created) {
          "Saved to Rill. It's in Unread, under Local captures."
        } else {
          paste0("Already in your Library: ", sent$title)
        },
        id = notice_id,
        type = "message"
      )
    },
    ignoreInit = TRUE
  )
}
