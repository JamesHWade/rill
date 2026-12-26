check_history_navigation <- function(store, reader, document_id) {
  app <- shiny::shinyApp(
    ui = bslib::page_fillable(
      shinychat::chat_ui(
        "reader_chat",
        show_history = TRUE,
        allow_attachments = FALSE,
        enable_cancel = FALSE
      )
    ),
    server = function(input, output, session) {
      history_display(store, reader, session)
    }
  )
  launch <- function(url) {
    child <- processx::process$new(
      "node",
      c("scripts/browser/history.mjs", url, document_id),
      stdout = "",
      stderr = ""
    )
    check <- function() {
      if (child$is_alive()) {
        later::later(check, 0.1)
      } else {
        shiny::stopApp(child$get_exit_status())
      }
    }
    check()
  }
  status <- shiny::runApp(app, host = "127.0.0.1", launch.browser = launch)
  stopifnot(identical(status, 0L))
}
