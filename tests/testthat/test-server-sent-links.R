testthat::test_that("typed addresses are made whole or refused", {
  testthat::expect_identical(
    lapply(
      c(
        " example.com/story ",
        "http://example.com",
        "www.example.com:8443/a?b=c.d",
        "news",
        "/story.html",
        "mailto:me@example.com",
        "see https://example.com",
        ""
      ),
      typed_link_address
    ),
    list(
      "https://example.com/story",
      "http://example.com",
      "https://www.example.com:8443/a?b=c.d",
      NULL,
      NULL,
      NULL,
      NULL,
      NULL
    )
  )
})

testthat::test_that("a pasted link joins the Library and is fetched", {
  withr::local_envvar(DATABASE_URL = "")
  config <- rill_config()
  store <- rill_store(config)
  local_sent_link_pages(\(url) sent_link_response(url = url))
  links <- sent_link_fetcher(store, config)
  validity <- NULL
  notice <- NULL
  later::with_temp_loop(shiny::testServer(
    rill_server(config, store, links = links),
    {
      session$sendCustomMessage <- function(type, message) {
        if (identical(type, "rill-input-validity")) validity <<- message
      }
      session$sendNotification <- function(type, message) {
        if (identical(type, "show")) notice <<- as.character(message$html)
      }
      session$setInputs(view = "unread", save_link = 0L)
      save <- function(address, press) {
        notice <<- NULL
        session$setInputs(new_link_url = address, save_link = press)
      }

      save("news", 1L)
      testthat::expect_match(validity$message, "example.com/story")
      save("http://192.168.1.1/admin", 2L)
      testthat::expect_identical(validity$invalid, TRUE)
      testthat::expect_null(notice)
      testthat::expect_length(store$memory$sent_links, 0L)

      save("example.net/essay", 3L)
      testthat::expect_identical(validity$invalid, FALSE)
      testthat::expect_match(notice, "Saved to Rill", fixed = TRUE)
      testthat::expect_match(output$story_list$html, "example.net/essay")
      finish_sent_links(links)
      session$flushReact()
      testthat::expect_match(output$story_list$html, "Why reading still")

      save("https://example.net/essay?utm_source=mail", 4L)
      testthat::expect_match(
        notice,
        "Already in your Library: Why reading still matters",
        fixed = TRUE
      )
    }
  ))
})
