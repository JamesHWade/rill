testthat::test_that("a started Orientation keeps its picks in memory", {
  store <- local_orientation_backend_store("memory", "reader-1")
  expect_orientation_hold_contract(store, "reader-1")
})

testthat::test_that("a started Orientation keeps its picks in PostgreSQL", {
  store <- local_orientation_backend_store("postgres", "reader-1")
  expect_orientation_hold_contract(store, "reader-1")
})

testthat::test_that("new picks wait in memory for a Reader who kept reading", {
  store <- local_orientation_backend_store("memory", "reader-1")
  expect_orientation_waiting_contract(store, "reader-1")
})

testthat::test_that("new picks wait in PostgreSQL for a Reader who kept reading", {
  store <- local_orientation_backend_store("postgres", "reader-1")
  expect_orientation_waiting_contract(store, "reader-1")
})

testthat::test_that("the hold is long with picks left and short without", {
  now <- as.POSIXct("2026-09-02 12:00:00", tz = "UTC")
  held <- function(hours, state = "open") {
    !is.null(orientation_held_until(
      now - hours * 3600,
      list(list(state = state)),
      now = now
    ))
  }
  testthat::expect_null(orientation_held_until(NULL, list(), now = now))
  testthat::expect_identical(held(17), TRUE)
  testthat::expect_identical(held(19), FALSE)
  testthat::expect_identical(held(0.5, "read"), TRUE)
  testthat::expect_identical(held(2, "read"), FALSE)
})

testthat::test_that("the page says what came in since the picks were started", {
  store <- local_orientation_backend_store("memory", "reader-1")
  orientation <- seed_orientation_backend(
    store,
    "reader-1",
    candidate_limit = 2L
  )
  render <- function(...) {
    state <- orientation_status(store, "reader-1")
    page <- xml2::read_html(as.character(orientation_ui(
      state$orientation,
      state$candidates,
      can_look_again = TRUE,
      held = !is.null(state$held_until),
      waiting = state$waiting,
      ...
    )))
    more <- xml2::xml_find_all(page, "//*[@class='orientation-more']")
    gsub("\\s+", " ", trimws(xml2::xml_text(more)))
  }

  testthat::expect_identical(render(), character())
  open_orientation_pick(store, "reader-1", orientation, 1L)
  testthat::expect_identical(
    render(),
    "4 stories have arrived since. These picks stay while you read them. Look again"
  )
  testthat::expect_identical(render(preparing = TRUE), character())

  current <- store_get_orientation(store, "reader-1")
  current$waiting <- orientation
  current$waiting$revision_id <- "newer"
  store_save_orientation(store, current)
  testthat::expect_identical(
    render(),
    "1 new pick is ready. Show the new pick"
  )
  open_orientation_pick(store, "reader-1", orientation, 2L)
  testthat::expect_identical(render(), character())

  current$waiting$cards <- list()
  store_save_orientation(store, current)
  store_mark_unread(store, "reader-1", orientation$cards[[2L]]$entry_id)
  testthat::expect_identical(
    render(),
    "Rill looked again, and nothing new stands out."
  )
})

testthat::test_that("the Reader decides when to see the new picks", {
  store <- local_orientation_backend_store("memory", "reader-1")
  orientation <- seed_orientation_backend(store, "reader-1")
  open_orientation_pick(store, "reader-1", orientation, 1L)
  current <- store_get_orientation(store, "reader-1")
  current$waiting <- orientation
  current$waiting$revision_id <- "newer"
  store_save_orientation(store, current)
  config <- rill_config()
  config$actor_id <- "reader-1"
  config$orientation_enabled <- FALSE
  config$refresh_on_start <- FALSE
  revision <- \() store_get_orientation(store, "reader-1")$revision_id

  shiny::testServer(rill_server(config, store), {
    session$flushReact()
    session$setInputs(show_new_picks = list(revision_id = "another"))
    testthat::expect_identical(revision(), orientation$revision_id)
    session$setInputs(show_new_picks = list(revision_id = "newer"))
    testthat::expect_identical(revision(), "newer")
    testthat::expect_identical(
      orientation_session$state()$orientation$revision_id,
      "newer"
    )
  })
})

testthat::test_that("new picks wait until nobody is on the page", {
  store <- local_orientation_backend_store("memory", "reader-1")
  orientation <- seed_orientation_backend(store, "reader-1")
  config <- rill_config()
  config$actor_id <- "reader-1"
  config$demo_mode <- FALSE
  config$orientation_enabled <- TRUE
  config$agent_policy_url <- "https://provider.example/privacy"
  config$refresh_on_start <- FALSE
  confirm_test_orientation_destination(store, config)
  revision <- \() store_get_orientation(store, "reader-1")$revision_id
  checks <- 0L
  status <- orientation_status
  testthat::local_mocked_bindings(
    orientation_status = function(...) {
      state <- status(...)
      state$due <- TRUE
      state
    },
    maintain_orientation_async = function(...) {
      checks <<- checks + 1L
      list(status = "current")
    },
    orientation_cooldown = \(...) 0
  )

  shiny::testServer(rill_server(config, store), {
    session$flushReact()
    testthat::expect_identical(checks, 1L)

    session$setInputs(orientation_in_use = TRUE)
    current <- store_get_orientation(store, "reader-1")
    current$waiting <- orientation
    current$waiting$revision_id <- "newer"
    store_save_orientation(store, current)
    bump_refresh()
    session$flushReact()
    testthat::expect_identical(revision(), orientation$revision_id)
    testthat::expect_length(orientation_session$state()$waiting, 2L)
    testthat::expect_identical(checks, 1L)

    # The Reader has gone here, but not on their phone.
    orientation_set_in_use(store, "reader-1", "phone", TRUE)
    session$setInputs(orientation_in_use = FALSE)
    testthat::expect_identical(revision(), orientation$revision_id)
    orientation_set_in_use(store, "reader-1", "phone", FALSE)
    session$flushReact()
    testthat::expect_identical(revision(), "newer")
    testthat::expect_identical(checks, 2L)

    session$setInputs(orientation_in_use = TRUE)
  })
  testthat::expect_identical(
    shiny::isolate(orientation_in_use(store, "reader-1")),
    FALSE
  )
})

testthat::test_that("opening a pick is timed to the fraction of a second", {
  store <- local_orientation_backend_store("memory", "reader-1")
  orientation <- seed_orientation_backend(store, "reader-1")
  config <- rill_config()
  config$actor_id <- "reader-1"
  config$orientation_enabled <- FALSE
  config$refresh_on_start <- FALSE
  card <- orientation$cards[[1L]]

  shiny::testServer(rill_server(config, store), {
    session$flushReact()
    before <- Sys.time()
    session$setInputs(
      select_entry = c(
        list(id = card$entry_id, surface = "orientation", position = 1L),
        orientation[c("orientation_id", "revision_id")],
        card[c("card_id", "document_id", "basis_hash", "rationale_hash")]
      )
    )
    testthat::expect_gte(
      as.numeric(store_orientation_touched_at(store, "reader-1", orientation)),
      as.numeric(before) - 1e-3
    )
  })
})
