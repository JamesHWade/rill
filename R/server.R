# `later` and `onFlushed` callbacks run outside any reactive context, so
# reading a reactive value there fails, and an uncaught error in a `later`
# callback stops the app for every Reader. Run them in the session's reactive
# domain, isolated, and log failures instead.
rill_session_callback <- function(session, callback) {
  force(session)
  force(callback)
  function(...) {
    tryCatch(
      shiny::withReactiveDomain(session, shiny::isolate(callback(...))),
      error = function(error) {
        telemetry_log(
          "error",
          "session.callback_failed",
          list("error.type" = class(error)[[1L]])
        )
        invisible(NULL)
      }
    )
  }
}

rill_server <- function(
  config,
  store,
  preview_fetch = queue_preview_fetch_async,
  link_preview_fetch = link_preview_fetch_async,
  links = sent_link_fetcher(store)
) {
  force(config)
  force(store)
  force(links)

  function(input, output, session, reader_id = config$actor_id) {
    actor_id <- reader_id
    preview_src <- queue_preview_server(
      store,
      actor_id,
      session,
      fetch = preview_fetch
    )
    link_preview_session <- link_preview_server(
      input,
      session,
      config,
      store,
      actor_id,
      fetch = link_preview_fetch,
      on_added = \(entry_id) bump_entry_refresh(entry_id)
    )
    session_id <- rill_id(
      "session",
      actor_id,
      session$token,
      utc_now(),
      stats::runif(1)
    )
    selected_id <- shiny::reactiveVal(NULL)
    orientation_requested <- shiny::reactiveVal(FALSE)
    selected_document_id <- shiny::reactiveVal(NULL)
    reading_copy <- shiny::reactiveVal(NULL)
    cached_reading_copy <- NULL
    opening_telemetry <- reading_telemetry(config$telemetry_enabled)
    queue_request_id <- shiny::reactiveVal(NULL)
    queue_telemetry <- view_telemetry(
      config$telemetry_enabled,
      "queue.view",
      "queue",
      "visible_ms"
    )
    shiny::observeEvent(
      input$queue_view_request,
      {
        request <- input$queue_view_request
        if (
          !is.list(request) ||
            !store_scalar_string(request$id) ||
            !grepl("^[a-f0-9]{32}$", request$id) ||
            !isTRUE(
              request$view %in%
                c("today", "week", "month", "unread", "all", "saved", "starred")
            )
        ) {
          return()
        }
        queue_request_id(request$id)
        queue_telemetry$begin(request$id, request$view)
      },
      priority = 2000
    )
    shiny::observeEvent(input$queue_view_visible, {
      request <- input$queue_view_visible
      if (!is.list(request)) {
        return()
      }
      queue_telemetry$complete(
        request$id,
        request$elapsed_ms,
        request$dom_ready_ms
      )
    })
    preparation_tick <- shiny::reactiveVal(0L)
    link_tick <- shiny::reactiveVal(0L)
    today_preparation_pending <- shiny::reactiveVal(FALSE)
    selected_orientation_provenance <- shiny::reactiveVal(NULL)
    # The page the open story came from, unless it was the queue or Orientation.
    selected_page <- shiny::reactiveVal(NULL)
    # Why the open copy isn't the story's current one: "newsletter" when an issue
    # used it, "highlight" when the Reader marked something in it, or "answer" when
    # Ask Rill quoted it.
    older_copy <- shiny::reactiveVal(NULL)
    selected_position <- shiny::reactiveVal(NA_integer_)
    selected_feed <- shiny::reactiveVal(NULL)
    selected_orientation_theme <- shiny::reactiveVal(NULL)
    selected_folder <- shiny::reactiveVal(NULL)
    selected_group_ids <- shiny::reactiveVal(character())
    selected_ungrouped <- shiny::reactiveVal(FALSE)
    selected_group_match <- shiny::reactiveVal("any")
    feed_groups <- shiny::reactive({
      refresh_tick()
      feed_management_tick()
      store_list_groups(store, actor_id)
    })
    browse_queue_pending <- shiny::reactiveVal(FALSE)
    retained_ids <- shiny::reactiveVal(character())
    retained_context <- shiny::reactiveVal(NULL)
    refresh_tick <- shiny::reactiveVal(0L)
    queue_state_tick <- shiny::reactiveVal(0L)
    selected_state_tick <- shiny::reactiveVal(0L)
    library_state_tick <- shiny::reactiveVal(0L)
    library_refresh_cancel <- NULL
    feed_management_tick <- shiny::reactiveVal(0L)
    status_text <- shiny::reactiveVal(NULL)
    status_kind <- shiny::reactiveVal("info")
    preparation_failures <- shiny::reactiveVal(list())
    memory_access <- if (isTRUE(config$reader_memory_enabled)) {
      authorize <- session$userData$rill_reader_authorize
      if (is.null(authorize) && identical(config$identity_mode, "local")) {
        authorize <- function() TRUE
      }
      reader_memory_access(store, actor_id, authorize)
    } else {
      NULL
    }
    bump_refresh <- function(feeds_changed = FALSE) {
      refresh_tick(shiny::isolate(refresh_tick()) + 1L)
      if (feeds_changed) {
        feed_management_tick(shiny::isolate(feed_management_tick()) + 1L)
      }
    }

    # An error in an observer ends the session, so reading actions report
    # store failures instead. A story can leave the Library while its queue
    # is on screen, for example after archiving on another device.
    attempt_reader_action <- function(action, failure) {
      tryCatch(action(), error = function(error) {
        if (inherits(error, "rill_entry_forbidden")) {
          shiny::showNotification(
            "That story is no longer in your Library.",
            type = "warning"
          )
        } else {
          telemetry_log(
            "warn",
            "reader.action_failed",
            list("error.type" = class(error)[[1L]])
          )
          shiny::showNotification(failure, type = "error")
        }
        bump_refresh()
        NULL
      })
    }

    # Counts and Orientation depend on which stories are unread. Starring and
    # saving change that only for an old story its Reader never opened, so the
    # reader's own Star and Save leave them alone.
    bump_entry_refresh <- function(entry_id, counts = TRUE) {
      queue_state_tick(shiny::isolate(queue_state_tick()) + 1L)
      if (identical(entry_id, shiny::isolate(selected_id()))) {
        selected_state_tick(shiny::isolate(selected_state_tick()) + 1L)
      }
      if (!counts) {
        return(invisible(NULL))
      }
      session$onFlushed(
        function() {
          if (is.function(library_refresh_cancel)) {
            library_refresh_cancel()
          }
          library_refresh_cancel <<- later::later(
            function() {
              library_refresh_cancel <<- NULL
              if (!session$isClosed()) {
                shiny::withReactiveDomain(
                  session,
                  shiny::isolate({
                    library_state_tick(library_state_tick() + 1L)
                  })
                )
              }
            },
            0.15
          )
        },
        once = TRUE
      )
    }
    session$onSessionEnded(function() {
      if (is.function(library_refresh_cancel)) library_refresh_cancel()
    })

    acknowledge_orientation_queue <- function() {
      session$onFlushed(
        \() session$sendCustomMessage("rill-browse-queue-ready", list()),
        once = TRUE
      )
    }

    # The search in progress, or NULL.
    search_query <- shiny::reactive({
      query <- trimws(input$story_search %||% "")
      if (length(parse_search_query(query))) query
    })

    current_context <- function() {
      view <- input$view %||% "unread"
      list(
        view = view,
        feed_id = selected_feed(),
        folder = selected_folder(),
        group_ids = selected_group_ids(),
        group_match = selected_group_match(),
        ungrouped = selected_ungrouped(),
        theme_entry_ids = selected_orientation_theme()$entry_ids,
        sort = input$story_sort %||% "newest",
        search = search_query(),
        calendar = if (view %in% c("today", "week", "month")) {
          calendar_window()$window
        }
      )
    }

    clear_selection <- function(clear_retained = TRUE) {
      selected_id(NULL)
      reading_copy(NULL)
      cached_reading_copy <<- NULL
      selected_document_id(NULL)
      selected_orientation_provenance(NULL)
      selected_page(NULL)
      older_copy(NULL)
      selected_position(NA_integer_)
      if (clear_retained) {
        retained_ids(character())
        retained_context(NULL)
      }
      invisible(NULL)
    }

    retain_entry <- function(entry_id) {
      context <- current_context()
      ids <- retained_ids()
      if (!identical(retained_context(), context)) {
        ids <- character()
      }
      retained_context(context)
      retained_ids(unique(c(ids, entry_id)))
    }

    # Opened stories stay in the queue until the Reader asks for a fresh one. The
    # story on screen keeps its place, so Previous and Next still work from it.
    shiny::observeEvent(
      input$refresh_queue,
      {
        on_screen <- if (isTRUE(input$refresh_queue$reading)) selected_id()
        retained_ids(intersect(retained_ids(), as.character(on_screen)))
      },
      ignoreInit = TRUE
    )

    record_event <- function(
      type,
      entry_id = NULL,
      surface = "reader",
      position = NULL,
      payload = list(),
      event_id = NULL,
      happened_at = NULL
    ) {
      event <- list(
        event_id = event_id %||%
          rill_id("event", session_id, type, utc_now(), stats::runif(1)),
        reader_id = actor_id,
        entry_id = entry_id,
        session_id = session_id,
        event_type = type,
        happened_at = happened_at %||%
          format(
            Sys.time(),
            "%Y-%m-%d %H:%M:%OS3 UTC",
            tz = "UTC"
          ),
        surface = surface,
        position = position,
        payload = payload
      )
      tryCatch(
        store_record_event(store, event),
        error = function(error) {
          telemetry_log(
            "warn",
            "event.write_failed",
            list("event.type" = type, "error.type" = class(error)[[1]])
          )
        }
      )
      invisible(event)
    }

    if (usage_enabled(config)) {
      shiny::observeEvent(input$app_opened, {
        opened <- input$app_opened
        if (
          !is.list(opened) ||
            !store_scalar_string(opened$id) ||
            !store_scalar_string(opened$visit) ||
            !grepl("^[0-9a-f]{8}$", opened$visit) ||
            !store_scalar_string(opened$device) ||
            !opened$device %in% c("phone", "computer")
        ) {
          return()
        }
        record_event(
          "app_opened",
          event_id = rill_id("app-open", actor_id, opened$id),
          surface = "app",
          payload = list(
            device = opened$device,
            visit = opened$visit,
            pick = if (store_scalar_string(opened$pick)) opened$pick
          )
        )
      })
    }

    library_feeds <- shiny::reactive({
      refresh_tick()
      library_state_tick()
      store_list_feeds(store, actor_id, active_only = FALSE)
    })
    feeds <- shiny::reactive({
      rows <- library_feeds()
      rows <- rows[rows$status == "active", , drop = FALSE]
      rownames(rows) <- NULL
      rows
    })

    calendar_window <- shiny::reactive({
      view <- input$view %||% "unread"
      if (view %in% c("today", "week", "month")) {
        shiny::invalidateLater(60 * 1000, session)
      }
      now <- reader_calendar_now()
      timezone <- normalize_reader_timezone(input$reader_timezone)
      list(
        now = now,
        timezone = timezone,
        window = entry_view_window(view, now, timezone)
      )
    })

    # The queue loads stories in pages. One extra row shows whether more
    # exist, and asking for more past the loaded page raises the limit.
    queue_page_size <- 150L
    queue_limit <- shiny::reactiveVal(queue_page_size)
    queue_as_of <- NULL
    queue_query <- shiny::reactive({
      refresh_tick()
      queue_state_tick()
      calendar <- calendar_window()
      queue_telemetry$activate()
      telemetry_local_span("queue.entries")
      # Read before the list, so a bulk change never covers an unseen arrival.
      queue_as_of <<- store_library_as_of(store)
      # A Reader who searches is looking for a story, read or not.
      view <- input$view %||% "unread"
      search <- search_query()
      store_list_entries(
        store,
        actor_id,
        view = if (!is.null(search) && view == "unread") "all" else view,
        feed_id = selected_feed(),
        folder = selected_folder(),
        group_ids = selected_group_ids(),
        group_match = selected_group_match(),
        ungrouped = selected_ungrouped(),
        limit = queue_limit() + 1L,
        sort = input$story_sort %||% "newest",
        now = calendar$now,
        timezone = calendar$timezone,
        include_content = FALSE,
        entry_ids = selected_orientation_theme()$entry_ids,
        search = search
      )
    })
    queue_entries <- shiny::reactive({
      utils::head(queue_query(), queue_limit())
    })
    queue_has_more <- shiny::reactive({
      nrow(queue_query()) > queue_limit()
    })

    orientation_session <- orientation_server(
      input,
      session,
      config,
      store,
      actor_id,
      session_id,
      selected_id,
      refresh_tick,
      library_state_tick,
      bump_refresh
    )
    newsletter_session <- newsletter_server(
      input,
      output,
      session,
      config,
      store,
      actor_id,
      session_id,
      selected_id
    )

    entries <- shiny::reactive({
      rows <- queue_entries()
      ids <- retained_ids()
      if (
        !length(ids) ||
          !identical(retained_context(), current_context())
      ) {
        return(rows)
      }

      missing_ids <- setdiff(ids, as.character(rows$entry_id))
      if (!length(missing_ids)) {
        return(rows)
      }
      telemetry_local_span("queue.retained_entries")
      retained <- store_list_entries(
        store,
        actor_id,
        view = "all",
        feed_id = selected_feed(),
        folder = selected_folder(),
        group_ids = selected_group_ids(),
        group_match = selected_group_match(),
        ungrouped = selected_ungrouped(),
        limit = 500L,
        sort = input$story_sort %||% "newest",
        include_content = FALSE,
        entry_ids = missing_ids
      )
      combined <- rbind(rows, retained)
      combined[
        entry_sort_index(combined, input$story_sort %||% "newest"),
        ,
        drop = FALSE
      ]
    })

    shiny::observe({
      ids <- selected_group_ids()
      valid <- intersect(ids, feed_groups()$group_id)
      if (!identical(ids, valid)) {
        clear_selection()
        selected_group_ids(valid)
      }
    })

    selected_feed_title <- shiny::reactive({
      if (selected_ungrouped()) {
        return("Ungrouped")
      }
      if (length(selected_group_ids())) {
        groups <- feed_groups()
        names <- groups$name[match(selected_group_ids(), groups$group_id)]
        return(paste(
          names,
          collapse = if (selected_group_match() == "all") " + " else " or "
        ))
      }
      if (!is.null(selected_folder())) {
        return(selected_folder())
      }
      feed_id <- selected_feed()
      if (is.null(feed_id)) {
        return(NULL)
      }
      feed_rows <- feeds()
      title <- feed_rows$title[feed_rows$feed_id == feed_id]
      if (length(title)) title[[1]] else NULL
    })

    selected_entry <- shiny::reactive({
      opening_telemetry$activate()
      entry_id <- selected_id()
      shiny::req(entry_id)
      refresh_tick()
      selected_state_tick()
      entry <- telemetry_span(
        "store.entry.lookup",
        store_get_entry(store, actor_id, entry_id)
      )
      if (!is.null(entry)) {
        entry$library_access <- TRUE
        return(entry)
      }
      if (!is.null(selected_document_id())) {
        entry <- store_get_entry_for_document_pin(
          store,
          actor_id,
          selected_document_id()
        )
      }
      if (!is.null(entry)) {
        entry$library_access <- FALSE
      }
      entry
    })

    # The page may show a story before the server refuses to open it. Until the
    # page says the open story is back, an action is meant for the refused one.
    refused_request <- NULL
    story_shown <- \() is.null(refused_request)
    shown_entry <- function() {
      shiny::req(story_shown())
      selected_entry()
    }
    shiny::observeEvent(input$refusal_seen, {
      if (identical(input$refusal_seen, refused_request)) {
        refused_request <<- NULL
      }
    })

    # NULL when the open story is a link that has no text yet.
    selected_copy <- shiny::reactive({
      opening_telemetry$activate()
      shiny::req(selected_id())
      # The copy depends on which story is selected, not on its read, star, or
      # save state. Refreshes therefore don't rebuild the article, which would
      # lose focus, text selection, and scroll position.
      entry <- shiny::isolate(selected_entry())
      shiny::req(!is.null(entry))
      document_id <- selected_document_id()
      if (!is.null(document_id)) {
        document <- telemetry_span(
          "store.pinned_copy.lookup",
          store_get_document_by_id(store, actor_id, document_id)
        )
        if (
          is.null(document) ||
            !identical(document$entry_id, entry$entry_id)
        ) {
          cli::cli_abort(
            "The Orientation reading copy is no longer available.",
            class = "rill_orientation_document_missing"
          )
        }
        return(document)
      }
      current <- reading_copy() %||% cached_reading_copy
      if (!is.null(current) && identical(current$entry_id, entry$entry_id)) {
        return(current)
      }
      document <- reading_document(store, actor_id, entry)
      cached_reading_copy <<- document
      if (is.null(document)) {
        link_tick()
      }
      document
    })
    # Whatever needs the story's text waits until there is some.
    selected_document <- shiny::reactive(shiny::req(selected_copy()))

    # The story that has an open link's page, when the link gave way to it. The
    # browser opens that story, so nothing looks for the link again.
    link_moved_to <- function(entry_id) {
      for (change in rev(shiny::isolate(links$changed(actor_id)))) {
        if (identical(change$entry_id, entry_id)) {
          return(if (!identical(change$now_at, entry_id)) change$now_at)
        }
      }
      NULL
    }
    selected_link <- sent_link_watch(
      session,
      store,
      actor_id,
      selected_id,
      selected_copy,
      arrived = function(entry_id) {
        if (is.null(link_moved_to(entry_id))) {
          link_tick(shiny::isolate(link_tick()) + 1L)
          bump_entry_refresh(entry_id)
        }
      }
    )

    # A link sent from any device, or from this page, shows up without a reload.
    heard_links <- 0L
    hear_links <- function() {
      news <- links$changed(actor_id, since = heard_links)
      if (length(news)) {
        heard_links <<- news[[length(news)]]$number
      }
      news
    }
    shiny::isolate(hear_links())
    shiny::observeEvent(
      links$changed(actor_id),
      {
        open <- selected_id()
        for (change in hear_links()) {
          bump_entry_refresh(
            link_moved_to(change$entry_id) %||% change$now_at
          )
          if (
            identical(change$entry_id, open) && !identical(change$now_at, open)
          ) {
            session$sendCustomMessage(
              "rill-open-story",
              list(id = change$now_at, instead_of = open)
            )
          }
        }
        if (is.null(link_moved_to(open))) {
          link_tick(link_tick() + 1L)
        }
      },
      ignoreInit = TRUE
    )

    sent_link_form_server(input, session, store, actor_id, links)

    shiny::observeEvent(
      input$retry_link,
      {
        shiny::req(selected_link())
        if (is.na(links$request(actor_id, selected_id(), retry = TRUE))) {
          shiny::showNotification(
            "Rill couldn't try again just now. Wait a moment, then try again.",
            type = "error"
          )
        }
      },
      ignoreInit = TRUE
    )

    if (!is.null(memory_access)) {
      reader_memory_server(
        "memory",
        memory_access,
        selected_document,
        demo = config$demo_mode
      )
    }

    ask_rill_session <- ask_rill_server(
      input,
      output,
      session,
      config,
      store,
      reader_id = actor_id,
      session_id = session_id,
      document = selected_document,
      orientation_selection = selected_orientation_provenance,
      memory_access = memory_access,
      story_shown = story_shown
    )
    resumed_document <- ask_rill_session$resume()
    if (!is.null(resumed_document)) {
      selected_id(resumed_document$entry_id)
      selected_document_id(resumed_document$document_id)
    }
    verdicts <- orientation_verdicts_server(
      session,
      store,
      actor_id,
      orientation_session$destination
    )
    feedback_controller <- reader_feedback_server(
      store,
      actor_id,
      session,
      partial = ask_rill_session$partial,
      verdict_dialog = verdicts$dialog
    )
    answer_notes_server(input, session, store, config, actor_id)

    article_preparer <- article_preparation_controller(
      store,
      config,
      actor_id,
      updated = function(id, result) {
        if (session$isClosed()) {
          return(invisible(NULL))
        }
        shiny::withReactiveDomain(
          session,
          shiny::isolate({
            if (!is.null(result)) {
              preparation_failures(Filter(
                function(failure) {
                  !identical(failure$entry_id, id)
                },
                preparation_failures()
              ))
            }
            if (!is.null(result$failure)) {
              result$failure$entry_id <- id
              preparation_failures(utils::tail(
                c(preparation_failures(), list(result$failure)),
                20L
              ))
              status_kind("warning")
              status_text(
                "Some full articles aren't ready. You can still read their feed copies."
              )
            } else if (!is.null(result) && !length(preparation_failures())) {
              status_kind("success")
              status_text("Full article prepared. Load it when you're ready.")
            }
            preparation_tick(preparation_tick() + 1L)
          })
        )
      },
      idle = function() {
        if (session$isClosed()) {
          return(invisible(NULL))
        }
        shiny::withReactiveDomain(
          session,
          shiny::isolate({
            if (today_preparation_pending()) {
              today_preparation_pending(FALSE)
              if (!length(preparation_failures())) {
                status_kind("success")
                status_text(
                  "Finished checking today's stories for full articles."
                )
              }
            }
          })
        )
      }
    )
    shiny::observeEvent(
      selected_id(),
      {
        opening_telemetry$activate()
        if (!is.null(selected_document_id())) {
          return(invisible(NULL))
        }
        if (full_reading_document(selected_document())) {
          return(invisible(NULL))
        }
        entry_id <- selected_id()
        context <- telemetry_context()
        session$onFlushed(
          function() {
            if (!session$isClosed()) {
              article_preparer$request(entry_id, context = context)
            }
          },
          once = TRUE
        )
      },
      ignoreNULL = TRUE
    )

    feed_refresh <- feed_refresh_server(
      input,
      session,
      config,
      store,
      actor_id,
      status_kind,
      status_text,
      record_event,
      bump_refresh,
      request_preparation = function() {
        article_preparer$request(preparation_candidates(
          store,
          actor_id,
          backend = config$defuddle_backend
        ))
      }
    )

    navigation_groups <- shiny::reactive({
      group_navigation_index(feeds(), feed_groups())
    })

    output$feed_nav <- shiny::renderUI({
      telemetry_local_span("navigation.render")
      feed_navigation_ui(
        feeds(),
        navigation_groups,
        selected_feed,
        selected_group_ids,
        selected_ungrouped,
        selected_folder,
        \() shiny::isolate(input$open_feed_groups),
        # Stories kept from archived Feeds are in Unread too.
        unread = sum(library_feeds()$unread_count)
      )
    })

    reading_group_choices <- NULL
    shiny::observeEvent(feed_groups(), {
      groups <- feed_groups()
      if (identical(groups, reading_group_choices)) {
        return()
      }
      reading_group_choices <<- groups
      shiny::updateSelectizeInput(
        session,
        "reading_groups",
        choices = stats::setNames(groups$group_id, groups$name),
        selected = intersect(
          input$reading_groups %||% character(),
          groups$group_id
        )
      )
    })
    shiny::observeEvent(
      selected_group_ids(),
      {
        shiny::updateSelectizeInput(
          session,
          "reading_groups",
          selected = selected_group_ids()
        )
      },
      ignoreNULL = FALSE
    )
    shiny::observeEvent(selected_group_match(), {
      shiny::updateRadioButtons(
        session,
        "reading_group_match",
        selected = selected_group_match()
      )
    })

    feed_search <- feed_search_server(
      input,
      session,
      store,
      actor_id,
      status_kind,
      status_text,
      record_event,
      bump_refresh
    )
    feed_review <- feed_review_server(
      input,
      session,
      store,
      actor_id,
      selected_feed,
      record_event,
      bump_refresh
    )
    feed_suggestions <- feed_suggestions_server(
      input,
      session,
      store,
      actor_id,
      feed_search
    )
    feed_management <- feed_management_server(
      input,
      output,
      session,
      store,
      actor_id,
      selected_feed,
      feed_groups,
      feed_management_tick,
      bump_refresh,
      record_event,
      status_kind,
      status_text,
      feed_refresh,
      feed_search,
      feed_review,
      feed_suggestions
    )

    output$orientation_destination_settings <- shiny::renderUI({
      orientation_destination_settings_ui(orientation_session$destination())
    })

    output$list_title <- shiny::renderUI({
      label <- switch(
        input$view %||% "unread",
        unread = "Unread",
        all = "All stories",
        starred = "Starred",
        saved = "Saved",
        today = "Today",
        week = "This week",
        month = "This month"
      )
      feed_title <- selected_feed_title()
      if (!is.null(feed_title)) {
        label <- paste(label, "\u00b7", feed_title)
      }
      theme <- selected_orientation_theme()
      if (!is.null(theme)) {
        label <- paste(label, "\u00b7", theme$name)
      }
      shiny::tags$h1(label)
    })

    output$calendar_context <- shiny::renderUI({
      calendar <- calendar_window()
      window <- calendar$window
      if (is.null(window$since)) {
        return(NULL)
      }
      timezone <- calendar$timezone
      start <- as.Date(format(window$since, "%Y-%m-%d", tz = timezone))
      end <- as.Date(format(window$before, "%Y-%m-%d", tz = timezone)) - 1L
      date_label <- function(date) sub("  ", " ", format(date, "%b %e, %Y"))
      label <- date_label(start)
      if (end != start) {
        label <- paste(label, "\u2013", date_label(end))
      }
      zone_label <- format(calendar$now, "%Z", tz = timezone)
      if (!identical(input$reader_timezone, timezone)) {
        zone_label <- "UTC (browser time zone unavailable)"
      }
      shiny::tags$p(
        class = "calendar-context",
        title = paste0(
          "Published from midnight on ",
          date_label(start),
          " to midnight after ",
          date_label(end),
          " in ",
          timezone,
          ". Uses the time added when no publication time is available."
        ),
        label,
        shiny::tags$span(class = "calendar-zone", paste("\u00b7", zone_label))
      )
    })

    output$story_count <- shiny::renderUI({
      count <- nrow(queue_entries())
      label <- if (queue_has_more()) {
        paste("More than", count, "stories")
      } else {
        paste(count, if (count == 1L) "story" else "stories")
      }
      shiny::tags$span(
        class = "story-count",
        title = label,
        `aria-label` = label,
        if (queue_has_more()) paste0(count, "+") else count
      )
    })

    output$orientation_queue_status <- shiny::renderUI({
      if (!is.null(selected_id())) {
        return(NULL)
      }
      state <- orientation_session$state()
      orientation_queue_status_ui(
        state$orientation,
        state$candidates,
        preparing = orientation_session$preparing(),
        failure = orientation_session$display_failure(),
        processing_note = orientation_processing_note(
          store,
          state$orientation,
          config,
          destination_state = orientation_session$destination(),
          preparing = orientation_session$preparing()
        )
      )
    })
    shiny::outputOptions(
      output,
      "orientation_queue_status",
      suspendWhenHidden = FALSE
    )

    output$prepare_today_control <- shiny::renderUI({
      if (!identical(input$view, "today")) {
        return(NULL)
      }
      shiny::tagList(
        prepare_today_button(),
        if (length(preparation_failures())) {
          shiny::actionLink("preparation_details", "Preparation details")
        }
      )
    })

    a_day_ago <- \() reader_calendar_now() - 24 * 60 * 60
    # What the menu calls older than a day, so choosing it marks what it counted.
    counted_before <- NULL
    output$read_actions <- shiny::renderUI({
      # These act on every story in scope, not only on the ones found.
      if (is.null(search_query())) read_actions_ui()
    })
    output$read_action_choices <- shiny::renderUI({
      refresh_tick()
      library_state_tick()
      # The queue sets the cutoff, so a count never includes a later arrival.
      shiny::isolate(queue_query())
      unread <- function(before = NULL) {
        store_count_unread(
          store,
          actor_id,
          feed_id = selected_feed(),
          folder = selected_folder(),
          group_ids = selected_group_ids(),
          group_match = selected_group_match(),
          ungrouped = selected_ungrouped(),
          before = before,
          as_of = queue_as_of
        )
      }
      counted_before <<- a_day_ago()
      read_action_choices_ui(
        unread(),
        unread(before = counted_before),
        selected_feed_title()
      )
    })
    # Counted ahead, so the numbers are there when the menu opens.
    shiny::outputOptions(
      output,
      "read_action_choices",
      suspendWhenHidden = FALSE
    )

    output$search_status <- shiny::renderUI({
      search <- search_query()
      if (is.null(search)) {
        return(NULL)
      }
      search_status_ui(
        search,
        nrow(queue_entries()),
        queue_has_more(),
        input$view %||% "unread",
        selected_feed_title()
      )
    })

    queue_batch <- queue_batch_server(
      current_context,
      input,
      \() match(selected_id(), entries()$entry_id, nomatch = 0L)
    )
    queue_limit_context <- NULL
    shiny::observeEvent(current_context(), {
      context <- current_context()
      if (!identical(context, queue_limit_context)) {
        queue_limit_context <<- context
        queue_limit(queue_page_size)
      }
    })
    shiny::observeEvent(
      input$queue_more,
      {
        if (queue_has_more() && queue_batch() + 30L > nrow(queue_entries())) {
          queue_limit(queue_limit() + queue_page_size)
        }
      },
      ignoreInit = TRUE,
      priority = 10
    )
    render_queue_cards <- queue_card_renderer()
    find_matches <- search_match_finder(store, actor_id)
    output$story_list <- shiny::renderUI({
      queue_telemetry$activate()
      span <- telemetry_local_span("queue.render")
      rows <- entries()
      total <- nrow(rows)
      rows <- utils::head(rows, queue_batch())
      search <- search_query()
      rendered <- render_queue_cards(
        rows,
        selected_id(),
        preview_src,
        find_matches(rows, search)
      )
      telemetry_attributes(
        span,
        list(
          "queue.view" = input$view %||% "unread",
          "queue.rows" = nrow(rows),
          "queue.available_rows" = total,
          "queue.cards_built" = rendered$built
        )
      )
      queue_telemetry$annotate(list(
        "queue.view" = input$view %||% "unread",
        "queue.rows" = nrow(rows),
        "queue.available_rows" = total,
        "queue.timezone" = calendar_window()$timezone,
        "queue.since" = as.character(calendar_window()$window$since),
        "queue.before" = as.character(calendar_window()$window$before)
      ))
      request_id <- queue_request_id()
      session$onFlushed(\() queue_telemetry$flushed(request_id), once = TRUE)
      more <- min(30L, total - nrow(rows))
      shiny::tags$div(
        class = "queue-batch",
        `data-queue-view` = input$view %||% "unread",
        `data-queue-request` = queue_request_id() %||% "",
        `data-queue-context` = digest::digest(
          current_context(),
          algo = "xxhash64"
        ),
        if (!total && !is.null(search)) {
          empty_search_ui(
            search,
            narrowed = !(input$view %||% "unread") %in%
              c("unread", "all") ||
              !is.null(selected_feed_title())
          )
        } else if (!total) {
          empty_story_list(
            input$view %||% "unread",
            selected_feed_title()
          )
        },
        interleave_day_headings(
          rendered$cards,
          if ((input$story_sort %||% "newest") %in% c("newest", "oldest")) {
            queue_day_headings(rows, calendar_window()$timezone)
          }
        ),
        if (nrow(rows) < total || queue_has_more()) {
          shiny::tags$button(
            id = "queue_more",
            type = "button",
            class = "btn btn-outline-secondary queue-more",
            if (more > 0L) {
              sprintf(
                "Show %d more %s",
                more,
                if (more == 1L) "story" else "stories"
              )
            } else {
              "Show more stories"
            }
          )
        }
      )
    })

    # Draws the open story again in place of the refused one.
    reader_redraw <- shiny::reactiveVal(0L)
    refuse_selection <- function(request) {
      refused_request <<- request$request
      session$sendCustomMessage(
        "rill-selection-rejected",
        list(entry_id = request$id, request = request$request)
      )
      reader_redraw(shiny::isolate(reader_redraw()) + 1L)
    }

    story_header <- function(entry, document, pinned = FALSE, older = NULL) {
      preparation <- if (!full_reading_document(document) && !pinned) {
        article_preparation_status(
          store,
          entry$entry_id,
          article_preparer$busy(entry$entry_id),
          backend = config$defuddle_backend
        )
      } else {
        "missing"
      }
      reader_article_header_ui(
        entry,
        document,
        can_prepare = !pinned &&
          isTRUE(has_article_page(entry, entry$site_url)),
        preparation = preparation,
        older_copy = older
      )
    }

    ready_stories_server(input, session, function(entry_id) {
      entry <- store_get_entry(store, actor_id, entry_id)
      if (is.null(entry)) {
        return(NULL)
      }
      entry$library_access <- TRUE
      document <- reading_document(store, actor_id, entry)
      if (is.null(document)) {
        return(NULL)
      }
      # Opening a story marks it as read.
      if (!store_scalar_string(as.character(entry$read_at %||% ""))) {
        entry$read_at <- utc_now()
      }
      list(
        document_id = document$document_id,
        toolbar = reader_toolbar_ui(entry, document),
        header = story_header(entry, document),
        body = reader_document_ui(document, entry_id, "story_list")
      )
    })

    output$reader_toolbar <- shiny::renderUI({
      reader_redraw()
      if (is.null(selected_id())) {
        return(NULL)
      }
      provenance <- selected_orientation_provenance()
      reader_toolbar_ui(
        selected_entry(),
        selected_copy(),
        path = if (!is.null(provenance)) {
          orientation_path(orientation_session$state()$orientation, provenance)
        },
        page = selected_page()
      )
    })

    pick_ratings <- orientation_ratings_server(
      session,
      store,
      actor_id,
      pick = shiny::reactive({
        provenance <- selected_orientation_provenance()
        if (!is.null(selected_id()) && !is.null(provenance)) {
          list(
            provenance = provenance,
            document = selected_document(),
            entry = shiny::isolate(selected_entry())
          )
        }
      }),
      destination_state = orientation_session$destination,
      edited = feedback_controller$edited
    )

    # Apart from the article, so a change here never redraws the story.
    output$story_notes <- shiny::renderUI({
      provenance <- selected_orientation_provenance()
      if (is.null(selected_id()) || is.null(provenance)) {
        return(NULL)
      }
      pick_ratings()
      notes <- orientation_pick_ratings(
        store,
        actor_id,
        provenance$card_id,
        provenance$notes
      )$notes
      story_notes_ui(
        provenance,
        orientation_author(store, actor_id, provenance$agent_run_id),
        dropped = names(Filter(
          \(record) identical(record$rating, "not_helpful"),
          notes
        )),
        effect = orientation_rating_effect(
          shiny::isolate(orientation_session$destination()),
          "note"
        )
      )
    })
    shiny::outputOptions(output, "story_notes", suspendWhenHidden = FALSE)

    passage_links_server(input, session, store, actor_id)
    highlights_session <- highlights_server(
      input,
      output,
      session,
      store,
      actor_id,
      document = shiny::reactive({
        if (!is.null(selected_id())) selected_document()
      }),
      older = shiny::reactive(!is.null(older_copy())),
      uses = function() {
        highlight_uses_text(
          ask_rill_session$destination(),
          newsletter_session$destination()
        )
      }
    )

    reading_question_server(
      input,
      output,
      store,
      actor_id,
      config,
      highlights_session$on_page
    )
    # A story covers the page it was opened from. Anything else leaves the page.
    hide_pages <- function(except = "") {
      if (!identical(except, "newsletter")) {
        newsletter_session$hide()
      }
      if (!identical(except, "highlights")) {
        highlights_session$hide()
      }
    }

    # What the Orientation page and the stream under a pick both show.
    orientation_view <- function() {
      state <- orientation_session$state()
      destination <- orientation_session$destination()
      preparing <- orientation_session$preparing()
      list(
        orientation = state$orientation,
        candidates = state$candidates,
        verdict = verdicts$view(state$orientation, state$candidates),
        preparing = preparing,
        failure = orientation_session$display_failure(),
        can_look_again = isTRUE(destination$enabled) &&
          length(state$candidates) > 0L,
        waiting = state$waiting,
        processing_note = orientation_processing_note(
          store,
          state$orientation,
          config,
          destination_state = destination,
          preparing = preparing
        )
      )
    }

    output$reader_header <- shiny::renderUI({
      telemetry_local_span("article.header.render")
      reader_redraw()
      if (is.null(selected_id()) && newsletter_session$on_page()) {
        # A rating may have changed under Your ratings.
        feedback_controller$edited()
        return(newsletter_session$ui())
      }
      if (is.null(selected_id()) && highlights_session$on_page()) {
        return(highlights_session$ui())
      }
      if (is.null(selected_id())) {
        header <- do.call(
          orientation_ui,
          c(
            orientation_view(),
            list(
              destination = orientation_session$destination(),
              held = !is.null(orientation_session$state()$held_until)
            )
          )
        )
        if (isTRUE(orientation_requested())) {
          header$attribs$id <- "rill-orientation"
        }
        return(header)
      }

      if (is.null(selected_copy())) {
        link <- selected_link()
        shiny::req(identical(link$entry_id, selected_id()))
        return(sent_link_header_ui(selected_entry(), link))
      }
      document <- selected_document()
      preparation_tick()
      pinned <- !is.null(selected_document_id())
      if (!full_reading_document(document) && !pinned) {
        shiny::invalidateLater(30000, session)
      }
      story_header(selected_entry(), document, pinned, older_copy())
    })

    output$reader_body <- shiny::renderUI({
      opening_telemetry$activate()
      reader_redraw()
      if (is.null(selected_id())) {
        return(NULL)
      }
      surface <- if (!is.null(selected_orientation_provenance())) {
        "orientation"
      } else {
        selected_page() %||% "story_list"
      }
      if (is.null(selected_copy())) {
        return(sent_link_body_ui(
          shiny::isolate(selected_entry()),
          surface,
          open_id = opening_telemetry$id()
        ))
      }
      document <- selected_document()
      opening_telemetry$annotate(list(
        "copy.kind" = if (full_reading_document(document)) "full" else "feed"
      ))
      telemetry_span(
        "article.render",
        reader_document_ui(
          document,
          selected_id(),
          surface,
          open_id = opening_telemetry$id()
        )
      )
    })

    # Apart from the article, so a change to the picks never redraws the story.
    output$stream_after <- shiny::renderUI({
      reader_redraw()
      provenance <- selected_orientation_provenance()
      if (is.null(selected_id()) || is.null(provenance)) {
        return(NULL)
      }
      view <- orientation_view()
      # Opening a story marks it as read, and the picks learn that a moment later.
      view$orientation <- orientation_with_open_pick(
        view$orientation,
        provenance,
        read_at = shiny::isolate(selected_entry())$read_at
      )
      do.call(orientation_after_ui, c(view, list(provenance = provenance)))
    })

    shiny::observeEvent(
      input$article_visible,
      {
        report <- input$article_visible
        if (!is.list(report)) {
          return(invisible(NULL))
        }
        opening_telemetry$complete(
          report$id,
          report$elapsed_ms,
          report$dom_ready_ms
        )
      },
      ignoreInit = TRUE
    )

    output$reader_agent_context <- shiny::renderUI({
      telemetry_local_span("article.context.render")
      if (is.null(selected_id())) {
        return(NULL)
      }
      reader_agent_context_ui(selected_entry(), selected_document())
    })
    shiny::outputOptions(
      output,
      "reader_agent_context",
      suspendWhenHidden = FALSE
    )

    output$sidebar_status <- shiny::renderUI({
      text <- status_text()
      if (is.null(text)) {
        return(NULL)
      }
      shiny::tags$p(
        class = paste("sidebar-status", paste0("is-", status_kind())),
        role = if (identical(status_kind(), "error")) "alert" else "status",
        `aria-live` = if (identical(status_kind(), "error")) {
          "assertive"
        } else {
          "polite"
        },
        `aria-atomic` = "true",
        text
      )
    })

    output$export_opml <- shiny::downloadHandler(
      filename = function() {
        paste0("rill-subscriptions-", format(Sys.Date(), "%Y-%m-%d"), ".opml")
      },
      content = function(file) {
        feed_rows <- store_list_feeds(
          store,
          actor_id,
          source_kind = "subscription"
        )
        write_opml(
          feed_rows,
          file,
          title = paste(config$app_name, "subscriptions"),
          groups = store_list_groups(store, actor_id)$name
        )
        record_event(
          "opml_exported",
          surface = "sidebar",
          payload = list(feeds = nrow(feed_rows))
        )
      },
      contentType = "text/x-opml"
    )

    shiny::observeEvent(
      input$view,
      {
        clear_selection()
        if (
          isTRUE(browse_queue_pending()) &&
            identical(input$view, "unread")
        ) {
          browse_queue_pending(FALSE)
          acknowledge_orientation_queue()
        } else {
          selected_orientation_theme(NULL)
        }
      },
      ignoreInit = TRUE,
      priority = 100
    )

    shiny::observeEvent(
      input$story_sort,
      {
        clear_selection()
      },
      ignoreInit = TRUE,
      priority = 100
    )

    shiny::observeEvent(
      input$select_feed,
      {
        clear_selection()
        selected_folder(NULL)
        selected_group_ids(character())
        selected_ungrouped(FALSE)
        selected_feed(input$select_feed$id %||% NULL)
        selected_orientation_theme(NULL)
        record_event(
          "feed_filter",
          surface = "sidebar",
          payload = list(feed_id = selected_feed())
        )
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$search_everywhere,
      {
        selected_orientation_theme(NULL)
        selected_feed(NULL)
        selected_folder(NULL)
        selected_group_ids(character())
        selected_ungrouped(FALSE)
        shiny::updateRadioButtons(session, "view", selected = "all")
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$select_group,
      {
        id <- input$select_group$id
        shiny::req(
          is.character(id),
          length(id) == 1L,
          id == "" || id %in% feed_groups()$group_id
        )
        clear_selection()
        selected_orientation_theme(NULL)
        selected_feed(NULL)
        selected_folder(NULL)
        selected_group_ids(if (nzchar(id)) id else character())
        selected_ungrouped(!nzchar(id))
        selected_group_match("any")
      },
      ignoreInit = TRUE
    )
    shiny::observeEvent(
      input$apply_reading_groups,
      {
        ids <- input$reading_groups %||% character()
        if (!length(ids)) {
          shiny::showNotification(
            "Choose at least one Group to read.",
            type = "warning"
          )
          return()
        }
        shiny::req(all(ids %in% feed_groups()$group_id))
        clear_selection()
        selected_orientation_theme(NULL)
        selected_feed(NULL)
        selected_folder(NULL)
        selected_group_ids(ids)
        selected_ungrouped(FALSE)
        selected_group_match(match.arg(
          input$reading_group_match %||% "any",
          c("any", "all")
        ))
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$select_folder,
      {
        folder <- input$select_folder$id
        shiny::req(
          is.character(folder),
          length(folder) == 1L,
          folder %in% feeds()$folder
        )
        clear_selection()
        selected_orientation_theme(NULL)
        selected_feed(NULL)
        selected_folder(folder)
        record_event("folder_filter", surface = "sidebar")
      },
      ignoreInit = TRUE
    )

    browse_orientation_queue <- function(theme = NULL) {
      clear_selection()
      selected_feed(NULL)
      selected_folder(NULL)
      selected_group_ids(character())
      selected_ungrouped(FALSE)
      selected_orientation_theme(theme)
      shiny::updateTextInput(session, "story_search", value = "")
      browse_queue_pending(!identical(input$view %||% "unread", "unread"))
      shiny::updateRadioButtons(session, "view", selected = "unread")
      bump_refresh()
      if (!isTRUE(browse_queue_pending())) {
        acknowledge_orientation_queue()
      }
    }

    shiny::observeEvent(
      input$browse_orientation_queue,
      {
        browse_orientation_queue()
      },
      ignoreInit = TRUE,
      priority = 100
    )

    shiny::observeEvent(
      input$browse_orientation_theme,
      {
        theme_id <- input$browse_orientation_theme$theme_id %||% NULL
        state <- shiny::isolate(orientation_session$state())
        themes <- Filter(
          \(theme) identical(theme$theme_id, theme_id),
          state$orientation$themes %||% list()
        )
        if (is.null(theme_id) || length(themes) != 1L) {
          shiny::showNotification(
            "That Orientation theme is no longer current.",
            type = "warning"
          )
          bump_refresh()
          return()
        }
        theme <- themes[[1L]]
        browse_orientation_queue(theme)
        record_event(
          "orientation_theme_opened",
          surface = "orientation",
          payload = list(
            theme_id = theme$theme_id,
            orientation_id = state$orientation$orientation_id,
            revision_id = state$orientation$revision_id,
            entry_count = length(theme$entry_ids)
          )
        )
      },
      ignoreInit = TRUE,
      priority = 100
    )

    shiny::observeEvent(
      input$select_entry,
      {
        request <- input$select_entry
        entry_id <- request$id %||% NULL
        if (is.null(entry_id)) {
          return()
        }
        refused_request <<- NULL
        previous_id <- selected_id()
        previous_document_id <- selected_document_id()
        surface <- request$surface %||% "story_list"
        if (
          !surface %in%
            c("story_list", "orientation", "newsletter", "highlights")
        ) {
          surface <- "story_list"
        }
        opening_telemetry$begin(request$telemetry_id, surface)
        opening_id <- opening_telemetry$id()
        session$onFlushed(
          \() opening_telemetry$flushed(opening_id),
          once = TRUE
        )
        opening_telemetry$activate()
        telemetry_local_span("article.selection")
        position <- as.integer(request$position %||% NA_integer_)
        pinned_document_id <- NULL
        cited_copy <- NULL
        provenance <- NULL
        # An issue or a highlight keeps its story after the Reader archives the
        # feed. There is no reading state to change once the Library drops it.
        outside_library <- FALSE
        if (identical(surface, "orientation")) {
          pinned_document_id <- request$document_id %||% NULL
        }
        if (identical(surface, "orientation")) {
          # To the fraction of a second, because a check may have just started.
          selected_at <- Sys.time()
          selection <- tryCatch(
            store_select_orientation_card(
              store,
              reader_id = actor_id,
              orientation_id = request$orientation_id %||% NULL,
              revision_id = request$revision_id %||% NULL,
              card_id = request$card_id %||% NULL,
              entry_id = entry_id,
              document_id = request$document_id %||% NULL,
              basis_hash = request$basis_hash %||% NULL,
              rationale_hash = request$rationale_hash %||% NULL,
              event_id = rill_id(
                "event",
                session_id,
                "entry_opened",
                selected_at,
                stats::runif(1)
              ),
              session_id = session_id,
              selected_at = selected_at
            ),
            error = \(error) error
          )
          if (inherits(selection, "error")) {
            stale <- inherits(selection, "rill_orientation_invalid")
            shiny::showNotification(
              if (stale) {
                "That Orientation selection is no longer current."
              } else {
                "Rill couldn't open that story. Try again."
              },
              type = "warning"
            )
            if (!stale) {
              telemetry_log(
                "warn",
                "orientation.selection_failed",
                list("error.type" = class(selection)[[1L]])
              )
            }
            session$sendCustomMessage(
              "rill-orientation-action-rejected",
              list(action = "select")
            )
            bump_refresh()
            return()
          }
          entry_id <- selection$entry_id
          pinned_document_id <- selection$document_id
          position <- selection$position
          provenance <- selection$provenance
        }
        # Question matches open the current Library entry. Only citations
        # need a lookup to identify the entry and possibly pin an older copy.
        citation <- identical(surface, "highlights") &&
          (!is.null(request$passage_id) || !is.null(request$highlight_id))
        # An answer from Ask Rill names the copy that has its passage.
        answer <- identical(surface, "story_list") &&
          store_scalar_string(request$document_id)
        if (identical(surface, "newsletter") || citation || answer) {
          selection <- attempt_reader_action(
            \() {
              if (identical(surface, "highlights")) {
                if (!is.null(request$passage_id)) {
                  link <- passage_link_read(store, actor_id, request$passage_id)
                  entry <- store_get_entry(store, actor_id, link$entry_id)
                  current <- if (!is.null(entry)) {
                    reading_document(store, actor_id, entry)
                  }
                  return(list(
                    entry_id = link$entry_id,
                    cited_copy = current,
                    pinned = if (
                      !identical(current$document_id, link$document_id)
                    ) {
                      link$document_id
                    },
                    outside_library = is.null(entry)
                  ))
                }
                return(highlights_session$select(request$highlight_id))
              }
              newsletter_selection(
                store,
                actor_id,
                entry_id,
                request$document_id
              )
            },
            "Rill couldn't open that story. Try again."
          )
          if (is.null(selection)) {
            return()
          }
          entry_id <- selection$entry_id
          pinned_document_id <- selection$pinned
          cited_copy <- selection$cited_copy
          outside_library <- selection$outside_library
        }
        was_unread <- TRUE
        if (!identical(surface, "orientation") && !outside_library) {
          was_unread <- attempt_reader_action(
            function() {
              telemetry_span(
                "store.mark_opened",
                store_mark_opened(store, actor_id, entry_id)
              )
            },
            "Rill couldn't open that story. Try again."
          )
          if (is.null(was_unread)) {
            refuse_selection(request)
            return()
          }
        }
        if (
          !identical(previous_id, entry_id) ||
            !identical(previous_document_id, pinned_document_id)
        ) {
          reading_copy(NULL)
          cached_reading_copy <<- NULL
        }
        # Another tab may have refreshed this story while we were reading it.
        # Replace the cached copy even when the entry and pin are unchanged.
        if (!is.null(cited_copy) && is.null(pinned_document_id)) {
          reading_copy(cited_copy)
        }
        retain_entry(entry_id)
        selected_id(entry_id)
        selected_document_id(pinned_document_id)
        selected_orientation_provenance(provenance)
        selected_page(if (surface %in% c("newsletter", "highlights")) surface)
        older_copy(
          if (!is.null(pinned_document_id)) {
            switch(
              surface,
              newsletter = "newsletter",
              highlights = "highlight",
              story_list = "answer"
            )
          }
        )
        hide_pages(except = surface)
        selected_position(position)
        if (!identical(surface, "orientation") && !outside_library) {
          telemetry_span(
            "store.open_event",
            record_event(
              "entry_opened",
              entry_id = entry_id,
              surface = surface,
              position = selected_position(),
              payload = list()
            )
          )
        }
        session$sendCustomMessage(
          "rill-selection-accepted",
          list(surface = surface, request = request$request)
        )
        bump_entry_refresh(entry_id, counts = was_unread)
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$dismiss_orientation_card,
      {
        request <- input$dismiss_orientation_card
        card_id <- request$card_id %||% request$id %||% NULL
        revision_id <- request$revision_id %||% NULL
        rationale_hash <- request$rationale_hash %||% NULL
        if (
          is.null(card_id) ||
            is.null(revision_id) ||
            is.null(rationale_hash)
        ) {
          return()
        }
        orientation <- store_get_orientation(store, actor_id)
        position <- match(
          card_id,
          vapply(orientation$cards %||% list(), `[[`, character(1), "card_id")
        )
        dismissal <- tryCatch(
          store_dismiss_orientation_card(
            store,
            actor_id,
            card_id,
            revision_id,
            rationale_hash,
            event = list(
              event_id = rill_id(
                "event",
                session_id,
                "orientation_card_dismissed",
                utc_now(),
                stats::runif(1)
              ),
              actor_id = actor_id,
              entry_id = NULL,
              session_id = session_id,
              event_type = "orientation_card_dismissed",
              happened_at = Sys.time(),
              surface = "orientation",
              position = as.integer(position),
              payload = list()
            )
          ),
          error = function(error) {
            shiny::showNotification(
              "That Orientation selection is no longer current.",
              type = "warning"
            )
            session$sendCustomMessage(
              "rill-orientation-action-rejected",
              list(action = "dismiss")
            )
            bump_refresh()
            NULL
          }
        )
        if (is.null(dismissal)) {
          return()
        }
        bump_refresh()
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$restore_orientation_card,
      {
        request <- input$restore_orientation_card
        restored <- tryCatch(
          {
            store_restore_orientation_card(
              store,
              actor_id,
              request$card_id %||% NULL,
              request$revision_id %||% NULL,
              event = list(
                event_id = rill_id(
                  "event",
                  session_id,
                  "orientation_card_restored",
                  utc_now(),
                  stats::runif(1)
                ),
                actor_id = actor_id,
                session_id = session_id,
                event_type = "orientation_card_restored",
                surface = "orientation"
              )
            )
            TRUE
          },
          rill_orientation_invalid = \(error) FALSE
        )
        if (!restored) {
          shiny::showNotification(
            "That Orientation selection is no longer current.",
            type = "warning"
          )
        }
        bump_refresh()
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$show_orientation,
      {
        request <- input$show_orientation
        if (!is.list(request) || !store_scalar_string(request$request_id)) {
          return()
        }
        request_id <- request$request_id
        clear_selection(clear_retained = FALSE)
        hide_pages()
        orientation_requested(TRUE)
        library_state_tick(shiny::isolate(library_state_tick()) + 1L)
        session$onFlushed(
          function() {
            session$sendCustomMessage(
              "rill-reader-destination",
              list(
                destination = "orientation",
                request_id = request_id,
                ok = TRUE
              )
            )
          },
          once = TRUE
        )
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$show_newsletter,
      {
        request <- input$show_newsletter
        if (!is.list(request) || !store_scalar_string(request$request_id)) {
          return()
        }
        request_id <- request$request_id
        clear_selection(clear_retained = FALSE)
        hide_pages(except = "newsletter")
        newsletter_session$show(request$issue_id)
        session$onFlushed(
          function() {
            session$sendCustomMessage(
              "rill-reader-destination",
              list(
                destination = "newsletter",
                request_id = request_id,
                ok = TRUE
              )
            )
          },
          once = TRUE
        )
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$show_highlights,
      {
        request <- input$show_highlights
        if (!is.list(request) || !store_scalar_string(request$request_id)) {
          return()
        }
        request_id <- request$request_id
        clear_selection(clear_retained = FALSE)
        hide_pages(except = "highlights")
        highlights_session$show()
        session$onFlushed(
          function() {
            session$sendCustomMessage(
              "rill-reader-destination",
              list(
                destination = "highlights",
                request_id = request_id,
                ok = TRUE
              )
            )
          },
          once = TRUE
        )
      },
      ignoreInit = TRUE
    )

    output$recent_answer_control <- shiny::renderUI({
      if (is.null(ask_rill_session$last_answer())) {
        return(NULL)
      }
      shiny::tags$button(
        type = "button",
        class = "feed-link recent-answer-control",
        onclick = "rillReopenLastAnswer()",
        bsicons::bs_icon("chat-left-text"),
        "Reopen last answer"
      )
    })

    shiny::observeEvent(
      input$reopen_last_answer,
      {
        request <- input$reopen_last_answer
        if (!is.list(request) || !store_scalar_string(request$request_id)) {
          return()
        }
        request_id <- request$request_id
        saved <- ask_rill_session$last_answer()
        document <- if (!is.null(saved)) {
          store_get_document_by_id(
            store,
            actor_id,
            saved$pinned_inputs$document_id
          )
        }
        if (is.null(document)) {
          if (!is.null(saved)) {
            ask_rill_session$last_answer(NULL)
            shiny::showNotification(
              "That answer's reading copy is no longer available.",
              type = "message",
              duration = 5
            )
          }
          session$sendCustomMessage(
            "rill-reader-destination",
            list(
              destination = "last_answer",
              request_id = request_id,
              ok = FALSE
            )
          )
          return()
        }
        reading_copy(NULL)
        cached_reading_copy <<- NULL
        selected_orientation_provenance(NULL)
        selected_page(NULL)
        older_copy(NULL)
        hide_pages()
        selected_id(document$entry_id)
        selected_document_id(document$document_id)
        selected_position(NA_integer_)
        ask_rill_session$reopen(document, saved)
        session$onFlushed(
          function() {
            session$sendCustomMessage(
              "rill-reader-destination",
              list(
                destination = "last_answer",
                request_id = request_id,
                ok = TRUE
              )
            )
          },
          once = TRUE
        )
      },
      ignoreInit = TRUE
    )

    leave_deleted_story <- function() {
      session$sendCustomMessage("rill-story-deleted", list())
      clear_selection(clear_retained = FALSE)
    }
    capture_deletion_server(
      input,
      store,
      actor_id,
      story = shown_entry,
      attempt = attempt_reader_action,
      on_deleted = function(entry_id) {
        entry <- store_get_entry(store, actor_id, entry_id)
        if (is.null(entry)) {
          leave_deleted_story()
        } else {
          # Rill's words about a pick quote the copy that's gone.
          selected_document_id(NULL)
          selected_orientation_provenance(NULL)
          copy <- reading_document(store, actor_id, entry)
          reading_copy(copy)
          if (!is.null(copy) && !full_reading_document(copy)) {
            article_preparer$request(entry$entry_id)
          }
        }
        bump_refresh(feeds_changed = TRUE)
      }
    )

    # Another tab may have deleted the open page.
    shiny::observe(
      {
        if (!is.null(selected_id()) && is.null(selected_entry())) {
          leave_deleted_story()
          shiny::showNotification(
            "That story is no longer in your Library.",
            type = "message"
          )
        }
      },
      priority = 100
    )

    shiny::observeEvent(
      input$close_reader,
      {
        clear_selection(clear_retained = FALSE)
        bump_refresh()
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$toggle_star,
      {
        entry <- shown_entry()
        shiny::req(isTRUE(entry$library_access))
        value <- !isTRUE(entry$starred)
        changed <- attempt_reader_action(
          \() {
            store_set_entry_flag(
              store,
              actor_id,
              entry$entry_id,
              "starred",
              value
            )
          },
          "Rill couldn't star that story. Try again."
        )
        if (is.null(changed)) {
          return()
        }
        if (changed) {
          record_event(
            "star_changed",
            entry$entry_id,
            payload = list(value = value)
          )
        }
        bump_entry_refresh(entry$entry_id, counts = FALSE)
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$mark_unread,
      {
        entry <- shown_entry()
        shiny::req(isTRUE(entry$library_access))
        changed <- attempt_reader_action(
          \() store_mark_unread(store, actor_id, entry$entry_id),
          "Rill couldn't mark that story unread. Try again."
        )
        if (is.null(changed)) {
          return()
        }
        if (changed) {
          record_event(
            "read_state_changed",
            entry$entry_id,
            payload = list(read = FALSE, reason = "manual_unread")
          )
        }
        status_kind("success")
        status_text("Marked story as unread")
        bump_entry_refresh(entry$entry_id)
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$mark_read,
      {
        entry <- shown_entry()
        shiny::req(isTRUE(entry$library_access))
        marked <- attempt_reader_action(
          \() list(store_queue_mark_read(store, actor_id, entry$entry_id)),
          "Rill couldn't mark that story read. Try again."
        )
        if (is.null(marked)) {
          return()
        }
        if (!is.null(marked[[1L]])) {
          record_event(
            "read_state_changed",
            entry$entry_id,
            payload = list(read = TRUE, reason = "manual_queue")
          )
        }
        status_kind("success")
        status_text("Marked story as read")
        bump_entry_refresh(entry$entry_id)
      },
      ignoreInit = TRUE
    )

    queue_actions <- reader_queue_server(
      store,
      actor_id,
      bump_entry_refresh,
      record_event,
      session,
      telemetry_enabled = config$telemetry_enabled,
      report_save_failure = usage_enabled(config)
    )

    shiny::observeEvent(
      input$toggle_save,
      {
        entry <- shown_entry()
        shiny::req(isTRUE(entry$library_access))
        value <- !isTRUE(entry$saved)
        changed <- attempt_reader_action(
          \() {
            store_set_entry_flag(
              store,
              actor_id,
              entry$entry_id,
              "saved",
              value
            )
          },
          "Rill couldn't save that story. Try again."
        )
        if (is.null(changed)) {
          if (usage_enabled(config)) {
            record_event("save_failed")
          }
          return()
        }
        if (changed) {
          record_event(
            "save_changed",
            entry$entry_id,
            payload = list(value = value)
          )
        }
        bump_entry_refresh(entry$entry_id, counts = FALSE)
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$client_event,
      {
        event <- input$client_event
        allowed <- c(
          "article_impression",
          "scroll_milestone",
          "dwell_heartbeat",
          "page_hidden",
          "open_original"
        )
        if (!event$type %in% allowed) {
          return()
        }

        payload <- list(
          scroll_percent = as.integer(event$scroll_percent %||% NA_integer_),
          dwell_seconds = as.integer(event$dwell_seconds %||% NA_integer_)
        )
        record_event(
          type = event$type,
          entry_id = event$entry_id %||% selected_id(),
          surface = "reader",
          position = selected_position(),
          payload = payload,
          event_id = event$event_id %||% NULL,
          happened_at = event$happened_at %||% NULL
        )
      },
      ignoreInit = TRUE
    )

    register_feed_actions(
      input,
      session,
      config,
      store,
      actor_id,
      selected_feed,
      status_kind,
      status_text,
      record_event,
      bump_refresh,
      feed_management,
      feed_refresh,
      feed_review
    )

    shiny::observeEvent(
      input$preparation_details,
      {
        shiny::req(length(preparation_failures()))
        shiny::showModal(preparation_failures_ui(preparation_failures()))
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$prepare_article,
      {
        shiny::req(!is.null(selected_id()), is.null(selected_document_id()))
        entry <- shown_entry()
        shiny::req(isTRUE(entry$library_access))
        article_preparer$request(entry$entry_id, retry = TRUE)
        preparation_tick(preparation_tick() + 1L)
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$read_current_copy,
      {
        shiny::req(older_copy())
        older_copy(NULL)
        # A pick is read in the copy Rill wrote about.
        selected_document_id(selected_orientation_provenance()$document_id)
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$highlighted_copy,
      {
        shiny::req(selected_id())
        highlight <- attempt_reader_action(
          function() {
            highlight_get(store, actor_id, input$highlighted_copy$highlight_id)
          },
          "Rill couldn't open the copy you highlighted. Try again."
        )
        if (identical(highlight$entry_id, selected_id())) {
          older_copy("highlight")
          selected_document_id(highlight$document_id)
        }
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$use_prepared_article,
      {
        shiny::req(!is.null(selected_id()), is.null(selected_document_id()))
        entry <- shown_entry()
        shiny::req(isTRUE(entry$library_access))
        previous <- selected_document()
        shiny::req(identical(previous$acquisition_method, "feed_fallback"))
        document <- public_reading_document(store, entry$entry_id)
        shiny::req(full_reading_document(document))
        current <- store_get_document(store, actor_id, entry$entry_id)
        if (
          !is.null(current) &&
            !identical(current$document_id, previous$document_id) &&
            !identical(current$document_id, document$document_id)
        ) {
          shiny::showNotification(
            "Your selected reading copy changed. Reopen the story to load it.",
            type = "message"
          )
          return(invisible(NULL))
        }
        store_replace_selected_document(
          store,
          actor_id,
          previous$document_id,
          document$document_id
        )
        current <- store_get_document(store, actor_id, entry$entry_id)
        shiny::req(
          !is.null(current),
          identical(current$document_id, document$document_id)
        )
        reading_copy(document)
        bump_refresh()
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$prepare_today,
      {
        shiny::req(identical(input$view, "today"))
        entries <- tryCatch(
          store_list_entries(
            store,
            actor_id,
            view = "today",
            limit = 500L,
            now = calendar_window()$now,
            timezone = calendar_window()$timezone
          ),
          error = function(error) error
        )
        if (inherits(entries, "error")) {
          failure <- preparation_failure(entries, "library", config)
          preparation_failures(list(failure))
          status_kind("error")
          status_text("Rill couldn't start preparing today's full articles.")
          return(invisible(NULL))
        }
        preparation_failures(list())
        today_preparation_pending(TRUE)
        article_preparer$request(entries$entry_id, retry = TRUE)
        preparation_tick(preparation_tick() + 1L)
        status_kind("info")
        status_text(
          "Preparing today's articles in the background. Keep reading."
        )
        record_event(
          "today_preparation_requested",
          surface = "reading_queue",
          payload = list(total = nrow(entries))
        )
      },
      ignoreInit = TRUE
    )

    mark_scope_read <- function(before = NULL, reason) {
      marked_at <- queue_read_timestamp()
      marked <- attempt_reader_action(
        \() {
          store_mark_entries_read(
            store,
            actor_id,
            feed_id = selected_feed(),
            folder = selected_folder(),
            group_ids = selected_group_ids(),
            group_match = selected_group_match(),
            ungrouped = selected_ungrouped(),
            before = before,
            reason = reason,
            as_of = queue_as_of,
            marked_at = marked_at
          )
        },
        "Rill couldn't mark those stories as read. Try again."
      )
      if (is.null(marked)) {
        return(invisible(NULL))
      }
      count <- length(marked)
      if (count) {
        retained_ids(setdiff(retained_ids(), marked))
        if (!is.null(selected_id()) && selected_id() %in% marked) {
          clear_selection(clear_retained = FALSE)
        }
        payload <- list(
          count = count,
          feed_id = selected_feed(),
          folder = selected_folder(),
          group_ids = selected_group_ids(),
          group_match = selected_group_match(),
          ungrouped = selected_ungrouped(),
          reason = reason
        )
        if (!is.null(before)) {
          payload$before <- format(before, tz = "UTC", usetz = TRUE)
        }
        record_event(
          "read_state_bulk_changed",
          surface = "reading_queue",
          payload = payload
        )
      }

      older <- if (identical(reason, "bulk_older_than_day")) {
        " older than a day"
      }
      status <- if (count) {
        paste0("Marked ", count_stories(count), older, " as read")
      } else {
        paste0("No unread stories", older)
      }
      status_kind("success")
      status_text(status)
      queue_actions$announce(
        status,
        undo = if (count) \() undo_bulk_read(marked, marked_at)
      )
      bump_refresh()
      invisible(marked)
    }

    # Only the stories that change covered, and not the ones read since.
    undo_bulk_read <- function(entry_ids, marked_at) {
      restored <- length(store_restore_unread(
        store,
        actor_id,
        entry_ids,
        marked_at
      ))
      if (restored) {
        record_event(
          "read_state_bulk_changed",
          surface = "reading_queue",
          payload = list(count = restored, reason = "undo_bulk")
        )
      }
      bump_refresh()
      message <- if (restored) {
        paste("Marked", count_stories(restored), "as unread")
      } else {
        "These stories changed since then. Their current state was kept."
      }
      status_kind("success")
      status_text(message)
      list(ok = restored > 0L, message = message)
    }

    shiny::observeEvent(
      input$mark_all_read,
      {
        mark_scope_read(reason = "bulk_all")
      },
      ignoreInit = TRUE
    )

    shiny::observeEvent(
      input$mark_older_read,
      {
        mark_scope_read(
          before = counted_before %||% a_day_ago(),
          reason = "bulk_older_than_day"
        )
      },
      ignoreInit = TRUE
    )

    session$onSessionEnded(function() {
      opening_telemetry$finish("disconnected")
      queue_telemetry$finish("disconnected")
      article_preparer$close()
      orientation_session$close()
      newsletter_session$close()
      link_preview_session$close()
    })

    if (isTRUE(config$refresh_on_start)) {
      session$onFlushed(function() feed_refresh$start(), once = TRUE)
    }
  }
}
