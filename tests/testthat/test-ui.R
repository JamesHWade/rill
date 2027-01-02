testthat::test_that("Orientation is one step away at every width", {
  library <- htmltools::renderTags(
    navigation_sidebar_ui(list(app_name = "Rill", demo_mode = FALSE))
  )$html
  tabs <- htmltools::renderTags(compact_navigation_ui())$html
  for (html in c(library, tabs)) {
    testthat::expect_match(
      html,
      'onclick="rillShowOrientation()"',
      fixed = TRUE
    )
    testthat::expect_match(html, "<span>Orientation</span>", fixed = TRUE)
  }
})

testthat::test_that("preparation details escape titles and expose safe recovery", {
  html <- htmltools::renderTags(preparation_failures_ui(list(list(
    title = "<script>private title</script>",
    message = "The reading copy couldn't be saved.",
    stage = "storage",
    reference = "reference-123",
    errors = "private-token"
  ))))$html

  testthat::expect_match(
    html,
    "&lt;script&gt;private title&lt;/script&gt;",
    fixed = TRUE
  )
  testthat::expect_match(html, "Choose Prepare to try again", fixed = TRUE)
  testthat::expect_match(html, "reference-123", fixed = TRUE)
  testthat::expect_match(html, "storage", fixed = TRUE)
  testthat::expect_match(
    html,
    'aria-labelledby="preparation-details-title"',
    fixed = TRUE
  )
  testthat::expect_no_match(html, "<script>private title|private-token")
})

testthat::test_that("selected story cards expose their current state", {
  entry <- as.list(sample_rill_data()$entries[1, , drop = FALSE])
  entry$feed_title <- "The R Blog"
  entry$read_at <- NA_character_
  entry$starred <- FALSE

  card <- story_card(entry, index = 1L, selected = TRUE)
  html <- htmltools::renderTags(card)$html

  testthat::expect_match(html, 'aria-current="true"', fixed = TRUE)
  testthat::expect_match(
    html,
    paste0('data-entry-id="', entry$entry_id, '"'),
    fixed = TRUE
  )
  testthat::expect_match(html, "Welcome to Rill", fixed = TRUE)
})

testthat::test_that("story cards say whether a story is read", {
  entry <- as.list(sample_rill_data()$entries[1, , drop = FALSE])
  entry$feed_title <- "The R Blog"
  entry$read_at <- NA_character_
  unread <- htmltools::renderTags(story_card(entry, index = 1L))$html
  entry$read_at <- "2026-08-30 12:00:00 UTC"
  read <- htmltools::renderTags(story_card(entry, index = 1L))$html

  testthat::expect_match(unread, 'aria-label="Unread"', fixed = TRUE)
  testthat::expect_match(read, ">Read<", fixed = TRUE)
  testthat::expect_no_match(read, 'aria-label="Unread"', fixed = TRUE)
})

testthat::test_that("source marks keep their color and tolerate odd names", {
  hue <- function(source) {
    source_mark_ui(source)$attribs$style
  }
  testthat::expect_identical(hue("The R Blog"), hue("The R Blog"))
  testthat::expect_false(identical(hue("The R Blog"), hue("Posit")))
  testthat::expect_identical(source_initials("\u2026"), "\u2026")
})

testthat::test_that("day headings name each run of days once", {
  now <- as.POSIXct("2026-12-21 15:00:00", tz = "UTC")
  rows <- data.frame(
    published_at = c(
      "2026-12-21 09:00:00",
      "2026-12-21 01:00:00",
      "2026-12-20 09:00:00",
      "2026-12-17 09:00:00",
      "2026-12-04 09:00:00",
      "2025-12-31 09:00:00",
      NA
    ),
    inserted_at = "2025-12-30 09:00:00"
  )

  testthat::expect_identical(
    queue_day_headings(rows, "UTC", now),
    c(
      "Today",
      NA,
      "Yesterday",
      "Thursday",
      "Friday, December 4",
      "December 31, 2025",
      "December 30, 2025"
    )
  )
  testthat::expect_identical(
    queue_day_headings(rows, "America/Los_Angeles", now)[2:3],
    c("Yesterday", NA)
  )
  testthat::expect_length(queue_day_headings(rows[0L, ], "UTC", now), 0L)
})

testthat::test_that("empty queues suggest the relevant next action", {
  starred <- htmltools::renderTags(empty_story_list("starred"))$html
  scoped <- htmltools::renderTags(
    empty_story_list("unread", "The R Blog")
  )$html
  today <- htmltools::renderTags(empty_story_list("today"))$html
  week <- htmltools::renderTags(empty_story_list("week"))$html
  month <- htmltools::renderTags(empty_story_list("month"))$html

  testthat::expect_match(starred, "No starred stories yet", fixed = TRUE)
  testthat::expect_match(starred, "Star a story", fixed = TRUE)
  testthat::expect_match(
    scoped,
    "Nothing unread from The R Blog in the last 30 days",
    fixed = TRUE
  )
  testthat::expect_match(today, "Nothing published today", fixed = TRUE)
  testthat::expect_match(week, "Nothing published this week", fixed = TRUE)
  testthat::expect_match(month, "Nothing published this month", fixed = TRUE)
})

testthat::test_that("invalid story times render without a label", {
  testthat::expect_identical(format_story_time(NA_character_), "")
  testthat::expect_identical(format_story_time("not-a-time"), "")
})

testthat::test_that("feed check times read as elapsed time", {
  now <- as.POSIXct("2026-09-26 12:00:00", tz = "UTC")
  checked <- \(value) format_checked_time(value, now = now)

  testthat::expect_identical(checked("2026-09-26 11:59:40"), "just now")
  testthat::expect_identical(checked("2026-09-26 11:59:00"), "1 minute ago")
  testthat::expect_identical(checked("2026-09-26 09:30:00"), "2 hours ago")
  testthat::expect_identical(checked("2026-09-23 12:00:00"), "3 days ago")
  testthat::expect_identical(checked("2026-08-02 12:00:00"), "on Aug 2, 2026")
  testthat::expect_null(checked(NA_character_))
})

testthat::test_that("source initials skip articles and use two words", {
  testthat::expect_identical(source_initials("The R Blog"), "RB")
  testthat::expect_identical(source_initials("Posit Blog"), "PB")
  testthat::expect_identical(source_initials("R-bloggers"), "RB")
  testthat::expect_identical(source_initials("The Verge"), "VE")
  testthat::expect_identical(source_initials("xkcd"), "XK")
  testthat::expect_identical(source_initials("\u00c9lan Vital"), "\u00c9V")
})

testthat::test_that("Manage feeds scrolls inside a closable dialog", {
  dialog <- feed_manager_ui(NULL)
  html <- htmltools::renderTags(dialog)$html

  testthat::expect_match(html, "modal-dialog-scrollable", fixed = TRUE)
  testthat::expect_match(html, 'class="btn-close"', fixed = TRUE)
  testthat::expect_identical(
    dialog$attribs$`aria-labelledby`,
    "feed-manager-title"
  )
  testthat::expect_match(html, 'id="feed-manager-title"', fixed = TRUE)
  headings <- xml2::xml_text(xml2::xml_find_all(
    xml2::read_html(html),
    "//h3"
  ))
  testthat::expect_identical(
    headings,
    c(
      "Add a feed",
      "Save a link",
      "Check for new stories",
      "Import and export",
      "Edit a feed"
    )
  )
})

testthat::test_that("deleting a Group is a separate, confirmed step", {
  groups <- data.frame(group_id = "group-1", name = "Research")
  feeds <- data.frame(
    feed_id = "feed",
    title = "R Weekly",
    folder = "Unsorted",
    source_kind = "subscription",
    status = "active",
    poll_status = "new"
  )
  feeds$groups <- list("Research")
  html <- htmltools::renderTags(group_management_ui(feeds, groups))$html
  button <- xml2::xml_find_first(
    xml2::read_html(html),
    "//button[@id='delete_group']"
  )
  testthat::expect_match(
    xml2::xml_attr(button, "class"),
    "btn-delete-group",
    fixed = TRUE
  )
  testthat::expect_match(html, 'id="group_delete_confirmation"', fixed = TRUE)

  confirmation <- htmltools::renderTags(
    group_delete_confirmation_ui("Research")
  )$html
  testthat::expect_match(confirmation, "Delete Research?", fixed = TRUE)
  testthat::expect_match(
    confirmation,
    'id="confirm_delete_group"',
    fixed = TRUE
  )
  testthat::expect_match(confirmation, 'id="cancel_delete_group"', fixed = TRUE)
})

testthat::test_that("feed management exposes OPML import and export", {
  html <- htmltools::renderTags(feed_tools_ui())$html

  testthat::expect_match(html, 'id="managed_feed"', fixed = TRUE)
  testthat::expect_match(
    html,
    'id="feed_organization_control"',
    fixed = TRUE
  )
  testthat::expect_match(html, 'id="import_opml"', fixed = TRUE)
  testthat::expect_match(html, "Import OPML", fixed = TRUE)
  testthat::expect_match(html, 'id="export_opml"', fixed = TRUE)
  testthat::expect_match(html, "Export OPML", fixed = TRUE)

  selected <- htmltools::renderTags(feed_organization_control_ui(list(
    title = "R Weekly",
    folder = "Research",
    source_kind = "subscription"
  )))$html
  testthat::expect_match(selected, 'id="feed_groups"', fixed = TRUE)
  testthat::expect_match(selected, 'id="save_feed_groups"', fixed = TRUE)
  testthat::expect_match(selected, 'id="archive_feed"', fixed = TRUE)

  capture <- htmltools::renderTags(feed_organization_control_ui(list(
    title = "Local captures",
    folder = "Captured",
    source_kind = "capture"
  )))$html
  testthat::expect_no_match(capture, 'id="archive_feed"', fixed = TRUE)

  inactive <- htmltools::renderTags(feed_organization_control_ui(list(
    status = "inactive"
  )))$html
  testthat::expect_match(inactive, 'id="restore_feed"', fixed = TRUE)
  testthat::expect_no_match(inactive, 'id="archive_feed"', fixed = TRUE)
})

testthat::test_that("the Reader sees where Rill is looking for a Feed", {
  testthat::expect_null(feed_search_ui(list(status = "idle")))
  html <- as.character(feed_search_ui(list(
    status = "looking",
    address = "<b>example.com"
  )))
  testthat::expect_match(html, "Looking for a feed at", fixed = TRUE)
  testthat::expect_match(html, "&lt;b&gt;example.com", fixed = TRUE)
  testthat::expect_match(html, "Stop looking", fixed = TRUE)
  testthat::expect_match(
    as.character(feed_manager_ui(NULL, address = "example.com")),
    'value="example.com"',
    fixed = TRUE
  )
})

testthat::test_that("populated story output remains a scroll container", {
  styles <- paste(
    readLines(rill_package_file("app", "www", "styles.css"), warn = FALSE),
    collapse = "\n"
  )

  testthat::expect_match(
    styles,
    "div.story-list.shiny-html-output",
    fixed = TRUE
  )
  testthat::expect_match(styles, "display: block !important", fixed = TRUE)
})

testthat::test_that("scrollbars are slim and take each theme's colors", {
  styles <- readLines(rill_package_file("app", "www", "styles.css"))

  testthat::expect_in("  scrollbar-width: thin;", styles)
  testthat::expect_in(
    "  scrollbar-color: var(--scrollbar) transparent;",
    styles
  )
  testthat::expect_length(grep("^  --scrollbar: ", styles), 2L)
  testthat::expect_length(grep("^  --scrollbar-active: ", styles), 2L)
})

testthat::test_that("the reading queue offers story sort dimensions", {
  html <- htmltools::renderTags(story_sidebar_ui())$html

  testthat::expect_match(html, 'id="story_sort"', fixed = TRUE)
  testthat::expect_match(
    html,
    'aria-label="Sort stories"',
    fixed = TRUE
  )
  testthat::expect_match(html, 'value="newest" selected', fixed = TRUE)
  testthat::expect_match(html, 'value="oldest"', fixed = TRUE)
  testthat::expect_match(html, 'value="recently_added"', fixed = TRUE)
  testthat::expect_match(html, 'value="feed"', fixed = TRUE)
  testthat::expect_match(html, 'value="title"', fixed = TRUE)
})

testthat::test_that("navigation offers local calendar views", {
  html <- htmltools::renderTags(
    navigation_sidebar_ui(list(app_name = "Rill", demo_mode = FALSE))
  )$html

  testthat::expect_match(html, 'value="today"', fixed = TRUE)
  testthat::expect_match(html, "Today", fixed = TRUE)
  testthat::expect_match(html, 'value="week"', fixed = TRUE)
  testthat::expect_match(html, "This week", fixed = TRUE)
  testthat::expect_match(html, 'value="month"', fixed = TRUE)
  testthat::expect_match(html, "This month", fixed = TRUE)
  testthat::expect_match(html, "feed-list", fixed = TRUE)
  testthat::expect_match(html, 'aria-label="Feeds"', fixed = TRUE)
})

testthat::test_that("a phone reaches every place from one tab bar", {
  html <- htmltools::renderTags(compact_navigation_ui())$html
  queue <- htmltools::renderTags(story_sidebar_ui())$html

  for (action in c(
    "rillShowOrientation()",
    "rillQueueView(&#39;unread&#39;)",
    "rillQueueView(&#39;saved&#39;)",
    "rillOpenLibrary()"
  )) {
    testthat::expect_match(html, action, fixed = TRUE)
  }
  testthat::expect_match(queue, "rillReturnToReading()", fixed = TRUE)
})

testthat::test_that("the private gate offers a complete sign-out path", {
  html <- htmltools::renderTags(navigation_sidebar_ui(list(
    app_name = "Rill",
    demo_mode = FALSE,
    identity_mode = "oidc_proxy",
    oidc_client_id = "test-client",
    oidc_issuer = "https://reader.us.auth0.com/",
    oidc_logout_redirect_url = "https://reader.example/"
  )))$html

  testthat::expect_match(
    html,
    paste0(
      'href="/oauth2/sign_out?rd=https%3A%2F%2Freader.us.auth0.com',
      "%2Fv2%2Flogout%3Fclient_id%3Dtest-client%26returnTo%3D",
      'https%253A%252F%252Freader.example%252F"'
    ),
    fixed = TRUE
  )
})

testthat::test_that("the in-app Auth0 gate loads OAuth and signs out completely", {
  local_auth0_identity()
  withr::local_envvar(
    AUTH0_REDIRECT_URI = "https://rill.share.connect.posit.cloud/"
  )
  config <- rill_config()
  dependencies <- htmltools::findDependencies(rill_ui(config))
  html <- htmltools::renderTags(navigation_sidebar_ui(config))$html

  testthat::expect_contains(
    vapply(dependencies, `[[`, character(1), "name"),
    "shinyOAuth"
  )
  testthat::expect_match(
    html,
    paste0(
      'href="https://reader.us.auth0.com/v2/logout?client_id=test-client',
      '&amp;returnTo=https%3A%2F%2Frill.share.connect.posit.cloud%2F"'
    ),
    fixed = TRUE
  )
})

testthat::test_that("Orientation settings disclose their Data Destination", {
  store <- local_orientation_backend_store("memory", "reader-1")
  config <- orientation_destination_test_config()
  needs_confirmation <- orientation_destination_state(
    store,
    "reader-1",
    config
  )
  confirmation <- orientation_destination_confirmation_ui(needs_confirmation)
  confirmation_html <- htmltools::renderTags(confirmation)$html
  settings_html <- htmltools::renderTags(
    orientation_destination_settings_ui(needs_confirmation)
  )$html

  testthat::expect_match(settings_html, "OpenAI", fixed = TRUE)
  testthat::expect_match(
    settings_html,
    "https://api.openai.com/v1",
    fixed = TRUE
  )
  testthat::expect_match(settings_html, "Confirmation needed", fixed = TRUE)
  testthat::expect_match(settings_html, 'id="orientation_enable"', fixed = TRUE)
  testthat::expect_match(
    confirmation_html,
    "the titles of your unread stories, up to 150, and the text of the newest 36",
    fixed = TRUE
  )
  testthat::expect_match(
    confirmation_html,
    "which of those stories you haven't read",
    fixed = TRUE
  )
  testthat::expect_match(
    confirmation_html,
    paste(
      "the rest of your Library, your reading history, your highlights and",
      "notes, Reader Memory, or any credentials"
    ),
    fixed = TRUE
  )
  testthat::expect_match(
    confirmation_html,
    "can't control whether it keeps or trains on this text",
    fixed = TRUE
  )
  testthat::expect_match(
    confirmation_html,
    'id="orientation_confirm"',
    fixed = TRUE
  )
  testthat::expect_identical(
    confirmation$attribs$`aria-labelledby`,
    "orientation-confirmation-title"
  )
  testthat::expect_identical(
    confirmation$attribs$`data-rill-destination-confirmation`,
    "orientation"
  )
  testthat::expect_identical(confirmation$attribs$role, "dialog")
  dialog_roles <- gregexpr('role="dialog"', confirmation_html, fixed = TRUE)
  testthat::expect_identical(sum(dialog_roles[[1L]] > 0L), 1L)
  testthat::expect_match(
    confirmation_html,
    "https://provider.example/privacy",
    fixed = TRUE
  )
  testthat::expect_match(
    confirmation_html,
    "opens in a new tab",
    fixed = TRUE
  )

  confirmed <- confirm_orientation_destination(store, "reader-1", config)
  confirmed_html <- htmltools::renderTags(
    orientation_destination_settings_ui(confirmed)
  )$html
  testthat::expect_match(confirmed_html, "Orientation on", fixed = TRUE)
  testthat::expect_match(
    confirmed_html,
    'id="orientation_disable"',
    fixed = TRUE
  )

  missing_policy <- orientation_destination_state(
    store,
    "reader-2",
    orientation_destination_test_config(policy_url = "")
  )
  missing_policy_html <- htmltools::renderTags(
    orientation_destination_settings_ui(missing_policy)
  )$html
  testthat::expect_match(
    missing_policy_html,
    "Policy link needed",
    fixed = TRUE
  )
  testthat::expect_no_match(
    missing_policy_html,
    'id="orientation_enable"',
    fixed = TRUE
  )

  missing_endpoint <- orientation_destination_state(
    store,
    "reader-3",
    orientation_destination_test_config(
      model = "aws_bedrock/anthropic.claude",
      base_url = ""
    )
  )
  missing_endpoint_html <- htmltools::renderTags(
    orientation_destination_settings_ui(missing_endpoint)
  )$html
  testthat::expect_match(
    missing_endpoint_html,
    "Endpoint needed",
    fixed = TRUE
  )
  testthat::expect_match(
    missing_endpoint_html,
    "RILL_AGENT_BASE_URL",
    fixed = TRUE
  )
  testthat::expect_no_match(
    missing_endpoint_html,
    'id="orientation_enable"',
    fixed = TRUE
  )
})

testthat::test_that("today offers a reading-copy preparation action", {
  html <- htmltools::renderTags(prepare_today_button())$html

  testthat::expect_match(html, 'id="prepare_today"', fixed = TRUE)
  testthat::expect_match(html, "Prepare", fixed = TRUE)
  testthat::expect_match(
    html,
    'aria-label="Prepare today’s reading copies"',
    fixed = TRUE
  )
})

testthat::test_that("bulk actions say how many stories they change", {
  choices <- function(...) {
    ui <- xml2::read_html(as.character(shiny::div(read_action_choices_ui(...))))
    xml2::xml_text(xml2::xml_find_all(ui, ".//p | .//button"), trim = TRUE)
  }
  testthat::expect_identical(
    choices(1234L, 1L),
    c(
      "Applies to all feeds in every view.",
      "Mark 1,234 stories as read",
      "Mark 1 story older than a day as read"
    )
  )
  testthat::expect_identical(
    choices(2L, 0L, "The R Blog"),
    c("Applies to The R Blog in every view.", "Mark 2 stories as read")
  )
  testthat::expect_identical(
    choices(0L, 0L, "The R Blog"),
    "Nothing is unread in The R Blog."
  )
})

testthat::test_that("the toolbar shows each story state and its shortcut", {
  data <- sample_rill_data()
  entry <- as.list(data$entries[1, , drop = FALSE])
  document <- data$documents[[1L]]
  entry$library_access <- TRUE
  entry$saved <- TRUE
  toolbar <- function() {
    htmltools::renderTags(reader_toolbar_ui(entry, document))$html
  }

  html <- toolbar()
  testthat::expect_no_match(html, 'id="mark_unread"', fixed = TRUE)
  testthat::expect_match(html, 'title="Mark read (m)"', fixed = TRUE)
  testthat::expect_match(html, 'title="Star (f)"', fixed = TRUE)
  testthat::expect_match(html, 'title="Saved (s)"', fixed = TRUE)
  buttons <- xml2::xml_find_all(
    xml2::read_html(html),
    "//button[@aria-pressed]"
  )
  testthat::expect_identical(
    stats::setNames(
      xml2::xml_attr(buttons, "aria-pressed"),
      xml2::xml_attr(buttons, "id")
    )[c("toggle_star", "toggle_save")],
    c(toggle_star = "false", toggle_save = "true")
  )

  entry$read_at <- "2026-08-30 12:00:00 UTC"
  testthat::expect_match(toolbar(), 'title="Mark unread (m)"', fixed = TRUE)

  entry$library_access <- FALSE
  html <- toolbar()
  testthat::expect_no_match(html, "mark_(un)?read|toggle_star|toggle_save")
  testthat::expect_match(html, "Original", fixed = TRUE)
})

testthat::test_that("the reader includes source-bounded Ask Rill chat", {
  html <- htmltools::renderTags(reader_pane_ui(list(
    agent_model = "openai"
  )))$html

  testthat::expect_match(html, 'id="reader_chat"', fixed = TRUE)
  testthat::expect_match(html, "enable-cancel", fixed = TRUE)
  # shinychat 0.6 would wait for its own history before it sends a question.
  testthat::expect_no_match(html, "data-shinychat-history", fixed = TRUE)
  testthat::expect_match(html, 'id="conversations"', fixed = TRUE)
  testthat::expect_match(html, 'id="reader_agent_status"', fixed = TRUE)
  testthat::expect_match(html, 'data-open-mobile="closed"', fixed = TRUE)
  testthat::expect_match(html, "Ask about this story", fixed = TRUE)
  testthat::expect_match(html, 'id="reader_agent_context"', fixed = TRUE)
  testthat::expect_match(
    html,
    "<summary>Goes to OpenAI",
    fixed = TRUE
  )
})

testthat::test_that("feed copies offer an explicit full-article retry except when pinned", {
  entry <- as.list(sample_rill_data()$entries[1, , drop = FALSE])
  entry$library_access <- TRUE
  document <- document_fallback(entry, reason = "feed-fallback")

  html <- htmltools::renderTags(reader_article_header_ui(entry, document))$html
  testthat::expect_match(html, "Feed copy", fixed = TRUE)
  testthat::expect_match(html, "May be an excerpt", fixed = TRUE)
  testthat::expect_match(html, 'id="prepare_article"', fixed = TRUE)

  pinned <- htmltools::renderTags(reader_article_header_ui(
    entry,
    document,
    can_prepare = FALSE
  ))$html
  testthat::expect_no_match(pinned, 'id="prepare_article"', fixed = TRUE)
})

testthat::test_that("preparation states make an explicit copy switch available", {
  store <- preparation_test_store()
  entry <- as.list(store$memory$entries[1, , drop = FALSE])
  entry$library_access <- TRUE
  document <- document_fallback(entry)
  for (state in c("running", "waiting", "ready")) {
    html <- htmltools::renderTags(reader_article_header_ui(
      entry,
      document,
      preparation = state
    ))$html
    if (identical(state, "ready")) {
      testthat::expect_match(html, 'id="use_prepared_article"', fixed = TRUE)
      testthat::expect_match(html, "Load full article", fixed = TRUE)
      testthat::expect_length(
        xml2::xml_find_all(xml2::read_html(html), "//button[@disabled]"),
        0L
      )
    } else {
      testthat::expect_length(
        xml2::xml_find_all(xml2::read_html(html), "//button[@disabled]"),
        1L
      )
      testthat::expect_no_match(html, 'id="use_prepared_article"', fixed = TRUE)
    }
  }
})

testthat::test_that("Reading keeps source actions and provenance explicit", {
  data <- sample_rill_data()
  entry <- as.list(data$entries[1, , drop = FALSE])
  entry$feed_title <- "The R Blog"
  entry$library_access <- TRUE
  entry$read_at <- NA_character_
  entry$starred <- FALSE
  entry$saved <- FALSE
  document <- data$documents[[1L]]

  header_html <- htmltools::renderTags(
    reader_article_header_ui(entry, document)
  )$html
  toolbar_html <- htmltools::renderTags(
    reader_toolbar_ui(entry, document)
  )$html
  document_html <- htmltools::renderTags(
    reader_document_ui(document, entry$entry_id, "story_list")
  )$html
  context_html <- htmltools::renderTags(
    reader_agent_context_ui(entry, document)
  )$html

  testthat::expect_match(header_html, "Demo copy", fixed = TRUE)
  testthat::expect_match(header_html, "Bundled with Rill", fixed = TRUE)
  testthat::expect_no_match(
    header_html,
    "provenance and limitations below",
    fixed = TRUE
  )
  testthat::expect_match(toolbar_html, "Ask Rill", fixed = TRUE)
  testthat::expect_match(
    toolbar_html,
    'aria-controls="reader_agent_sidebar"',
    fixed = TRUE
  )
  testthat::expect_match(
    toolbar_html,
    paste0('href="', htmltools::htmlEscape(document$source_url, TRUE), '"'),
    fixed = TRUE
  )
  testthat::expect_match(
    document_html,
    "About this copy",
    fixed = TRUE
  )
  testthat::expect_match(document_html, "reading-provenance", fixed = TRUE)
  testthat::expect_match(
    document_html,
    rill_document_limitations(document),
    fixed = TRUE
  )
  testthat::expect_match(document_html, document$document_id, fixed = TRUE)
  testthat::expect_match(
    context_html,
    "Answers start from",
    fixed = TRUE
  )
  testthat::expect_match(context_html, document$title, fixed = TRUE)
})

testthat::test_that("Orientation presents a source-grounded reading path", {
  store <- local_orientation_backend_store("memory", "reader-1")
  candidates <- orientation_candidates(store, "reader-1", limit = 3L)
  boundary <- orientation_boundary(candidates)
  cards <- lapply(seq_len(2L), function(index) {
    candidate <- candidates[[index]]
    list(
      role = c("anchor", "contrast")[[index]],
      frame = c("unresolved_question", "counterpoint")[[index]],
      document_id = candidate$document$document_id,
      entry_id = candidate$entry$entry_id,
      interpretation = paste("Interpretation", index),
      why_now = paste("Why now", index),
      evidence = "This story comes with Rill's demo"
    )
  })
  orientation <- new_rill_orientation(
    reader_id = "reader-1",
    boundary = boundary,
    question = "What must stay separate?",
    cards = cards,
    agent_run_id = "run-1",
    evaluated_at = as.POSIXct("2026-09-02 16:00:00", tz = "UTC")
  )

  rendered <- orientation_ui(
    with_test_picks(orientation, candidates),
    candidates,
    processing_note = paste(
      "Produced from bounded reading copies sent to OpenAI."
    )
  )
  html <- htmltools::renderTags(rendered)$html
  query <- htmltools::tagQuery(rendered)

  testthat::expect_match(html, 'id="rill-orientation"', fixed = TRUE)
  testthat::expect_match(html, "What must stay separate?", fixed = TRUE)
  testthat::expect_match(html, "Interpretation 1", fixed = TRUE)
  testthat::expect_match(html, "Why now 1", fixed = TRUE)
  testthat::expect_match(html, "About this copy", fixed = TRUE)
  testthat::expect_match(html, "Rill's note", fixed = TRUE)
  testthat::expect_match(html, rill_asset("icon-192.png"), fixed = TRUE)
  testthat::expect_match(
    html,
    "The notes and topics are Rill's interpretation.",
    fixed = TRUE
  )
  testthat::expect_match(
    html,
    "This story comes with Rill's demo",
    fixed = TRUE
  )
  testthat::expect_match(
    html,
    orientation$cards[[1L]]$document_id,
    fixed = TRUE
  )
  document_codes <- query$find(
    ".orientation-evidence-metadata dd code"
  )$selectedTags()
  source_links <- query$find(
    ".orientation-evidence-metadata dd a"
  )$selectedTags()
  testthat::expect_length(document_codes, 2L)
  testthat::expect_identical(
    document_codes[[1L]]$children[[1L]],
    orientation$cards[[1L]]$document_id
  )
  testthat::expect_length(source_links, 2L)
  testthat::expect_identical(
    source_links[[1L]]$attribs$href,
    candidates[[1L]]$document$source_url
  )
  testthat::expect_identical(source_links[[1L]]$attribs$target, "_blank")
  testthat::expect_identical(
    source_links[[1L]]$attribs$rel,
    "noopener noreferrer"
  )
  testthat::expect_match(html, "Original", fixed = TRUE)
  testthat::expect_match(html, "Demo copy", fixed = TRUE)
  testthat::expect_match(html, "Limitations", fixed = TRUE)
  testthat::expect_match(
    html,
    "This demo story ships with Rill",
    fixed = TRUE
  )
  testthat::expect_match(html, "Browse all 6 unread", fixed = TRUE)
  testthat::expect_match(html, "rillSelectEntry", fixed = TRUE)
  testthat::expect_match(html, "orientation", fixed = TRUE)
  testthat::expect_match(html, "rillDismissOrientation", fixed = TRUE)
  testthat::expect_match(html, orientation$revision_id, fixed = TRUE)
  testthat::expect_match(
    html,
    orientation$cards[[1L]]$rationale_hash,
    fixed = TRUE
  )
  testthat::expect_match(html, "Not for me", fixed = TRUE)
  testthat::expect_match(html, 'aria-live="polite"', fixed = TRUE)
  testthat::expect_match(
    html,
    "Produced from bounded reading copies sent to OpenAI",
    fixed = TRUE
  )
  testthat::expect_match(html, "Nothing has changed since then.", fixed = TRUE)
  page <- xml2::read_html(html)
  testthat::expect_match(
    xml2::xml_text(
      xml2::xml_find_all(page, "//details/summary[time]"),
      trim = TRUE
    ),
    "(?s)^Checked .+ 3 unread stories$",
    perl = TRUE
  )
  # The otter waits at the first open pick, whose button is the main one.
  steps <- xml2::xml_find_all(page, "//article[@data-card-id]")
  testthat::expect_identical(
    xml2::xml_attr(steps, "class"),
    c("orientation-step is-next", "orientation-step")
  )
  testthat::expect_length(
    xml2::xml_find_all(steps, ".//button[contains(@class, 'btn-primary')]"),
    1L
  )
  testthat::expect_identical(
    xml2::xml_text(xml2::xml_find_all(
      steps[[1L]],
      ".//*[@class='orientation-actions']/button"
    )),
    c("Read", "From the passage", "Not for me")
  )
  testthat::expect_match(
    xml2::xml_text(xml2::xml_find_first(
      steps[[1L]],
      ".//*[@class='orientation-source']"
    )),
    reading_time(candidates[[1L]]$document),
    fixed = TRUE
  )
})

testthat::test_that("finished picks fold in place and offer another look", {
  store <- local_orientation_backend_store("memory", "reader-1")
  orientation <- seed_orientation_backend(store, "reader-1")
  render <- function(...) {
    state <- orientation_status(store, "reader-1")
    xml2::read_html(as.character(orientation_ui(
      state$orientation,
      state$candidates,
      ...
    )))
  }
  texts <- function(page, class) {
    path <- sprintf(
      "//*[contains(concat(' ', normalize-space(@class), ' '), ' %s ')]",
      class
    )
    trimws(xml2::xml_text(xml2::xml_find_all(page, path)))
  }
  store_mark_opened(store, "reader-1", orientation$cards[[1L]]$entry_id)

  page <- render(can_look_again = TRUE)
  testthat::expect_identical(texts(page, "orientation-step-state"), "Read")
  testthat::expect_length(texts(page, "orientation-read"), 2L)
  testthat::expect_length(texts(page, "orientation-dismiss"), 1L)
  testthat::expect_length(texts(page, "orientation-rest"), 0L)

  second <- orientation$cards[[2L]]
  store_dismiss_orientation_card(
    store,
    "reader-1",
    second$card_id,
    orientation$revision_id,
    second$rationale_hash
  )
  page <- render(can_look_again = TRUE)
  testthat::expect_identical(
    texts(page, "orientation-step-state"),
    c("Read", "Not for me")
  )
  testthat::expect_identical(texts(page, "orientation-restore"), "Undo")
  testthat::expect_match(
    texts(page, "orientation-rest"),
    "You read one and passed on one.",
    fixed = TRUE
  )
  testthat::expect_length(texts(page, "stream"), 0L)
  testthat::expect_length(
    xml2::xml_find_all(page, "//button[@data-renews-orientation]"),
    1L
  )
  testthat::expect_length(
    xml2::xml_find_all(render(), "//button[@data-renews-orientation]"),
    0L
  )
})

testthat::test_that("Orientation identifies material boundary changes", {
  store <- local_orientation_backend_store("memory", "reader-1")
  candidates <- orientation_candidates(store, "reader-1", limit = 3L)
  orientation <- new_rill_orientation(
    reader_id = "reader-1",
    boundary = orientation_boundary(candidates[1:2]),
    question = "What changed?",
    cards = list(),
    agent_run_id = "run-1",
    evaluated_at = as.POSIXct("2026-09-02 16:00:00", tz = "UTC")
  )

  html <- htmltools::renderTags(
    orientation_ui(orientation, candidates[2:3])
  )$html

  testthat::expect_match(
    html,
    "Since then: 1 story added; 1 removed.",
    fixed = TRUE
  )
})

testthat::test_that("Orientation describes non-membership boundary changes", {
  boundary <- list(
    hash = "evaluated",
    document_ids = "document-1",
    candidate_count = 1L
  )
  current <- boundary
  current$hash <- "current"

  testthat::expect_identical(
    orientation_boundary_change(boundary, current),
    "Since then: The stories it looked at have changed."
  )

  boundary$candidates <- list(list(
    entry_id = "entry-1",
    document_id = "document-1"
  ))
  current$candidates <- list(list(
    entry_id = "entry-1",
    document_id = "document-2"
  ))
  current$document_ids <- "document-2"
  testthat::expect_identical(
    orientation_boundary_change(boundary, current),
    "Since then: The stories it looked at have changed."
  )
})

testthat::test_that("Orientation keeps the last evaluation visible", {
  orientation <- list(
    boundary = list(
      hash = "evaluated",
      document_ids = "document-1",
      candidate_count = 1L
    ),
    evaluated_at = as.POSIXct("2026-09-02 16:00:00", tz = "UTC")
  )
  current <- orientation$boundary
  current$hash <- "current"

  due <- htmltools::renderTags(
    orientation_evaluated_basis(orientation, current)
  )$html
  reevaluating <- htmltools::renderTags(
    orientation_evaluated_basis(orientation, current, preparing = TRUE)
  )$html

  testthat::expect_match(due, "Checked", fixed = TRUE)
  testthat::expect_no_match(due, "new since", fixed = TRUE)
  testthat::expect_match(
    reevaluating,
    "Looking again · last checked",
    fixed = TRUE
  )
  testthat::expect_match(
    due,
    'datetime="2026-09-02T16:00:00Z"',
    fixed = TRUE
  )
  testthat::expect_match(due, "Sep 2 at 4:00 PM UTC", fixed = TRUE)

  withr::local_timezone("America/Los_Angeles")
  pacific <- htmltools::renderTags(
    orientation_evaluated_basis(orientation, current)
  )$html
  testthat::expect_identical(pacific, due)
})

testthat::test_that("a quiet Orientation leaves the ordinary queue primary", {
  orientation <- new_rill_orientation(
    reader_id = "reader-1",
    boundary = list(
      hash = "empty-boundary",
      document_ids = character(),
      candidate_count = 0L,
      candidates = list()
    ),
    question = NULL,
    status = "Nothing material has cleared the threshold.",
    cards = list(),
    agent_run_id = "run-1"
  )

  html <- htmltools::renderTags(orientation_ui(orientation, list()))$html

  testthat::expect_match(
    html,
    "Nothing material has cleared the threshold",
    fixed = TRUE
  )
  testthat::expect_match(html, "Nothing stands out", fixed = TRUE)
  testthat::expect_no_match(html, 'id="rill-orientation"', fixed = TRUE)
  testthat::expect_no_match(html, "orientation-step", fixed = TRUE)

  queue_html <- htmltools::renderTags(
    orientation_queue_status_ui(
      orientation,
      list(),
      processing_note = "Orientation is on for OpenAI."
    )
  )$html
  testthat::expect_match(
    queue_html,
    'aria-label="Orientation status"',
    fixed = TRUE
  )
  testthat::expect_match(
    queue_html,
    "Nothing material has cleared the threshold",
    fixed = TRUE
  )
  testthat::expect_match(queue_html, "Checked", fixed = TRUE)
  testthat::expect_no_match(queue_html, "orientation-step", fixed = TRUE)
})

testthat::test_that("Orientation shows what it's looking through", {
  store <- local_orientation_backend_store("memory", "reader-1")
  orientation <- seed_orientation_backend(store, "reader-1")
  state <- orientation_status(store, "reader-1")

  html <- as.character(orientation_ui(NULL, state$candidates, preparing = TRUE))
  testthat::expect_match(
    html,
    paste("Looking through", length(state$candidates), "unread stories"),
    fixed = TRUE
  )
  testthat::expect_match(html, 'id="rill-orientation"', fixed = TRUE)
  testthat::expect_match(html, "Browse unread stories", fixed = TRUE)
  testthat::expect_match(
    html,
    state$candidates[[1L]]$document$title,
    fixed = TRUE
  )
  # Anything that moves for more than five seconds needs a way to stop it.
  testthat::expect_match(html, "Pause the titles", fixed = TRUE)

  # Open picks stay on the page while Rill looks again.
  html <- as.character(orientation_ui(
    state$orientation,
    state$candidates,
    preparing = TRUE
  ))
  testthat::expect_match(html, "Looking again", fixed = TRUE)
  testthat::expect_match(html, "orientation-step is-next", fixed = TRUE)
})

testthat::test_that("the offer to turn Orientation on says what the dialog says", {
  state <- list(
    needs_confirmation = TRUE,
    policy_ready = TRUE,
    destination = rill_agent_data_destination_details(
      "openai/gpt-5",
      base_url = "https://provider.example/tenant/v1",
      policy_url = "https://provider.example/privacy"
    )
  )
  text <- \(ui) {
    gsub("\\s+", " ", xml2::xml_text(xml2::read_html(as.character(ui))))
  }
  page <- orientation_ui(NULL, list(), destination = state)
  dialog <- text(orientation_destination_confirmation_ui(state))

  for (disclosure in orientation_disclosure(state$destination)) {
    testthat::expect_match(text(page), disclosure, fixed = TRUE)
    testthat::expect_match(dialog, disclosure, fixed = TRUE)
  }
  testthat::expect_match(
    as.character(page),
    "https://provider.example/privacy",
    fixed = TRUE
  )
  testthat::expect_match(
    text(page),
    "Endpoint https://provider.example/tenant/v1",
    fixed = TRUE
  )
  testthat::expect_match(text(page), "Turn on with OpenAI", fixed = TRUE)

  # A Reader who turned Orientation off isn't asked again.
  state$needs_confirmation <- FALSE
  testthat::expect_no_match(
    text(orientation_ui(NULL, list(), destination = state)),
    "Turn on with",
    fixed = TRUE
  )
})

testthat::test_that("Orientation asks again before it sends more", {
  store <- local_orientation_backend_store("memory", "reader-1")
  seed_orientation_backend(store, "reader-1")
  state <- orientation_status(store, "reader-1")
  destination <- rill_agent_data_destination_details(
    "openai/gpt-5",
    policy_url = "https://provider.example/privacy"
  )
  page <- \(outgrown) {
    html <- as.character(orientation_ui(
      state$orientation,
      state$candidates,
      destination = list(outgrown = outgrown, destination = destination)
    ))
    gsub("\\s+", " ", xml2::xml_text(xml2::read_html(html)))
  }

  for (disclosure in orientation_disclosure(destination)) {
    testthat::expect_match(page(TRUE), disclosure, fixed = TRUE)
  }
  testthat::expect_match(page(TRUE), "Continue with OpenAI", fixed = TRUE)
  testthat::expect_no_match(page(FALSE), "Continue with", fixed = TRUE)
})

testthat::test_that("the end of the picks says what the Reader did", {
  testthat::expect_identical(
    orientation_finished_sentence(1L, 1L),
    "You read it."
  )
  testthat::expect_identical(
    orientation_finished_sentence(3L, 3L),
    "You read all three."
  )
  testthat::expect_identical(
    orientation_finished_sentence(0L, 2L),
    "You passed on both."
  )
  testthat::expect_identical(
    orientation_finished_sentence(2L, 3L),
    "You read two and passed on one."
  )
})

testthat::test_that("the application shell uses accessible Rill otter branding", {
  config <- rill_config()
  ui <- rill_ui(config)
  marks <- htmltools::tagQuery(ui)$find(
    ".brand-mark .brand-logo"
  )$selectedTags()

  testthat::expect_length(marks, 1L)
  testthat::expect_setequal(
    vapply(marks, function(mark) mark$attribs$src, character(1)),
    rill_asset("icon-192.png")
  )
  testthat::expect_identical(marks[[1L]]$attribs$alt, "")
  favicon <- Filter(
    \(tag) identical(tag$attribs$rel, "icon"),
    htmltools::tagQuery(ui)$find("link")$selectedTags()
  )
  testthat::expect_length(favicon, 1L)
  testthat::expect_identical(
    favicon[[1L]]$attribs$href,
    rill_asset("favicon-32.png")
  )
  touch_icon <- Filter(
    \(tag) identical(tag$attribs$rel, "apple-touch-icon"),
    htmltools::tagQuery(ui)$find("link")$selectedTags()
  )
  testthat::expect_length(touch_icon, 1L)
  testthat::expect_identical(
    touch_icon[[1L]]$attribs$href,
    rill_asset("apple-touch-icon.png")
  )
  manifest <- Filter(
    \(tag) identical(tag$attribs$rel, "manifest"),
    htmltools::tagQuery(ui)$find("link")$selectedTags()
  )
  testthat::expect_length(manifest, 1L)
  testthat::expect_identical(
    manifest[[1L]]$attribs$href,
    rill_asset("app.json")
  )
  testthat::expect_identical(
    manifest[[1L]]$attribs$crossorigin,
    "use-credentials"
  )
})

testthat::test_that("each pane is a named landmark with its own skip link", {
  ui <- htmltools::tagQuery(rill_ui(rill_config()))
  panes <- c(
    navigation_sidebar = "Library",
    story_sidebar = "Stories",
    reader_agent_sidebar = "Ask Rill"
  )
  for (id in names(panes)) {
    pane <- ui$find(paste0("#", id))$selectedTags()
    testthat::expect_identical(pane[[1L]]$name, "aside")
    testthat::expect_identical(pane[[1L]]$attribs[["aria-label"]], panes[[id]])
  }
  links <- ui$find(".rill-skip-link")$selectedTags()
  targets <- unname(vapply(
    links,
    \(link) link$attribs[["data-rill-skip"]],
    character(1)
  ))
  testthat::expect_identical(
    targets,
    c("rill-primary-surface", "story_sidebar", "navigation_sidebar")
  )
  for (target in targets) {
    testthat::expect_length(
      ui$find(paste0("#", target))$selectedTags(),
      1L
    )
  }
})

testthat::test_that("scripts and styles change address with their contents", {
  html <- htmltools::renderTags(rill_ui(rill_config()))$head
  for (name in c(
    "styles.css",
    "app.js",
    "queue.js",
    "ready.js",
    "search.js",
    "ask-rill.js",
    "passage.js",
    "notes.js",
    "place.js",
    "stream.js",
    "verdict.js"
  )) {
    testthat::expect_match(html, rill_asset(name), fixed = TRUE)
    testthat::expect_match(
      rill_asset(name),
      paste0("^rill-assets/", name, "\\?v=[0-9a-f]{16}$")
    )
  }
})

testthat::test_that("quiet reading states show a decorative reading otter", {
  for (ui in list(orientation_ui(NULL, list()), empty_story_list("all"))) {
    images <- htmltools::tagQuery(ui)$find("img")$selectedTags()
    testthat::expect_length(images, 1L)
    testthat::expect_identical(
      images[[1L]]$attribs$src,
      "rill-assets/rill-otter-reading.png"
    )
    testthat::expect_identical(images[[1L]]$attribs$alt, "")
    testthat::expect_identical(images[[1L]]$attribs[["aria-hidden"]], "true")
  }
})

testthat::test_that("appearance control offers system, light, and dark modes", {
  control <- appearance_control_ui()
  html <- htmltools::renderTags(control)$html

  testthat::expect_match(html, "Appearance", fixed = TRUE)
  testthat::expect_match(html, 'value="system" checked', fixed = TRUE)
  testthat::expect_match(html, 'value="light"', fixed = TRUE)
  testthat::expect_match(html, 'value="dark"', fixed = TRUE)
})

testthat::test_that("the application panes use native resizable sidebars", {
  query <- htmltools::tagQuery(rill_ui(rill_config()))
  layouts <- query$find(".bslib-sidebar-layout")$selectedTags()
  sidebars <- query$find(".bslib-sidebar-input")$selectedTags()

  testthat::expect_length(layouts, 3L)
  testthat::expect_length(sidebars, 3L)
  testthat::expect_all_true(vapply(
    sidebars,
    function(sidebar) "data-resizable" %in% names(sidebar$attribs),
    logical(1)
  ))
  testthat::expect_setequal(
    vapply(sidebars, function(sidebar) sidebar$attribs$id, character(1)),
    c("navigation_sidebar", "story_sidebar", "reader_agent_sidebar")
  )
  testthat::expect_identical(
    unname(vapply(
      layouts,
      function(layout) layout$attribs$`data-open-mobile`,
      character(1)
    )),
    rep("closed", 3L)
  )
  testthat::expect_identical(
    unname(vapply(
      layouts,
      function(layout) layout$attribs$`data-open-desktop`,
      character(1)
    )),
    c("open", "open", "closed")
  )
})
testthat::test_that("background refresh exposes accessible progress and manual-reset task buttons", {
  starting <- as.character(feed_refresh_status_ui(list(status = "running")))
  testthat::expect_match(starting, "You can keep reading", fixed = TRUE)
  progress <- as.character(feed_refresh_status_ui(list(
    status = "running",
    index = 1L,
    total = 3L,
    title = "<Example>"
  )))
  testthat::expect_match(progress, 'role="status"', fixed = TRUE)
  testthat::expect_match(progress, 'value="1"', fixed = TRUE)
  testthat::expect_match(progress, 'max="3"', fixed = TRUE)
  testthat::expect_match(progress, "&lt;Example&gt;", fixed = TRUE)
  controls <- as.character(feed_tools_ui())
  document <- xml2::read_html(controls)
  buttons <- xml2::xml_find_all(
    document,
    "//button[@id='refresh_library' or @id='retry_failed_feeds']"
  )
  testthat::expect_length(buttons, 2L)
  testthat::expect_all_true(is.na(xml2::xml_attr(buttons, "data-auto-reset")))
})

testthat::test_that("Orientation failure retains current cards and evidence", {
  reader_id <- "reader-1"
  store <- rill_store(list(demo_mode = TRUE, actor_id = reader_id))
  state <- orientation_status(store, reader_id)
  failure <- orientation_failure_message(
    list(terminal_reason = "agent_error:httr2_http_401")
  )
  ui <- orientation_ui(state$orientation, state$candidates, failure = failure)
  html <- htmltools::renderTags(ui)$html
  query <- htmltools::tagQuery(ui)

  testthat::expect_match(html, state$orientation$question, fixed = TRUE)
  testthat::expect_match(
    html,
    state$orientation$cards[[1L]]$evidence,
    fixed = TRUE
  )
  testthat::expect_match(html, "Its API key may be missing", fixed = TRUE)
  testthat::expect_match(
    html,
    "These are the picks from last time.",
    fixed = TRUE
  )
  testthat::expect_length(query$find("#retry_orientation")$selectedTags(), 1L)
})

testthat::test_that("Orientation reports native errors and causes as escaped text", {
  error <- tryCatch(
    rlang::abort(
      "Orientation failed",
      parent = rlang::error_cnd(
        "httr2_http_429",
        message = "Quota exceeded for <model>",
        response = list(body = "private response payload")
      )
    ),
    error = identity
  )
  html <- htmltools::renderTags(orientation_failure_ui(error))$html
  testthat::expect_match(html, "Error details", fixed = TRUE)
  testthat::expect_match(html, "Quota exceeded for &lt;model&gt;", fixed = TRUE)
  testthat::expect_match(html, "Caused by error", fixed = TRUE)
  testthat::expect_match(html, "Backtrace", fixed = TRUE)
  testthat::expect_no_match(html, "private response payload", fixed = TRUE)
})

testthat::test_that("queue actions have a named button and explicit state", {
  entry <- as.list(sample_rill_data()$entries[1, , drop = FALSE])
  entry$feed_title <- "The R Blog"
  entry$read_at <- NA_character_
  entry$saved <- TRUE
  html <- htmltools::renderTags(story_card(entry, 1L))$html
  testthat::expect_match(
    html,
    'aria-label="Open Welcome to Rill',
    fixed = TRUE
  )
  testthat::expect_match(html, 'data-queue-action="mark_read"', fixed = TRUE)
  testthat::expect_no_match(html, 'class="story-actions" hidden', fixed = TRUE)
  testthat::expect_match(html, 'aria-pressed="true"', fixed = TRUE)
  testthat::expect_match(html, '>Saved</span>', fixed = TRUE)
  testthat::expect_match(html, ">RB</span>", fixed = TRUE)
})

testthat::test_that("an answer on its way elsewhere can be reached or stopped", {
  testthat::expect_null(reader_agent_status_ui())
  status <- \(...) {
    as.character(reader_agent_status_ui(list(title = "Tides", ...)))
  }
  testthat::expect_match(status(), 'role="status"', fixed = TRUE)
  testthat::expect_match(status(), 'id="stop_other_answer"', fixed = TRUE)
  testthat::expect_no_match(status(), "return_to_answer", fixed = TRUE)
  testthat::expect_match(
    status(same_copy = TRUE),
    'id="return_to_answer"',
    fixed = TRUE
  )
})

testthat::test_that("combined Group controls stay separate from refreshing navigation", {
  html <- htmltools::renderTags(group_reading_control_ui())$html
  testthat::expect_match(html, 'id="reading_groups"', fixed = TRUE)
  testthat::expect_match(html, 'id="reading_group_match"', fixed = TRUE)
  testthat::expect_match(html, "Any selected Group", fixed = TRUE)
  testthat::expect_match(html, "All selected Groups", fixed = TRUE)
  testthat::expect_match(html, 'onclick="rillOpenQueue()"', fixed = TRUE)
})

testthat::test_that("ungrouped feed choices are searchable and Captures cannot be grouped", {
  feeds <- data.frame(
    feed_id = c("feed", "capture"),
    title = c("Loose feed", "Local captures"),
    folder = c("Unsorted", "Captured"),
    source_kind = c("subscription", "capture"),
    status = "active",
    poll_status = "new"
  )
  feeds$groups <- list(character(), character())
  choices <- feed_manager_choices(feeds)
  testthat::expect_contains(names(choices), "Loose feed · Ungrouped")
  testthat::expect_contains(names(choices), "Local captures · Captures")
  bulk <- htmltools::renderTags(group_management_ui(
    feeds,
    data.frame(group_id = character(), name = character())
  ))$html
  testthat::expect_no_match(bulk, "Local captures", fixed = TRUE)
  single <- htmltools::renderTags(feed_organization_control_ui(as.list(feeds[
    2,
  ])))$html
  testthat::expect_no_match(single, "Save Groups", fixed = TRUE)
})

testthat::test_that("timeline images only use session proxy paths", {
  entry <- as.list(sample_rill_data()$entries[1L, ])
  entry$read_at <- NA_character_
  entry$preview_image_url <- "https://images.example/photo.png"
  direct <- htmltools::renderTags(story_card(
    entry,
    1L,
    preview_src = entry$preview_image_url
  ))$html
  testthat::expect_no_match(direct, "<img", fixed = TRUE)
  proxied <- htmltools::renderTags(story_card(
    entry,
    1L,
    preview_src = "session/test/dataobj/queue-preview?entry_id=one"
  ))$html
  testthat::expect_match(proxied, 'src="session/', fixed = TRUE)
  testthat::expect_no_match(proxied, "https://images.example", fixed = TRUE)
})

testthat::test_that("timeline descriptions expose source excerpts and image alt text", {
  entry <- as.list(sample_rill_data()$entries[1L, ])
  entry$read_at <- NA_character_
  entry$summary <- "A publisher's source excerpt."
  entry$preview_image_alt <- "A wooded valley."
  html <- htmltools::renderTags(story_card(
    entry,
    1L,
    preview_src = "session/test/image"
  ))$html
  document <- xml2::read_html(html)
  card <- xml2::xml_find_first(
    document,
    "//button[contains(@class, 'story-card')]"
  )
  ids <- strsplit(xml2::xml_attr(card, "aria-describedby"), " ", fixed = TRUE)[[
    1L
  ]]
  testthat::expect_length(ids, 2L)
  summary <- xml2::xml_find_first(
    document,
    paste0("//*[@id='", ids[[1L]], "']")
  )
  image <- xml2::xml_find_first(document, paste0("//*[@id='", ids[[2L]], "']"))
  testthat::expect_identical(xml2::xml_text(summary), entry$summary)
  testthat::expect_identical(
    xml2::xml_attr(image, "alt"),
    entry$preview_image_alt
  )
  entry$summary <- NA_character_
  entry$preview_image_alt <- NA_character_
  html <- htmltools::renderTags(story_card(entry, 1L))$html
  testthat::expect_no_match(html, "aria-describedby", fixed = TRUE)
})

testthat::test_that("Orientation folds the unpicked queue into themes", {
  store <- local_orientation_backend_store("memory", "reader-1")
  candidates <- orientation_candidates(store, "reader-1", limit = 4L)
  boundary <- orientation_boundary(candidates)
  card <- list(
    document_id = candidates[[1L]]$document$document_id,
    entry_id = candidates[[1L]]$entry$entry_id,
    interpretation = "Interpretation 1",
    why_now = "Why now 1",
    evidence = "Rill keeps the source feed. That separation matters."
  )
  entry_ids <- vapply(
    candidates[2:3],
    \(candidate) candidate$entry$entry_id,
    character(1)
  )
  orientation <- new_rill_orientation(
    reader_id = "reader-1",
    boundary = boundary,
    question = "What must stay separate?",
    cards = list(card),
    themes = list(
      list(
        name = "Shiny surfaces",
        note = "Two Shiny pieces.",
        entry_ids = entry_ids
      )
    ),
    agent_run_id = "run-1"
  )

  rendered <- orientation_ui(
    with_test_picks(orientation, candidates),
    candidates
  )
  html <- htmltools::renderTags(rendered)$html
  query <- htmltools::tagQuery(rendered)

  testthat::expect_match(html, "More in your unread", fixed = TRUE)
  testthat::expect_match(html, "Shiny surfaces", fixed = TRUE)
  testthat::expect_match(html, "Two Shiny pieces.", fixed = TRUE)
  testthat::expect_match(html, "rillBrowseOrientationTheme", fixed = TRUE)
  testthat::expect_match(html, orientation$themes[[1L]]$theme_id, fixed = TRUE)
  testthat::expect_match(html, "Browse all 6 unread", fixed = TRUE)
  testthat::expect_match(
    html,
    "1 more fits no topic, and 2 weren't checked.",
    fixed = TRUE
  )
  counts <- query$find(".orientation-theme-count")$selectedTags()
  testthat::expect_length(counts, 1L)
  testthat::expect_identical(counts[[1L]]$children[[1L]], 2L)
  testthat::expect_no_match(html, "orientation-connector", fixed = TRUE)
  reads <- query$find(".orientation-read")$selectedTags()
  testthat::expect_identical(
    reads[[1L]]$children[[1L]],
    candidates[[1L]]$document$title
  )
})

testthat::test_that("a long passage is shortened to what the source says", {
  short <- "First sentence. Second sentence."
  testthat::expect_identical(orientation_passage_shown(short), short)

  sentence <- paste0(
    "It said \u201c",
    paste(rep("words", 20L), collapse = " "),
    ".\u201d"
  )
  long <- paste(rep(sentence, 5L), collapse = " ")
  shown <- orientation_passage_shown(long)
  testthat::expect_identical(shown, paste(rep(sentence, 3L), collapse = " "))
  testthat::expect_identical(startsWith(long, shown), TRUE)

  unbroken <- paste(rep("words", 200L), collapse = " ")
  shown <- orientation_passage_shown(unbroken)
  testthat::expect_match(shown, "words$")
  testthat::expect_lte(nchar(shown), 420L)
})

testthat::test_that("enabled memory is disclosed to the named model destination", {
  withr::local_envvar(DATABASE_URL = "", RILL_READER_MEMORY_ENABLED = "true")
  config <- rill_config()
  html <- htmltools::renderTags(reader_pane_ui(config))$html
  testthat::expect_match(
    html,
    "your accepted Reader Memory, and what it looks up in your Library.",
    fixed = TRUE
  )
  navigation <- htmltools::renderTags(navigation_sidebar_ui(config))$html
  testthat::expect_match(navigation, 'id="memory-open"', fixed = TRUE)
  config$reader_memory_enabled <- FALSE
  disabled <- htmltools::renderTags(navigation_sidebar_ui(config))$html
  testthat::expect_no_match(disabled, 'id="memory-open"', fixed = TRUE)
})
