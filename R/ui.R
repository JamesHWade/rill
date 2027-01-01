rill_ui <- function(config) {
  notes_base <- notes_link_base()
  bslib::page_fillable(
    lang = "en",
    if (identical(config$identity_mode, "auth0")) {
      shinyOAuth::use_shinyOAuth()
    },
    theme = bslib::bs_theme(
      version = 5,
      brand = brand.yml::read_brand_yml(
        rill_package_file("app", "_brand.yml")
      )
    ),
    fillable_mobile = TRUE,
    # Session checks make Shiny busy even when the page hasn't changed.
    shiny::useBusyIndicators(pulse = FALSE),
    shiny::tags$head(
      shiny::tags$meta(
        name = "viewport",
        content = "width=device-width, initial-scale=1"
      ),
      shiny::tags$link(
        rel = "icon",
        type = "image/png",
        sizes = "32x32",
        href = rill_asset("favicon-32.png")
      ),
      shiny::tags$link(
        rel = "apple-touch-icon",
        sizes = "180x180",
        href = rill_asset("apple-touch-icon.png")
      ),
      shiny::tags$link(
        rel = "manifest",
        href = rill_asset("app.json"),
        crossorigin = "use-credentials"
      ),
      shiny::tags$meta(name = "theme-color", content = "#fffdf7"),
      shiny::tags$title("Rill"),
      shiny::tags$meta(name = "rill-link-base", content = passage_link_base()),
      if (nzchar(notes_base)) {
        shiny::tags$meta(
          name = "rill-notes-base",
          content = notes_base,
          `data-vault` = Sys.getenv("RILL_NOTES_VAULT")
        )
      },
      shiny::tags$link(rel = "stylesheet", href = rill_asset("styles.css")),
      shiny::tags$script(src = rill_asset("comfort.js")),
      shiny::tags$script(src = rill_asset("app.js")),
      shiny::tags$script(src = rill_asset("obsidian.js")),
      shiny::tags$script(src = rill_asset("address.js")),
      shiny::tags$script(src = rill_asset("passage-links.js")),
      shiny::tags$script(src = rill_asset("notice.js")),
      shiny::tags$script(src = rill_asset("queue.js")),
      shiny::tags$script(src = rill_asset("ready.js")),
      shiny::tags$script(src = rill_asset("search.js")),
      shiny::tags$script(src = rill_asset("evidence.js")),
      shiny::tags$script(src = rill_asset("ask-rill.js")),
      shiny::tags$script(src = rill_asset("passage.js")),
      shiny::tags$script(src = rill_asset("highlights.js")),
      shiny::tags$script(src = rill_asset("notes.js")),
      shiny::tags$script(src = rill_asset("place.js")),
      shiny::tags$script(src = rill_asset("stream.js")),
      shiny::tags$script(src = rill_asset("steady.js")),
      shiny::tags$script(src = rill_asset("verdict.js")),
      shiny::tags$script(src = rill_asset("link-preview.js"))
    ),
    rill_skip_links_ui(),
    rill_system_status_ui(),
    shortcut_help_ui(),
    link_preview_ui(),
    bslib::as_fill_carrier(
      shiny::tags$main(
        id = "rill-app",
        class = "app-shell",
        `data-usage` = if (usage_enabled(config)) "on",
        `data-compact-surface` = "queue",
        `data-operational-telemetry` = tolower(as.character(isTRUE(
          config$telemetry_enabled
        ))),
        `aria-busy` = "true",
        name_panes(bslib::layout_sidebar(
          bslib::layout_sidebar(
            reader_pane_ui(config),
            sidebar = story_sidebar_ui(),
            fillable = TRUE,
            fill = TRUE,
            border = FALSE,
            border_radius = FALSE,
            padding = 0,
            gap = 0,
            height = "100%",
            class = "reader-pane"
          ),
          sidebar = navigation_sidebar_ui(config),
          fillable = TRUE,
          fill = TRUE,
          border = FALSE,
          border_radius = FALSE,
          padding = 0,
          gap = 0,
          height = "100%",
          class = "reading-shell"
        )),
        compact_navigation_ui()
      )
    )
  )
}

# Browsers may keep these files, so the address changes with the contents. A
# new version of the page never runs with an old script.
rill_asset <- function(name) {
  version <- digest::digest(
    file = rill_package_file("app", "www", name),
    algo = "xxhash64"
  )
  paste0("rill-assets/", name, "?v=", version)
}

# bslib doesn't pass attributes on to the pane itself, which is the landmark a
# screen reader lists.
name_panes <- function(layout) {
  names <- c(
    navigation_sidebar = "Library",
    story_sidebar = "Stories",
    reader_agent_sidebar = "Ask Rill"
  )
  query <- htmltools::tagQuery(layout)
  for (id in names(names)) {
    query$find(paste0("#", id))$addAttrs(`aria-label` = names[[id]])
  }
  query$allTags()
}
