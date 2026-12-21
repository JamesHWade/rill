rill_modal_dialog <- function(title, ..., id = "rill-modal") {
  title_id <- paste0(id, "-title")
  modal <- shiny::modalDialog(
    title = shiny::tags$span(id = title_id, title),
    ...
  )
  modal <- htmltools::tagQuery(modal)$find(".modal-dialog")$addClass(
    "modal-dialog-scrollable"
  )$reset()$find(".modal-header")$append(
    shiny::tags$button(
      type = "button",
      class = "btn-close",
      `data-bs-dismiss` = "modal",
      `data-dismiss` = "modal",
      `aria-label` = "Close"
    )
  )$allTags()
  htmltools::tagAppendAttributes(
    modal,
    role = "dialog",
    `aria-modal` = "true",
    `aria-labelledby` = title_id
  )
}

rill_skip_links_ui <- function() {
  link <- function(target, label) {
    shiny::tags$a(
      class = "rill-skip-link",
      href = paste0("#", target),
      `data-rill-skip` = target,
      label
    )
  }
  shiny::tags$nav(
    class = "rill-skip-links",
    `aria-label` = "Skip to",
    link("rill-primary-surface", "Skip to reading"),
    link("story_sidebar", "Skip to stories"),
    link("navigation_sidebar", "Skip to Library")
  )
}

# A Bootstrap dropdown keeps its contents in the page, so Shiny inputs and
# outputs inside it work before it first opens, and it closes on Escape or an
# outside click.
rill_menu <- function(trigger, ..., class = NULL, align = "end") {
  shiny::tags$div(
    class = "dropdown rill-menu",
    htmltools::tagAppendAttributes(
      trigger,
      `data-bs-toggle` = "dropdown",
      `data-bs-auto-close` = "outside",
      `data-bs-popper-config` = '{"strategy":"fixed"}',
      `aria-expanded` = "false"
    ),
    shiny::tags$div(
      class = paste(
        c("dropdown-menu", paste0("dropdown-menu-", align), class),
        collapse = " "
      ),
      ...
    )
  )
}

icon_button <- function(label, icon, class = NULL, ...) {
  shiny::tags$button(
    type = "button",
    class = paste(c("icon-button", class), collapse = " "),
    title = label,
    `aria-label` = label,
    ...,
    bsicons::bs_icon(icon)
  )
}

rill_system_status_ui <- function() {
  shiny::tags$div(
    id = "rill-system-status",
    class = "rill-system-status is-starting",
    `data-state` = "starting",
    role = "status",
    `aria-live` = "polite",
    `aria-atomic` = "true",
    shiny::tags$span(
      class = "rill-system-status-icon",
      `aria-hidden` = "true",
      bsicons::bs_icon("cloud")
    ),
    shiny::tags$span(
      class = "rill-system-status-copy",
      shiny::tags$strong(
        id = "rill-system-status-title",
        "Opening Rill"
      ),
      shiny::tags$span(
        id = "rill-system-status-detail",
        "Connecting to your Library\u2026"
      )
    ),
    shiny::tags$button(
      id = "rill-system-status-action",
      type = "button",
      class = "rill-system-status-action",
      onclick = "rillRecoverConnection()",
      hidden = TRUE,
      "Reload Rill"
    )
  )
}

rill_otter_mark <- function(class) {
  shiny::tags$span(
    class = class,
    `aria-hidden` = "true",
    shiny::tags$img(
      class = "brand-logo",
      src = "rill-assets/rill-otter-mark.png",
      alt = "",
      width = 48,
      height = 48
    )
  )
}

# Each source keeps its own color, so a Reader can spot it while scanning.
source_mark_ui <- function(source) {
  hue <- strtoi(substr(digest::digest(source, "xxhash32"), 1L, 4L), 16L)
  shiny::tags$span(
    class = "source-mark",
    style = paste0("--source-hue:", hue %% 360L),
    `aria-hidden` = "true",
    source_initials(source)
  )
}

rill_reading_otter <- function(class) {
  shiny::tags$img(
    class = class,
    src = "rill-assets/rill-otter-reading.png",
    alt = "",
    `aria-hidden` = "true",
    width = 200,
    height = 200
  )
}

appearance_control_ui <- function() {
  options <- list(
    system = list(icon = "circle-half", label = "System"),
    light = list(icon = "sun", label = "Light"),
    dark = list(icon = "moon-stars", label = "Dark")
  )

  shiny::tags$fieldset(
    class = "appearance-control",
    shiny::tags$legend(class = "visually-hidden", "Appearance"),
    lapply(names(options), function(value) {
      option <- options[[value]]
      input_id <- paste0("rill-theme-", value)
      shiny::tags$label(
        class = "appearance-option",
        `for` = input_id,
        shiny::tags$input(
          id = input_id,
          type = "radio",
          name = "rill_theme_mode",
          value = value,
          checked = if (identical(value, "system")) NA else NULL
        ),
        bsicons::bs_icon(option$icon),
        option$label
      )
    })
  )
}
