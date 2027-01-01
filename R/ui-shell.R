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
rill_menu <- function(
  trigger,
  ...,
  class = NULL,
  align = "end",
  close = "outside"
) {
  shiny::tags$div(
    class = "dropdown rill-menu",
    htmltools::tagAppendAttributes(
      trigger,
      `data-bs-toggle` = "dropdown",
      `data-bs-auto-close` = close,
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

rill_otter_icon <- function(size, class = NULL) {
  # Keep the installed app's artwork square so each platform can mask it.
  shiny::tags$img(
    class = class,
    src = rill_asset("icon-192.png"),
    alt = "",
    width = size,
    height = size,
    style = "border-radius: 22%"
  )
}

rill_otter_mark <- function(class) {
  shiny::tags$span(
    class = class,
    `aria-hidden` = "true",
    rill_otter_icon(48, "brand-logo")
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

# A row of choices that the browser keeps for this device. `app.js` reads and
# saves them, so no Shiny input is involved. Each choice is a label, or a label
# with an icon.
choice_control_ui <- function(name, legend, choices, selected, legend_class) {
  shiny::tags$fieldset(
    class = "choice-control",
    shiny::tags$legend(class = legend_class, legend),
    lapply(names(choices), function(value) {
      id <- paste(name, value, sep = "-")
      shiny::tags$label(
        class = "choice-option",
        `for` = id,
        shiny::tags$input(
          id = id,
          type = "radio",
          name = name,
          value = value,
          checked = if (identical(value, selected)) NA
        ),
        choices[[value]]
      )
    })
  )
}

appearance_control_ui <- function() {
  choice_control_ui(
    "rill_theme_mode",
    "Appearance",
    list(
      system = shiny::tagList(bsicons::bs_icon("circle-half"), "System"),
      light = shiny::tagList(bsicons::bs_icon("sun"), "Light"),
      dark = shiny::tagList(bsicons::bs_icon("moon-stars"), "Dark")
    ),
    selected = "system",
    legend_class = "visually-hidden"
  )
}

text_settings_ui <- function() {
  size <- function(label, class) {
    shiny::tagList(
      shiny::tags$span(class = class, `aria-hidden` = "true", "A"),
      shiny::tags$span(class = "visually-hidden", label)
    )
  }
  rill_menu(
    icon_button("Text settings", "type", id = "rill-text-settings"),
    class = "text-settings",
    choice_control_ui(
      "rill_text_size",
      "Text size",
      list(
        small = size("Small", "size-small"),
        medium = size("Medium", "size-medium"),
        large = size("Large", "size-large"),
        larger = size("Larger", "size-larger")
      ),
      selected = "medium",
      legend_class = "choice-legend"
    ),
    choice_control_ui(
      "rill_text_face",
      "Typeface",
      list(
        serif = shiny::tags$span(class = "face-serif", "Serif"),
        sans = "Sans"
      ),
      selected = "serif",
      legend_class = "choice-legend"
    ),
    shiny::tags$div(
      class = "text-width",
      choice_control_ui(
        "rill_text_width",
        "Line length",
        list(narrow = "Short", medium = "Medium", wide = "Long"),
        selected = "medium",
        legend_class = "choice-legend"
      )
    )
  )
}

shortcut_help_ui <- function() {
  group <- function(title, ...) {
    keys <- list(...)
    shiny::tagList(
      shiny::tags$h3(title),
      shiny::tags$dl(
        lapply(keys, function(key) {
          shiny::tags$div(
            shiny::tags$dt(lapply(key[-1L], shiny::tags$kbd)),
            shiny::tags$dd(key[[1L]])
          )
        })
      )
    )
  }
  shiny::tags$dialog(
    id = "rill-shortcuts",
    class = "shortcut-help",
    `aria-labelledby` = "rill-shortcuts-title",
    shiny::tags$header(
      shiny::tags$h2(id = "rill-shortcuts-title", "Keyboard shortcuts"),
      shiny::tags$form(
        method = "dialog",
        shiny::tags$button(
          type = "submit",
          class = "btn-close",
          `aria-label` = "Close"
        )
      )
    ),
    group(
      "Moving around",
      c("Next story or pick", "J"),
      c("Previous story or pick", "K"),
      c("Search stories", "/"),
      c("Close what's open, one step at a time", "Esc"),
      c("Show this list", "?")
    ),
    group(
      "With a story",
      c("Star or unstar", "F"),
      c("Save or unsave", "S"),
      c("Mark read or unread", "M"),
      c("Highlight the selected text", "H"),
      c("Go to the next note, yours or Rill's", "N"),
      c("Open the original in a new tab", "O"),
      c("Open or close Ask Rill, or ask about selected text", "A")
    ),
    shiny::tags$p("Shortcuts pause while you type in a field.")
  )
}
