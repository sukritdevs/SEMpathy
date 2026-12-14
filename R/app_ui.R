#' @include mod_home.R
NULL

app_theme <- bslib::bs_theme(
  version = 5,
  primary = "#2E6272",
  secondary = "#65758B",
  success = "#34735F",
  info = "#2E6272",
  warning = "#A76B31",
  danger = "#A3443F",
  `enable-rounded` = TRUE
)

sidebar_nav_button <- function(label, value, icon, state = "ready", active = FALSE, description = NULL) {
  tags$button(
    type = "button",
    class = paste("sem-nav-item", if (active) "active", if (identical(state, "locked")) "is-locked"),
    `data-value` = value,
    `data-cl-tip-text` = description %||% label,
    `aria-current` = if (active) "page" else NULL,
    onclick = sprintf("SEMpathy.go('%s')", value),
    tags$span(class = "sem-nav-icon", icon),
    tags$span(class = "sem-nav-label", label),
    tags$span(class = paste("sem-status-dot", state), `aria-label` = state)
  )
}

workflow_pages_ui <- function() {
  div(class = "sem-page-host",
    tabsetPanel(id = "main_tabs", type = "tabs", selected = "tab_home",
      tabPanel("Overview", value = "tab_home", homeUI()),
      tabPanel("1 · Data", value = "tab_data", dataUI("data")),
      tabPanel("2 · Scales", value = "tab_scales", scalesUI("scales")),
      tabPanel("3 · CFA", value = "tab_cfa", cfaUI("cfa")),
      tabPanel("4 · SEM", value = "tab_sem", semUI("sem")),
      tabPanel("5 · Latent Moderation", value = "tab_moderation", moderationUI("moderation")),
      tabPanel("6 · Export", value = "tab_export", exportUI("export"))
    )
  )
}

golem_add_external_resources <- function() {
  golem::add_resource_path("www", app_sys("app/www"))
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "icon", href = "www/favicon.svg", type = "image/svg+xml"),
    tags$link(rel = "stylesheet", href = "www/custom.css"),
    tags$script(src = "www/js/sempathy.js")
  )
}

app_ui <- function(request) {
  bslib::page_fluid(
    theme = app_theme,
    title = "SEMpathy — SEM analysis workspace",
    golem_add_external_resources(),
    tags$a(href = "#sem-main", class = "sem-skip-link", "Skip to analysis"),
    div(class = "sem-app-shell",
      tags$aside(class = "sem-sidebar", role = "navigation", `aria-label` = "Analysis workflow",
        tags$a(href = "#", class = "sem-brand", onclick = "SEMpathy.go('tab_home'); return false;",
          tags$img(src = "www/favicon.svg", class = "sem-brand-mark", alt = "SEMpathy logo"),
          tags$span(class = "sem-brand-text", tags$strong("SEMpathy"), tags$small("you've got this \\(^o^)/"))
        ),
        div(class = "sem-nav-search-wrap",
          tags$span(class = "sem-search-icon", "⌕"),
          tags$input(id = "sem-nav-search", type = "search", placeholder = "Find a step…", autocomplete = "off"),
          tags$kbd("Ctrl K")
        ),
        div(class = "sem-sidebar-scroll", uiOutput("sidebar_nav")),
        div(class = "sem-sidebar-footer",
          uiOutput("project_chip"),
          div(class = "sem-project-actions",
            tags$button(type = "button", class = "sem-footer-action", onclick = "SEMpathy.openProjects()",
              tags$span("▣"), tags$span("Projects")),
            tags$button(type = "button", class = "sem-footer-action sem-save-action", onclick = "SEMpathy.quickSave()",
              tags$span("↥"), tags$span("Save"), tags$kbd("Ctrl S"))
          ),
          uiOutput("autosave_indicator")
        )
      ),
      div(class = "sem-main-column",
        div(class = "sem-topbar",
          tags$button(type = "button", class = "sem-menu-toggle", onclick = "SEMpathy.toggleSidebar()",
            `aria-label` = "Open navigation", "☰"),
          uiOutput("context_bar"),
          div(class = "sem-topbar-actions",
            tags$button(type = "button", class = "btn btn-sm btn-outline-secondary", onclick = "SEMpathy.openProjects()", "Open project"),
            tags$button(type = "button", class = "btn btn-sm btn-primary", onclick = "SEMpathy.quickSave()", "Save")
          )
        ),
        tags$main(id = "sem-main", class = "sem-main-content", workflow_pages_ui())
      )
    )
  )
}
