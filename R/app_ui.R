#' @include mod_home.R
#' @include helpers_tooltips.R
NULL

app_theme <- bslib::bs_theme(
  version = 5,
  primary = "#33526B",
  secondary = "#5B6472",
  success = "#3C6E52",
  info = "#33526B",
  warning = "#A65A34",
  danger = "#A3443F",
  base_font = bslib::font_collection(bslib::font_google("Public Sans", wght = c(400, 500, 600, 700)), "system-ui", "sans-serif"),
  heading_font = bslib::font_collection(bslib::font_google("Newsreader", wght = c(400, 500, 600)), "Georgia", "serif"),
  code_font = bslib::font_collection(bslib::font_google("IBM Plex Mono", wght = c(400, 500)), "monospace"),
  `enable-rounded` = TRUE
)

# A page is shown once its inputs exist; until then it says what is missing and how to get it.
page_panel <- function(value, content) {
  gate <- PAGE_GATES[[value]]
  flag <- paste0("open_", value)
  footer <- if (value %in% FLOW_PAGES) uiOutput(paste0("footer_", value))
  tabPanel(NAV_PAGES[[value]]$label, value = value,
    if (is.null(gate)) tagList(content, footer)
    else tagList(
      unless_flag(flag, empty_state(gate$title, gate$text, go_button(gate$page, gate$cta, "btn-primary"))),
      when_flag(flag, content, footer)))
}

workflow_pages_ui <- function() {
  div(class = "sem-page-host",
    tabsetPanel(id = "main_tabs", type = "tabs", selected = "tab_home",
      page_panel("tab_home", homeUI()),
      page_panel("tab_power", powerUI("power")),
      page_panel("tab_data", dataUI("data")),
      page_panel("tab_scales", scalesUI("scales")),
      page_panel("tab_cfa", cfaUI("cfa")),
      page_panel("tab_sem", semUI("sem")),
      page_panel("tab_moderation", moderationUI("moderation")),
      page_panel("tab_longitudinal", longitudinalUI("longitudinal")),
      page_panel("tab_export", exportUI("export")),
      page_panel("tab_trail", trailUI("trail")),
      page_panel("tab_learn", learnUI("learn"))
    )
  )
}

golem_add_external_resources <- function() {
  golem::add_resource_path("www", app_sys("app/www"))
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "icon", href = "www/favicon.svg", type = "image/svg+xml"),
    tags$link(rel = "stylesheet", href = "www/custom.css"),
    tags$script(HTML(paste0("window.SEMPATHY_TIPS = ", gsub("</", "<\\/", tooltip_payload(), fixed = TRUE), ";"))),
    tags$script(src = "www/js/sempathy.js")
  )
}

app_ui <- function(request) {
  bslib::page_fluid(
    theme = app_theme,
    title = "SEMpathy: structural equation modelling",
    lang = "en",
    golem_add_external_resources(),
    tags$a(href = "#sem-main", class = "sem-skip-link", "Skip to the page"),
    div(class = "sem-app-shell",
      tags$aside(class = "sem-sidebar", role = "navigation", `aria-label` = "Analysis steps",
        tags$a(href = "#", class = "sem-brand", onclick = "SEMpathy.go('tab_home'); return false;",
          tags$img(src = "www/favicon.svg", class = "sem-brand-mark", alt = ""),
          tags$span(class = "sem-brand-text", tags$strong("SEMpathy"), tags$small("you've got this \\(^o^)/"))
        ),
        div(class = "sem-nav-search-wrap",
          tags$input(id = "sem-nav-search", type = "search", placeholder = "Find a step", `aria-label` = "Find a step", autocomplete = "off"),
          tags$kbd("Ctrl K")
        ),
        div(class = "sem-sidebar-scroll", uiOutput("sidebar_nav")),
        div(class = "sem-sidebar-footer",
          uiOutput("project_chip"),
          div(class = "sem-footer-actions",
            tags$button(type = "button", class = "sem-footer-action", onclick = "SEMpathy.openProjects()", "Projects"),
            tags$button(type = "button", class = "sem-footer-action", onclick = "SEMpathy.quickSave()", "Save ", tags$kbd("Ctrl S"))
          )
        )
      ),
      div(class = "sem-main-column",
        div(class = "sem-topbar",
          tags$button(type = "button", class = "sem-menu-toggle", onclick = "SEMpathy.toggleSidebar()",
            `aria-label` = "Open navigation", "\u2630"),
          uiOutput("context_bar"),
          # Plain-language notes for students; hides them, never the statistics or the warnings.
          tags$button(type = "button", id = "sem-guides-toggle", class = "sem-switch", role = "switch", `aria-checked` = "true",
            onclick = "SEMpathy.toggleGuides()", span(class = "sem-switch-track"), "Plain-language notes")
        ),
        tags$main(id = "sem-main", class = "sem-main-content", tabindex = "-1", workflow_pages_ui())
      )
    )
  )
}
