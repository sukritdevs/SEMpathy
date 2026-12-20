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
  base_font = bslib::font_collection(bslib::font_google("Public Sans"), "system-ui", "sans-serif"),
  heading_font = bslib::font_collection(bslib::font_google("Newsreader"), "Georgia", "serif"),
  code_font = bslib::font_collection(bslib::font_google("IBM Plex Mono"), "monospace"),
  `enable-rounded` = TRUE
)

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
    tags$script(HTML(paste0("window.SEMPATHY_TIPS = ", gsub("</", "<\\/", tooltip_payload(), fixed = TRUE), ";"))),
    tags$script(src = "www/js/sempathy.js")
  )
}

app_ui <- function(request) {
  bslib::page_fluid(
    theme = app_theme,
    title = "SEMpathy: structural equation modelling, explained",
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
          # For readers who know the method: hides the explanations, never the warnings.
          tags$button(type = "button", id = "sem-guides-toggle", class = "btn btn-link btn-sm", `aria-pressed` = "true",
            onclick = "SEMpathy.toggleGuides()", "Hide explanations")
        ),
        tags$main(id = "sem-main", class = "sem-main-content", tabindex = "-1", workflow_pages_ui())
      )
    )
  )
}
