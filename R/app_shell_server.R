#' @include helpers_project_store.R
NULL

app_shell_server <- function(server_env) {
  eval(substitute({
  observeEvent(input$main_nav, {
    updateTabsetPanel(session, "main_tabs", selected = input$main_nav)
    session$sendCustomMessage("scrollTop", list())
  }, ignoreInit = TRUE)

  output$sidebar_nav <- renderUI({
    active <- input$main_tabs %||% "tab_home"
    state <- function(value) {
      if (identical(value, "tab_home")) return("ready")
      if (NAV_PAGES[[value]]$is_done(rv)) "done" else if (is.null(rv$df) && value != "tab_data") "locked" else "ready"
    }
    nav_button <- function(value) {
      page <- NAV_PAGES[[value]]
      st   <- state(value)
      tags$button(
        type = "button", class = paste("sem-nav-item", if (identical(active, value)) "active"),
        `data-value` = value, `data-state` = st,
        `aria-current` = if (identical(active, value)) "page" else NULL,
        title = page$description,
        onclick = sprintf("SEMpathy.go('%s')", value),
        tags$span(class = "sem-nav-icon", page$icon),
        tags$span(class = "sem-nav-label", page$label),
        tags$span(class = paste("sem-status-dot", st), `aria-label` = st)
      )
    }
    items <- lapply(seq_along(NAV_PAGE_ORDER), function(i) {
      value <- NAV_PAGE_ORDER[i]
      page  <- NAV_PAGES[[value]]
      group_label <- page$group %||% "WORKSPACE"
      prev_group  <- if (i == 1) NULL else (NAV_PAGES[[NAV_PAGE_ORDER[i - 1]]]$group %||% "WORKSPACE")
      tagList(
        if (i == 1 || !identical(group_label, prev_group)) div(class = "sem-nav-group-title", group_label),
        nav_button(value)
      )
    })
    tagList(items)
  })

  output$context_bar <- renderUI({
    page <- NAV_PAGES[[input$main_tabs %||% "tab_home"]]$context_title %||% "SEMpathy"
    dataset <- if (is.null(rv$df)) "No dataset loaded" else
      sprintf("%s rows · %s variables", format(nrow(rv$df), big.mark = ","), ncol(rv$df))
    div(class = "sem-context-line", tags$span(class = "sem-context-page", page),
        tags$span(class = "sem-context-sep", "·"), tags$span(class = "sem-context-data", dataset))
  })

  output$project_chip <- renderUI({
    name <- rv$project_name %||% "Untitled analysis"
    div(class = "sem-project-chip", tags$span(class = "sem-project-mark"),
        tags$span(class = "sem-project-name", name))
  })

  output$autosave_indicator <- renderUI({
    when <- rv$last_autosaved
    if (is.null(when)) return(span(class = "sem-save-status", "Autosave on"))
    span(class = "sem-save-status", "Autosaved ", format(when, "%H:%M"))
  })

  }), envir = server_env)
}
