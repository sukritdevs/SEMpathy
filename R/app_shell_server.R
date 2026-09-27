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
    is_done <- function(value) switch(value,
      tab_data = !is.null(rv$df),
      tab_scales = length(rv$latent_vars) > 0,
      tab_cfa = !is.null(rv$cfa_fit),
      tab_sem = !is.null(rv$sem_fit),
      tab_moderation = !is.null(rv$modsem_result) || !is.null(rv$med_result) || !is.null(rv$invariance_result),
      tab_export = !is.null(rv$sem_fit) || !is.null(rv$cfa_fit),
      FALSE
    )
    state <- function(value) {
      if (identical(value, "tab_home")) return("ready")
      if (is_done(value)) "done" else if (is.null(rv$df) && value != "tab_data") "locked" else "ready"
    }
    nav_button <- function(label, value, icon, description) {
      st <- state(value)
      tags$button(
        type = "button", class = paste("sem-nav-item", if (identical(active, value)) "active"),
        `data-value` = value, `data-state` = st,
        `aria-current` = if (identical(active, value)) "page" else NULL,
        title = description,
        onclick = sprintf("SEMpathy.go('%s')", value),
        tags$span(class = "sem-nav-icon", icon),
        tags$span(class = "sem-nav-label", label),
        tags$span(class = paste("sem-status-dot", st), `aria-label` = st)
      )
    }
    tagList(
      div(class = "sem-nav-group-title", "WORKSPACE"),
      nav_button("Overview", "tab_home", "⌂", "Your project status and next steps"),
      div(class = "sem-nav-group-title", "PREPARE"),
      nav_button("Data", "tab_data", "01", "Import, inspect and confirm your data"),
      nav_button("Scales & reliability", "tab_scales", "02", "Define latent variables and review reliability"),
      div(class = "sem-nav-group-title", "MODEL"),
      nav_button("Confirmatory factor analysis", "tab_cfa", "03", "Build and assess the measurement model"),
      nav_button("Structural model", "tab_sem", "04", "Specify direct paths and estimate mediation models"),
      div(class = "sem-nav-group-title", "FOLLOW-UP"),
      nav_button("Moderation", "tab_moderation", "05", "Estimate latent and observed interaction effects"),
      div(class = "sem-nav-group-title", "DELIVER"),
      nav_button("Reports & export", "tab_export", "06", "Write up results and save analysis files")
    )
  })

  output$context_bar <- renderUI({
    page <- switch(input$main_tabs %||% "tab_home",
      tab_home = "Project overview", tab_data = "Prepare your data",
      tab_scales = "Define measures", tab_cfa = "Measurement model",
      tab_sem = "Structural model", tab_moderation = "Follow-up analyses",
      tab_export = "Reports & export", "SEMpathy")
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
