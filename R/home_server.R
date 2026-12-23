#' @include helpers_project_store.R
#' @include mod_data.R
NULL

# Home answers one question: what should I do now? Before there is data it offers the two
# ways in; afterwards it shows the single next step and where things stand.
home_server <- function(server_env) {
  eval(substitute({
  output$home_page_ui <- renderUI({
    if (is.null(rv$df) && is.null(rv$cfa_fit)) home_welcome_ui() else home_progress_ui(rv)
  })

  output$home_recent_ui <- renderUI({
    projects_version()
    projects <- tryCatch(list_saved_projects(), error = function(e) NULL)
    if (is.null(projects) || !nrow(projects)) return(NULL)
    projects <- utils::head(projects[order(projects$SavedAt, decreasing = TRUE), ], 3)
    div(class = "sem-card",
      div(class = "sem-card-heading", h2("Recent projects"),
        tags$button(type = "button", class = "btn btn-link", onclick = "SEMpathy.openProjects()", "All projects")),
      div(class = "sem-recent", lapply(seq_len(nrow(projects)), function(i) tags$button(type = "button", class = "sem-recent-item",
        onclick = sprintf("Shiny.setInputValue('project_action','open:%s',{priority:'event'})", projects$Slug[i]),
        tags$strong(projects$Name[i]), span(format(projects$SavedAt[i], "%d %b %Y, %H:%M"))))))
  })

  # Practice data replaces whatever is open, so ask when that is the user's own work.
  observeEvent(input$load_example, {
    req(input$load_example %in% names(EXAMPLES))
    if (is.null(rv$df) || !is.null(rv$example_key)) {
      rv$load_example <- input$load_example
      return()
    }
    session$userData$pending_example <- input$load_example
    showModal(modalDialog(
      title = "Replace your current data?",
      p("The practice dataset takes the place of the data and results you have open. Save your project first if you want to come back to it."),
      footer = tagList(modalButton("Keep my data"),
                       actionButton("confirm_load_example", "Load practice data", class = "btn-outline-danger")),
      easyClose = TRUE))
  }, ignoreInit = TRUE)
  observeEvent(input$confirm_load_example, {
    removeModal()
    rv$load_example <- session$userData$pending_example
  }, ignoreInit = TRUE)
  }), envir = server_env)
}

home_welcome_ui <- function() {
  div(class = "sem-home",
    div(class = "sem-hero",
      HTML(paste0(
        '<svg class="sem-hero-motif" viewBox="0 0 260 150" aria-hidden="true"><g fill="none" stroke-width="1.6">',
        '<rect x="6" y="16" width="32" height="22" rx="2"/><rect x="6" y="62" width="32" height="22" rx="2"/><rect x="6" y="108" width="32" height="22" rx="2"/>',
        '<path d="M78 60 40 30M74 73H40M78 86 40 117"/><ellipse class="latent" cx="104" cy="73" rx="30" ry="24"/>',
        '<path d="M134 73h54M181 67l8 6-8 6"/><ellipse class="latent" cx="219" cy="73" rx="30" ry="24"/></g>',
        '<text x="104" y="78" text-anchor="middle">support</text><text x="219" y="78" text-anchor="middle">wellbeing</text><text x="161" y="64" text-anchor="middle">.50</text></svg>')),
      h1("Structural equation modelling, from data to report"),
      p(class = "sem-hero-copy",
        "CFA, SEM, mediation, latent moderation, invariance and longitudinal models (RI-CLPM, DSEM), built on lavaan, modsem, psychonetrics and mlts, with a replication script for every analysis. Plain-language notes can be switched on or off."),
      div(class = "sem-hero-actions",
        go_button("tab_data", "Import data", "btn-primary btn-lg"),
        tags$button(type = "button", class = "btn btn-outline-primary btn-lg", onclick = "SEMpathy.loadExample('campus')", "Open an example"),
        tags$button(type = "button", class = "btn btn-link btn-lg", onclick = "SEMpathy.openProjects()", "Open a project"))),
    uiOutput("home_recent_ui"),
    div(class = "sem-card",
      h2("Example datasets"),
      p(class = "hint", "Simulated with known population values, so estimates can be checked against the truth."),
      div(class = "sem-example-grid", lapply(names(EXAMPLES), example_button))),
    div(class = "sem-card",
      h2("Workflow"),
      tags$ol(class = "sem-journey", lapply(c("tab_data", "tab_scales", "tab_cfa", "tab_sem", "tab_export"), function(page)
        tags$li(tags$strong(NAV_PAGES[[page]]$label), span(NAV_PAGES[[page]]$description)))),
      p(class = "hint", "Measured the same people more than once? ", go_button("tab_longitudinal", "Longitudinal models", "btn-link btn-sm"),
        " handles panel and diary data."),
      p(class = "hint sem-plain", "New to SEM? ", go_button("tab_learn", "Start with the glossary", "btn-link btn-sm")))
  )
}

home_progress_ui <- function(rv) {
  nxt <- next_step(rv)
  words <- c(done = "Done", stale = "Out of date", ready = "Ready", locked = "Needs an earlier step")
  pages <- if (!is.null(rv$lon$shape) || (!length(rv$latent_vars) && !is.null(longitudinal_hint(rv$df))))
    c("tab_data", "tab_longitudinal", "tab_export") else c("tab_data", "tab_scales", "tab_cfa", "tab_sem", "tab_moderation", "tab_export")
  key <- example_answer_key(rv)
  div(class = "sem-home",
    div(class = "sem-next-card",
      div(span(class = "sem-eyebrow", "NEXT STEP"), h1(nxt$title), p(nxt$why)),
      go_button(nxt$page, nxt$cta, "btn-primary btn-lg")),
    div(class = "sem-card",
      h2("Progress"),
      div(class = "sem-steps", lapply(pages, function(page) {
        entry <- NAV_PAGES[[page]]
        state <- nav_state(rv, page)
        tags$button(type = "button", class = paste0("sem-step-row is-", state), onclick = sprintf("SEMpathy.go('%s')", page),
          span(class = "sem-step-num", entry$icon),
          span(class = "sem-step-name", entry$label, if (isTRUE(entry$optional)) tags$small("optional")),
          span(class = "sem-step-desc", entry$description),
          span(class = "sem-step-state", span(class = paste("sem-status-dot", state)), words[[state]]))
      }))),
    if (!is.null(key)) tags$details(class = "sem-card sem-answer-key",
      tags$summary("Population values of this example"),
      p(class = "hint", "Estimates differ from population values by sampling error; within about .10 is typical here."),
      tags$table(class = "table",
        tags$thead(tags$tr(tags$th("Parameter"), tags$th("Population"), tags$th("Estimate"), tags$th("Page"))),
        tags$tbody(lapply(seq_len(nrow(key)), function(i) tags$tr(
          tags$td(key$Effect[i]), tags$td(sprintf("%.2f", key$Planted[i])),
          tags$td(if (is.na(key$Yours[i])) "Not estimated yet" else sprintf("%.2f", key$Yours[i])),
          tags$td(key$Where[i])))))),
    uiOutput("home_recent_ui")
  )
}
