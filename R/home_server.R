#' @include helpers_project_store.R
#' @include mod_data.R
NULL

home_server <- function(server_env) {
  eval(substitute({
  output$home_page_ui <- renderUI({
    has_data <- !is.null(rv$df)
    completed <- c(has_data, length(rv$latent_vars) > 0, !is.null(rv$cfa_fit), !is.null(rv$sem_fit))
    percent <- round(100 * sum(completed) / length(completed))
    dataset_line <- if (has_data) sprintf("%s rows and %s columns are ready.",
      format(nrow(rv$df), big.mark = ","), ncol(rv$df)) else
      "Start by uploading a CSV or Excel dataset. Your analysis stays in this SEMpathy session."
    div(class = "sem-home",
      div(class = "sem-hero",
        tags$svg(class = "sem-hero-motif", width = "220", height = "150", viewBox = "0 0 220 150",
          `aria-hidden` = "true",
          tags$g(fill = "none", stroke = "#33526B", `stroke-width` = "1.6",
            tags$rect(x = "8",  y = "18", width = "30", height = "20", rx = "2"),
            tags$rect(x = "8",  y = "58", width = "30", height = "20", rx = "2"),
            tags$rect(x = "8",  y = "98", width = "30", height = "20", rx = "2"),
            tags$line(x1 = "38", y1 = "28", x2 = "66", y2 = "46"),
            tags$line(x1 = "38", y1 = "68", x2 = "66", y2 = "60"),
            tags$line(x1 = "38", y1 = "108", x2 = "66", y2 = "74"),
            tags$ellipse(cx = "92", cy = "58", rx = "26", ry = "34", stroke = "#6F5F9E"),
            tags$line(x1 = "118", y1 = "58", x2 = "156", y2 = "58"),
            tags$path(d = "M150,53 L157,58 L150,63", stroke = "#33526B"),
            tags$ellipse(cx = "182", cy = "58", rx = "26", ry = "34", stroke = "#6F5F9E")
          )
        ),
        h1("A clearer path from data to SEM results"),
        p(class = "sem-hero-copy", dataset_line),
        div(class = "sem-hero-actions",
          actionButton("home_start_data", if (has_data) "Review data" else "Upload your data", class = "btn-primary"),
          actionButton("home_open_projects", "Open a project", class = "btn-outline-secondary"),
          actionButton("home_go_report", "Reports & write-up", class = "btn-outline-secondary")
        ),
        div(class = "sem-progress-wrap",
          div(class = "sem-progress-label", tags$span("Analysis progress"), tags$strong(paste0(percent, "%"))),
          div(class = "sem-progress-track", div(class = "sem-progress-fill", style = paste0("width:", percent, "%")))
        )
      ),
      div(class = "sem-section-heading", h2("Your workflow"), p("Move at your own pace. Each step keeps your analysis and results together.")),
      div(class = "sem-workflow-grid",
        div(class = "sem-workflow-card", span(class = "sem-step-number", "01"), h3("Prepare data"),
            p("Import a dataset, review variable types and check the data preview."),
            actionButton("home_step_data", "Open data", class = "btn-link")),
        div(class = "sem-workflow-card", span(class = "sem-step-number", "02"), h3("Define measures"),
            p("Group items into latent variables, check reverse coding and estimate reliability."),
            actionButton("home_step_scales", "Open scales", class = "btn-link")),
        div(class = "sem-workflow-card", span(class = "sem-step-number", "03"), h3("Validate the measurement model"),
            p("Fit per-factor and joint CFA models, inspect fit and refine the specification."),
            actionButton("home_step_cfa", "Open CFA", class = "btn-link")),
        div(class = "sem-workflow-card", span(class = "sem-step-number", "04"), h3("Estimate structural paths"),
            p("Specify direct paths, mediation and moderation, then review model fit."),
            actionButton("home_step_sem", "Open SEM", class = "btn-link")),
        div(class = "sem-workflow-card", span(class = "sem-step-number", "05"), h3("Explore and compare"),
            p("Run follow-up analyses and compare plausible measurement structures."),
            actionButton("home_step_followup", "Open follow-up analyses", class = "btn-link")),
        div(class = "sem-workflow-card sem-workflow-card-accent", span(class = "sem-step-number", "06"), h3("Write up and export"),
            p("Create an APA-style Word report, replication script and complete results bundle."),
            actionButton("home_step_export", "Open reports", class = "btn-link"))
      ),
      div(class = "sem-home-footnote", tags$strong("A note on interpretation"),
          " SEMpathy supports analysis and reporting. Review model assumptions, estimates and generated wording before sharing or submitting results.")
    )
  })

  observeEvent(input$home_start_data, updateTabsetPanel(session, "main_tabs", selected = "tab_data"), ignoreInit = TRUE)
  observeEvent(input$home_step_data, updateTabsetPanel(session, "main_tabs", selected = "tab_data"), ignoreInit = TRUE)
  observeEvent(input$home_step_scales, updateTabsetPanel(session, "main_tabs", selected = "tab_scales"), ignoreInit = TRUE)
  observeEvent(input$home_step_cfa, updateTabsetPanel(session, "main_tabs", selected = "tab_cfa"), ignoreInit = TRUE)
  observeEvent(input$home_step_sem, updateTabsetPanel(session, "main_tabs", selected = "tab_sem"), ignoreInit = TRUE)
  observeEvent(input$home_step_followup, updateTabsetPanel(session, "main_tabs", selected = "tab_moderation"), ignoreInit = TRUE)
  observeEvent(input$home_step_export, updateTabsetPanel(session, "main_tabs", selected = "tab_export"), ignoreInit = TRUE)
  observeEvent(input$home_go_report, updateTabsetPanel(session, "main_tabs", selected = "tab_export"), ignoreInit = TRUE)

  }), envir = server_env)
}
