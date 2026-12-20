#' @include helpers_ui_system.R
NULL

exportUI <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "sem-step-intro",
      span(class = "sem-eyebrow", "STEP 06 · REPORT AND SHARE"),
      h3("Reports and exports"),
      p("Create a Word write-up, a complete results bundle, reproducible R code, or a labeled copy of your data.")
    ),
    uiOutput(ns("export_status_ui")),
    div(class = "sem-export-grid",
      div(class = "sem-card sem-export-card sem-export-featured",
        span(class = "sem-export-kicker", "MANUSCRIPT DRAFT"),
        h4("APA-style report"),
        p("Build a Word report from the analyses available in this project, with formatted tables and draft interpretation."),
        downloadButton(ns("download_apa_report"), "Download Word report", class = "btn-success")
      ),
      div(class = "sem-card sem-export-card",
        span(class = "sem-export-kicker", "ANALYSIS PACKAGE"),
        h4("Complete results bundle"),
        p("Collect data dictionary, analysis data, syntax, tables, diagrams, and reports for the steps you have run."),
        downloadButton(ns("download_results"), "Download results bundle (.zip)", class = "btn-primary")
      ),
      div(class = "sem-card sem-export-card",
        span(class = "sem-export-kicker", "REPRODUCIBILITY"),
        h4("Replication script"),
        p("Download an R script containing the data preparation and analysis syntax recorded in this session."),
        downloadButton(ns("download_replication_script"), "Download R script", class = "btn-default")
      ),
      div(class = "sem-card sem-export-card",
        span(class = "sem-export-kicker", "DATA"),
        h4("Labeled analysis data"),
        p("Export the working dataset with your readable column labels and computed scale scores."),
        downloadButton(ns("download_analysis_data"), "Download CSV", class = "btn-default")
      )
    ),
    div(class = "sem-card sem-export-project-card",
      div(class = "sem-card-heading",
        div(h4("Save a restorable session"),
          p(class = "hint",
            "A downloadable file, separate from the named projects saved via ",
            tags$b("Projects"), "/", tags$b("Save"), " in the sidebar (those live only on ",
            "this installation). Use this instead to keep an offline backup, move the ",
            "analysis to another computer, or share it — choose “without data” to ",
            "leave your raw data out before sharing."))),
      div(class = "sem-model-actions",
        downloadButton(ns("save_session_with_data"), "Save session with data (.rds)", class = "btn-success"),
        downloadButton(ns("save_session_without_data"), "Save session without data", class = "btn-default")
      )
    ),
    div(class = "sem-card sem-export-note",
      tags$strong("Before sharing"),
      p("Review generated wording, numbers, labels, model syntax, and diagrams. The report is a draft to support your write-up, not a substitute for methodological review.")
    )
  )
}
