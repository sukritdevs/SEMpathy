#' @include helpers_ui_system.R
NULL

exportUI <- function(id) {
  ns <- NS(id)
  row <- function(title, text, button) div(class = "sem-download-row", div(h3(title), p(text)), button)
  tagList(
    step_intro("STEP 6 · REPORT", "Report and export",
      "APA-style Word draft, R replication script, result tables and session files, built from the analyses run so far."),
    uiOutput(ns("export_status_ui")),
    uiOutput(ns("export_warnings_ui")),
    div(class = "sem-card sem-export-featured",
      div(class = "sem-download-row",
        div(h2("Draft report (Word)"),
          p("APA-style tables and a first version of the results text. Treat it as a draft: check every number and sentence, and put it in your own words.")),
        downloadButton(ns("download_apa_report"), "Download draft report", class = "btn-primary"))),
    div(class = "sem-card sem-methods-card",
      div(class = "sem-card-heading",
        div(h2("Method, Results and References"),
          p(class = "hint", "Drafted from the analyses run, with in-text citations and an APA reference list built from Crossref records.")),
        div(class = "sem-download-pair",
          tags$button(type = "button", class = "btn btn-outline-secondary", onclick = "SEMpathy.copyFrom('export-methods_plain')", "Copy text"),
          downloadButton(ns("download_methods"), "Download (.txt)", class = "btn-outline-secondary"))),
      uiOutput(ns("methods_ui")),
      tags$details(class = "sem-inline-details", tags$summary("Plain text"), verbatimTextOutput(ns("methods_plain")))),
    div(class = "sem-card",
      row("R script", "Reproduces the analysis without SEMpathy. Share it with your supervisor, or learn from it.",
          downloadButton(ns("download_replication_script"), "Download script", class = "btn-outline-secondary")),
      row("Everything in one folder", "Report, script, tables, diagrams, method log and data dictionary. It contains your data.",
          downloadButton(ns("download_results"), "Download all (.zip)", class = "btn-outline-secondary")),
      row("Data with readable labels", "Your dataset as SEMpathy used it, with reverse coding and scores applied.",
          downloadButton(ns("download_analysis_data"), "Download data (.csv)", class = "btn-outline-secondary"))),
    div(class = "sem-card",
      div(class = "sem-download-row",
        div(h3("Session file"),
          p("Opens in SEMpathy on any computer. Choose \u201cwithout data\u201d if your participants' answers must stay private.")),
        div(class = "sem-download-pair",
          downloadButton(ns("save_session_with_data"), "With data", class = "btn-outline-secondary"),
          downloadButton(ns("save_session_without_data"), "Without data", class = "btn-outline-secondary"))))
  )
}
